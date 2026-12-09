#!/usr/bin/env node
// rotomi MCP server (stdio). See mcp/README.md.

const { McpServer } = require("@modelcontextprotocol/sdk/server/mcp.js");
const { StdioServerTransport } = require("@modelcontextprotocol/sdk/server/stdio.js");
const { z } = require("zod");
const fs = require("fs");
const path = require("path");
const { createBridge } = require("./elm-bridge.js");
const { createPool, createJobs } = require("./jobs.js");
const { createUsageLog, summariseResult, chainShape } = require("./usage-log.js");
const { resolveLink } = require("./replay-source.js");
const { createCards } = require("./cards.js");
const { createLinker, linkHeader, HOW_TO_LINK } = require("./links.js");
const crypto = require("crypto");
const { cardPictures, energyIcons, save: savePicture } = require("./picture.js");

// What the server does is in Elm (src/StateExport.elm): the game state, the readable views, the odds,
// the what-if edits, the picture. This file speaks MCP, resolves links, looks cards up and saves files.
const bridge = createBridge();
// Chains can take a minute: they run in worker threads, as jobs. The call waits this long (milliseconds), then returns a job id for chain_job.
const pool = createPool();
const usage = createUsageLog();
const jobs = createJobs({
  onFinish: (job) =>
    usage.write({
      event: "job",
      job: job.id,
      tool: job.label,
      status: job.status,
      engineSeconds: Math.round(((job.finishedAt || Date.now()) - job.startedAt) / 100) / 10,
      ...(job.error ? { error: String(job.error).slice(0, 600) } : {}),
      ...(job.status === "done" ? summariseResult(job.result) : {}),
    }),
});
const CHAIN_WAIT_MS = Number(process.env.ROTOMI_CHAIN_WAIT_MS ?? 45000);
const cards = createCards(bridge);

const langSchema = z.enum(["en", "de", "es", "fr", "it", "ptbr"]).optional().describe("Card text language (default en)");

const linkSchema = z.string().describe("Viewer link, TrainingCourt link, or fixture path");

const changeSchema = z.object({
  op: z.string().describe("attach, discard, bench, evolve, damage, switch, ko, stadium, condition, prize or draw"),
  player: z.string().optional().describe("red (the recorder, default), blue, or a player name"),
  card: z.string().optional().describe("Card name, as in the position (hand, discard or attached cards)"),
  cards: z.array(z.string()).optional().describe("draw: card names"),
  pokemon: z.string().optional().describe("active, bench 1 (leftmost), bench 2, ... or a card name"),
  to: z.string().optional().describe("attach: the Pokémon; switch: the benched Pokémon that becomes Active"),
  from: z.string().optional().describe("attach or discard: hand (default), discard, or a Pokémon the card is attached to"),
  amount: z.number().optional().describe("damage: added (negative heals)"),
  count: z.number().int().min(0).optional().describe("prize or draw: how many"),
  condition: z.string().optional().describe("condition: Asleep, Confused, Paralyzed, Burned or Poisoned"),
  remove: z.boolean().optional().describe("condition: remove it instead"),
});

function text(value) {
  return { content: [{ type: "text", text: JSON.stringify(value, null, 2) }] };
}

function failed(e) {
  return { isError: true, content: [{ type: "text", text: e.message }] };
}

const readDoc = (name) => fs.readFileSync(path.join(__dirname, "docs", name), "utf8");

// A replay request: the log and the saved choices, at a step.
async function replayRequest(link, section, group) {
  const source = await resolveLink(link);
  return {
    source,
    linker: createLinker(source),
    at: { section: section ?? source.section ?? 0, group: group ?? (section === undefined ? source.group : undefined) ?? 0 },
    request: { log: source.log, choices: source.choices },
  };
}

const TUTORING_NOTE =
  "Cards these players took from their deck BY CHOICE (the card text says search / look at the top and take), up to this step. " +
  "That is strong information, unlike a random draw: the player got what they wanted, and does not have to show it. " +
  "`cards` are the names the log shows (null: the log does not name them, only the count). Unless `possiblyDisruptedBy` lists a later step that shuffled or discarded the hand, " +
  "assume the player still holds those cards (or has played them since: check the log) and weigh the opponent's likely plays accordingly, " +
  "for example that they have the Supporter or Energy their next turn needs.";

const INSTRUCTIONS = [
  "rotomi reads Pokémon TCG replays AND works out exact odds (bounds or a labelled estimate when a chain is too big to follow completely) and best sequencing for any card situation. A replay link is NOT needed for odds: whenever the user asks which line to play, what the chances are of hitting something, whether to use a card before or after another, or how to sequence searches, draws, shuffles and Prize effects, use draw_chain (and draw_odds for plain draw chances) EVEN WITH NO LINK. Describe the situation in words instead: deck_size, hand, in_play, discard, and facts (prizes, prized, in_deck, in_top, known_top, copies, ...). Translate each card's text into events (read it with lookup_card; never guess what a card does, and if the printing found lacks the Ability or attack the user named, ask the user which printing they mean), put each route in `alternatives`, and compare their chances. Do not estimate such odds by hand.",
  "Typical workflow for a question about a game position in a replay:",
  "0. For a whole game: timeline (highlights_only for a summary), search_log to find a moment, get_log for a turn's full text; positions `section.group` feed describe_position. To review a turn or a few steps (what each step changed: card moves, damage, hand/deck counts) use review_range; with with_options it also lists what was possible before each move, to compare with what was played.",
  "1. describe_position with the viewer link: board, hands, log lines and card text of every card in play. ALWAYS pass the player's `decklist` too when the user gave it or you know it: with it the tool also tells you which unseen cards are known to be in the deck (not Prized) because they were seen earlier and shuffled back, and the chance of every other unseen card being Prized (`prizeReading`). Without a decklist you get none of that and would have to work it out by hand. Its `tutoring` lists cards a player took from their deck BY CHOICE (search effects): treat that as strong information about what they hold, and when predicting or judging the opponent's plays assume they have what they searched for unless the hand was disrupted later.",
  "2. get_rules (or the rotomi://rules resource) for rules you need; read rotomi://reading-the-log once to know what is known, inferred or unknown.",
  "3. lookup_card only for cards that are not in the position's cardText.",
  "4. For \"what are my chances of drawing X\" use draw_odds with the player's decklist; report its warnings.",
  "5. When the person wants to SEE the board (\"show me the board\", \"picture of this position\"), call render_position: it saves an SVG picture and returns its path. Give them that path as a markdown link. Do not open a browser or the viewer for this, and you do not need the picture yourself (describe_position has the data). When you suggest a different play (for example while reviewing a turn), you can show its result with render_position and `changes`, taking the position before the play as section/group; one picture per alternative, labelled. Never write a modified copy of the log to draw an alternative: `changes` is the way.",
  "6. BEFORE you suggest any alternative play (\"what could I have done differently\"), call legal_actions at that step: suggest only options it lists (or Tier 2 things you have checked in the card text, which it does not cover). Then read get_rules (\"Turn structure\" and \"Attacking\") and check every suggestion against it and against the position's `turnRules` (the first turns have limits: the player who goes first cannot play a Supporter or attack on their first turn, and nobody evolves on their own first turn). Also check the Energy attachment limit, Bench size, and that the card is really in hand. Never suggest a play the rules forbid; if you are unsure card text allows it, say so. Whenever you propose a LINE of several moves in one turn (a turn plan), run it through check_plan before presenting it (with no replay, describe the turn yourself: active, bench with attached Energy, hand, discard, stadium, turn_number, going_first and what the turn already used; the same check runs on that state): that is where plans break (two Supporters, two Energy attachments, a move after the attack). One Supporter per turn means exactly one across the whole line. When the line depends on chance (draws, searches), also work out its odds with draw_chain: read each card's text, translate it into events (draw, search, discard, move, limits), and report the probability with the assumptions you made. Do not approximate by hand what draw_chain computes exactly. For any odds question, call odds_state first (pool, hand, board, discard, unseen copies and the facts the log shows), add the facts you know from card effects (cards put on top or bottom, \"a Pokémon is in the top 6\", copies known in the deck or the Prize cards), and pass them as `facts` to draw_odds, draw_chain or check_plan.odds. The log never shows face-down Prize cards: if the user says which cards they know are prized (\"I checked my Prizes early and saw X, Y, Z\"), pass them as `prized`, and take other things the user remembers (a card put on the bottom, what they saw on top) as facts too.",
  "When you mention a moment of the game, link it: answers carry a viewer link (or a template with {section} and {group}) so the person can open that exact step. Write them as markdown links, e.g. [turn 7, step 4](url). Do not invent links.",
  "Replays are the recorder's view (red): the opponent's hand and both deck orders are unknown. State your assumptions, quote card text instead of recalling it, and treat `inferred` moves, `ambiguities` and `problems` as uncertain.",
].join("\n");

const server = new McpServer({ name: "rotomi", version: "0.1.0" }, { instructions: INSTRUCTIONS });

// Every tool call is logged (input, outcome, time, warnings): see mcp/usage-log.js and `npm run usage`.
let clientLogged = false;
const registerResource = server.registerResource.bind(server);
server.registerResource = (name, uri, config, handler) =>
  registerResource(name, uri, config, async (...a) => {
    usage.write({ event: "call", ...usage.begin(), tool: `resource:${name}`, args: { uri: String(a[0]?.href || uri) }, outcome: "ok", ms: 0 });
    return handler(...a);
  });
const registerTool = server.registerTool.bind(server);
server.registerTool = (name, config, handler) =>
  registerTool(name, config, async (...handlerArgs) => {
    const args = handlerArgs[0];
    const started = Date.now();
    const base = { event: "call", ...usage.begin(), tool: name, args, ...(name === "draw_chain" ? { shape: chainShape(args) } : {}) };
    try {
      if (!clientLogged) {
        clientLogged = true;
        usage.write({ event: "client", client: server.server.getClientVersion?.(), node: process.version, env: Object.fromEntries(Object.entries(process.env).filter(([k]) => k.startsWith("ROTOMI_"))) });
      }
      const { result, notes } = await usage.withNotes(() => handler(...handlerArgs));
      const body = (result?.content || []).map((c) => c.text || "").join("\n");
      let parsed;
      try {
        parsed = JSON.parse(body);
      } catch {}
      usage.write({
        ...base,
        ms: Date.now() - started,
        outcome: result?.isError ? "error" : "ok",
        ...(result?.isError ? { error: body.slice(0, 800) } : {}),
        resultChars: body.length,
        ...(parsed ? summariseResult(parsed) : {}),
        ...(parsed?.job ? { job: parsed.job, status: parsed.status } : {}),
        ...notes,
      });
      return result;
    } catch (e) {
      usage.write({ ...base, ms: Date.now() - started, outcome: "throw", error: String(e?.message || e).slice(0, 800) });
      throw e;
    }
  });

server.registerResource(
  "rules",
  "rotomi://rules",
  { title: "Pokémon TCG rules", description: "Core rules summary: setup, turn, attacks, conditions, winning, zones", mimeType: "text/markdown" },
  async (uri) => ({ contents: [{ uri: uri.href, mimeType: "text/markdown", text: readDoc("game-rules.md") }] })
);

server.registerResource(
  "reading-the-log",
  "rotomi://reading-the-log",
  { title: "Reading rotomi's output", description: "What is known, inferred or unknown in a position", mimeType: "text/markdown" },
  async (uri) => ({ contents: [{ uri: uri.href, mimeType: "text/markdown", text: readDoc("reading-the-log.md") }] })
);

server.registerResource(
  "patterns",
  "rotomi://patterns",
  { title: "draw_chain patterns", description: "Verified building blocks for draw_chain (a shown card as an event, free actions, Supporter limit, hand shuffles, counters and a win flag, facts about buried cards, size). Read before building a chain", mimeType: "text/markdown" },
  async (uri) => ({ contents: [{ uri: uri.href, mimeType: "text/markdown", text: readDoc("patterns.md") }] })
);

// Verified example chains: mcp/docs/examples/index.json lists them with what each answers and the numbers they gave when checked.
const examplesDir = path.join(__dirname, "docs", "examples");
const exampleIndex = () => {
  try {
    return JSON.parse(fs.readFileSync(path.join(examplesDir, "index.json"), "utf8"));
  } catch {
    return [];
  }
};
server.registerResource(
  "examples",
  "rotomi://examples",
  { title: "Verified draw_chain examples", description: "Finished draw_chain inputs for questions that came up (Supporter before or after the draws, Lantern, hand disruption), with the numbers they gave when checked. Start from one and adapt it", mimeType: "application/json" },
  async (uri) => ({ contents: [{ uri: uri.href, mimeType: "application/json", text: JSON.stringify(exampleIndex(), null, 1) }] })
);
for (const ex of exampleIndex()) {
  server.registerResource(
    `example-${ex.name}`,
    `rotomi://examples/${ex.name}`,
    { title: ex.title, description: ex.answers, mimeType: "application/json" },
    async (uri) => ({ contents: [{ uri: uri.href, mimeType: "application/json", text: fs.readFileSync(path.join(examplesDir, ex.file), "utf8") }] })
  );
}

server.registerTool(
  "get_patterns",
  {
    description:
      "Verified building blocks for draw_chain and finished example chains (same content as the resources rotomi://patterns and rotomi://examples, as a tool because not every client can read resources). " +
      "Call it BEFORE building a draw_chain model: without `example` you get the patterns plus the list of examples with the numbers they gave when checked; with `example` (a name from that list) you get that example's full draw_chain input to start from and adapt.",
    inputSchema: { example: z.string().optional().describe("Name of an example from the list, e.g. 'hand-disruption-compare'") },
  },
  async ({ example }) => {
    try {
      const index = exampleIndex();
      if (example) {
        const ex = index.find((e) => e.name === example);
        if (!ex) return failed(new Error(`No example "${example}". Examples: ${index.map((e) => e.name).join(", ")}`));
        return { content: [{ type: "text", text: fs.readFileSync(path.join(examplesDir, ex.file), "utf8") }] };
      }
      return { content: [{ type: "text", text: `${readDoc("patterns.md")}\n\n## Examples (call get_patterns with \`example\` for the full input)\n\n${JSON.stringify(index, null, 1)}` }] };
    } catch (e) {
      return failed(e);
    }
  }
);

server.registerTool(
  "get_rules",
  {
    description:
      "The Pokémon TCG rules summary shipped with rotomi (setup, turn structure, attacking and damage, special conditions, winning, zones). " +
      "Give a section name (or part of one) to get only that part; without one you get everything. Card text always overrides these rules.",
    inputSchema: { section: z.string().optional().describe("Part of a section title, e.g. 'special conditions'") },
  },
  async ({ section }) => {
    try {
      const result = await bridge.ask("rules", { markdown: readDoc("game-rules.md"), section });
      if (section && !result.found) return failed(new Error(`No section matches "${section}". Sections: ${result.titles.join(", ")}`));
      return { content: [{ type: "text", text: result.text }] };
    } catch (e) {
      return failed(e);
    }
  }
);

// Which of the unseen cards can be among the Prize cards, from the pool alone: every unseen card is equally likely to be one of
// them (the log shows no Prize card unless it was taken). Used by odds_state and describe_position so nobody has to work it out.
function choose(n, k) {
  if (k < 0 || k > n) return 0;
  let r = 1;
  for (let i = 1; i <= k; i++) r = (r * (n - k + i)) / i;
  return r;
}
function prizeReading(state) {
  const unseen = state && state.unseenCopies;
  const pool = state && state.pool;
  if (!unseen || !pool || !pool.prizes) return undefined;
  const inDeck = state.knownInDeck || {};
  const n = pool.prizes;
  const total = Object.values(unseen).reduce((a, b) => a + b, 0);
  // A copy known to be in the deck cannot be a Prize card: the Prizes are among the other unseen cards.
  const candidates = total - Object.values(inDeck).reduce((a, b) => a + b, 0);
  if (candidates < n) return undefined;
  const round = (x) => Math.round(x * 1000) / 1000;
  const rows = Object.entries(unseen)
    .filter(([, c]) => c > 0)
    .map(([card, c]) => {
      const known = inDeck[card] || 0;
      const k = c - known; // copies that could be Prized
      const row = {
        card,
        unseen: c,
        ...(known ? { knownInDeck: known } : {}),
        // At most `n` copies can be Prized, so at least this many are certainly in the deck (or the hidden hand).
        atLeastInDeck: c - Math.min(k, n),
        atLeastOneInPrizes: k > 0 ? round(1 - choose(candidates - k, n) / choose(candidates, n)) : 0,
        allCopiesInPrizes: known ? 0 : round(c <= n ? choose(candidates - c, n - c) / choose(candidates, n) : 0),
      };
      return row;
    })
    .sort((a, b) => b.atLeastOneInPrizes - a.atLeastOneInPrizes || a.card.localeCompare(b.card));
  const knownNames = Object.entries(inDeck).map(([card, c]) => `${card} x${c}`);
  return {
    note:
      `${n} of the ${candidates} unseen cards that could be Prized are the Prize cards; the other ${total - n} unseen cards are the deck${pool.hiddenHand ? " and the hidden hand" : ""}. ` +
      (knownNames.length
        ? `KNOWN NOT PRIZED (in the deck): ${knownNames.join(", ")}. They were seen earlier in the game (hand, play or discard) and are not visible now, so they were shuffled back into the deck; Prize cards are set aside before the game and never seen. They are already in \`facts.in_deck\` of odds_state: pass them on. `
        : "No unseen card is known to be in the deck. ") +
      "Every other unseen card can be Prized; the chances are what they are with nothing more known (say `prized` / `not_prized` / `in_deck` in the facts when a card effect proves one). Use them as the weights of Prize configurations.",
    ...(knownNames.length ? { knownNotPrized: inDeck } : {}),
    cards: rows,
  };
}

server.registerTool(
  "describe_position",
  {
    description:
      "Describe the game position at one step of a Pokémon TCG replay: both boards (Active, Bench, evolution stacks, attached cards, damage, conditions), " +
      "hand/deck/discard/prize knowledge, the Stadium, and the log lines of that step. " +
      "Input is a rotomi viewer link (…?replay_url=…&section=…&group=…), a TrainingCourt log link, or a fixture file path. " +
      "Limits: replays are the recorder's view (the recorder is `red`), so the opponent's hand and both deck orders are unknown. " +
      "The result already contains the full text of every card in the position under `cardText` (keyed by card id), so do NOT call lookup_card for cards that appear here. " +
      "For a player's move it also has `optionsBeforeThisStep`: what the rules allowed right before the step (`?` = depends on card text) and the move played. " +
      "Moves marked `inferred` and entries under `ambiguities` are the viewer's best guess; say so when they matter. " +
      "ALWAYS pass `decklist` (and `player` if it is not the recorder's) when you have it: only then do you also get `prizeReading`: the unseen cards with counts and each one's chance of being a Prize card. The log does not tell which cards are Prized, so none is known Prized or not Prized: the reading says so and gives the weights.",
    inputSchema: {
      link: z.string().describe("Viewer link, TrainingCourt link, or path to a fixture .txt file"),
      section: z.number().int().min(0).optional().describe("Overrides the section in the link"),
      group: z.number().int().min(0).optional().describe("Overrides the group (step within the section) in the link"),
      decklist: z.string().optional().describe("Optional: the 60-card decklist of `player`. With it the result also has `prizeReading`: every unseen card with its count and its chance of being a Prize card, so you do not work that out yourself"),
      player: z.string().optional().describe("Whose decklist `decklist` is: `red` (default, the recorder), `blue`, or a player name"),
      lang: langSchema,
    },
  },
  async ({ link, section, group, decklist, player, lang }) => {
    try {
      const { linker, at, request } = await replayRequest(link, section, group);
      const result = await bridge.ask("snapshot", { ...request, ...at });
      if (linker) {
        result.position.viewerLink = linker.to(result.position.section, result.position.group);
        result.viewerLinkTemplate = linker.template;
      }
      const found = await cards.lookup(result.cardRefs, lang);
      delete result.cardRefs;
      result.cardText = Object.fromEntries(Object.entries(found.cards).map(([id, card]) => [id, card.brief]));
      if (found.missing.length) result.cardTextMissing = found.missing;
      if (found.error) result.cardTextError = `Card text could not be fully loaded: ${found.error}`;
      // What was possible right before this step, and what was played: only for a player's move, never fatal.
      try {
        const pos = `${result.position.section}.${result.position.group}`;
        const asked = { ...request, from: pos, to: pos };
        const { needCards } = await bridge.ask("reviewOptions", asked);
        if (needCards.length) {
          const more = await cards.lookup(needCards, lang);
          const options = await bridge.ask("reviewOptions", { ...asked, cards: more.cards });
          const lines = options.text.split("\n").slice(1);
          if (lines.length) result.optionsBeforeThisStep = lines.join("\n") + "\nSee legal_actions for details and card text.";
        }
      } catch (e) {
        // not fatal
        // the options are an extra; the position stands without them
      }
      // Cards a player took from their deck by CHOICE (search effects) up to this step; never fatal.
      try {
        const asked = { ...request, section: result.position.section, group: result.position.group };
        const { needCards } = await bridge.ask("tutoring", asked);
        if (needCards.length) {
          const more = await cards.lookup(needCards, lang);
          const { tutoring } = await bridge.ask("tutoring", { ...asked, cards: more.cards });
          if (tutoring.length) {
            result.tutoring = {
              note: TUTORING_NOTE,
              searches: tutoring,
            };
          }
        }
      } catch {
        // an extra; the position stands without it
      }
      // The Prize cards among the unseen cards, when a decklist is given; never fatal.
      if (decklist) {
        try {
          const state = await bridge.ask("oddsState", { ...request, section: result.position.section, group: result.position.group, ...given({ decklist, player }) });
          const reading = prizeReading(state);
          if (reading) result.prizeReading = { player: state.player, ...reading, warnings: state.warnings };
        } catch {
          // an extra
        }
      }
      return text(result);
    } catch (e) {
      return failed(e);
    }
  }
);

server.registerTool(
  "render_position",
  {
    description:
      "A picture of the board at one step, for the PERSON to look at (you do not receive the image, and do not need it: describe_position has the same position as data). " +
      "It shows both players' Active and Benched Pokémon with attached Energy, damage and conditions, hands, Prize cards, deck and discard counts and the Stadium, with the card art. " +
      "The picture is saved as an SVG file and the answer gives its path: give the person that path as a markdown link so they can open it, for example when you summarise a moment and a quick look would help. " +
      "It shows the position after the step; it is a drawing of the data, not a screenshot of the viewer. " +
      "ALTERNATIVES: to show what a different play would have led to, pass `changes`: a list of small edits applied to that position (attach, discard, bench, evolve, damage, switch, ko, stadium, condition, prize, draw), and a short `label` saying what the picture shows. " +
      "The edits only move cards and numbers; they are not checked against the rules, so make sure the play is legal yourself. Use one picture per alternative, taking the position BEFORE the play as section/group.",
    inputSchema: {
      link: linkSchema,
      section: z.number().int().min(0).optional(),
      group: z.number().int().min(0).optional(),
      art: z.boolean().optional().describe("Draw card art (default true). Without it cards are tiles with their names; faster and offline"),
      changes: z.array(changeSchema).max(40).optional().describe("Edits applied to the position, in order, to draw an alternative"),
      label: z.string().max(200).optional().describe("Shown under the title; for an alternative say what it is, e.g. \"Attach the Fire Energy to Bench 2 instead\""),
    },
  },
  async ({ link, section, group, art, changes, label }) => {
    try {
      const { source, linker, at, request: base } = await replayRequest(link, section, group);
      const request = changes && changes.length ? { ...base, ...at, changes } : { ...base, ...at };

      // The position (edited, for an alternative) says which cards it shows; their text and art come from here.
      const position = await bridge.ask("snapshot", request);
      const found = await cards.lookup(position.cardRefs, source.language);
      const images = art === false ? {} : { ...(await cardPictures(bridge, found.cards)), ...(await energyIcons(bridge)) };

      const categories = {};
      for (const [id, card] of Object.entries(found.cards)) if (card.category) categories[id] = card.category;

      const { svg, sectionTitle, notes: edits } = await bridge.ask("render", { ...request, label, images, categories });
      const whatIf = edits.length > 0;
      const hash = crypto.createHash("sha1").update(source.log + JSON.stringify(changes || []));
      const name = `${whatIf ? "what-if" : "position"}-${hash.digest("hex").slice(0, 8)}-${at.section}-${at.group}.svg`;
      const file = savePicture(Buffer.from(svg), name);

      const notes = [whatIf ? `Alternative to ${sectionTitle}, step ${at.section}.${at.group} (edits are not rule-checked): ${edits.join("; ")}. Picture saved to ${file}` : `Board at ${sectionTitle}, step ${at.section}.${at.group}. Picture saved to ${file}`];
      if (linker) notes.push(`Open in the viewer: ${linker.to(at.section, at.group)}`);
      if (found.missing.length) notes.push(`No card text for: ${found.missing.join(", ")}`);
      const missingArt = Object.keys(found.cards).filter((id) => !images[id]);
      if (art !== false && missingArt.length) notes.push(`No card art for ${missingArt.length} card(s); they are drawn as name tiles.`);
      return { content: [{ type: "text", text: notes.join("\n") }] };
    } catch (e) {
      return failed(e);
    }
  }
);

const fetch = z.object({ card: z.string(), count: z.number().int().min(1).max(60).optional().describe("Default 1") });
const located = z.object({ card: z.string(), count: z.number().int().min(1).max(60).optional().describe("Default 1"), depth: z.number().int().min(1).max(60) });
// Facts about where cards are, shared by draw_odds, draw_chain and check_plan. None is derived from another.
const factShape = {
  prizes: z.number().int().min(0).max(6).optional().describe("How many Prize cards are still UNKNOWN (default: the Prizes the game says are left minus `prized`)"),
  prized: z.array(fetch).optional().describe("FACTS: copies known to be in the Prize cards. They stay there until an effect moves them. \"At least one X is prized\" is {card: X, count: 1}"),
  in_deck: z.array(fetch).optional().describe("FACTS: copies known to be in the DECK, at random places (so never Prize cards): searches find them, draws reach them at the deck's odds"),
  not_in_deck: z.array(z.string()).optional().describe("FACTS: no unseen copy of these cards is in the deck. Nothing else is concluded from it (say `prized` too if they are Prize cards)"),
  not_prized: z.array(z.string()).optional().describe("FACTS: no unseen copy of these cards is a Prize card. Nothing else is concluded from it; in the model those copies are in the deck"),
  in_top: z.array(located).optional().describe("FACTS: at least `count` copies of `card` are among the first `depth` cards of the deck. Any number of them with any depths (X in the top 3, Y in the top 5)"),
  in_bottom: z.array(located).optional().describe("FACTS: at least `count` copies of `card` are among the last `depth` cards of the deck"),
  not_in_top: z.array(located).optional().describe("FACTS: no copy of `card` is among the first `depth` cards (count not used)"),
  not_in_bottom: z.array(located).optional().describe("FACTS: no copy of `card` is among the last `depth` cards. Exact when all the entries share one depth; mixed depths are only approximate (the answer warns). Cards the chain names but you do not list may still be among those cards"),
  known_top: z.array(z.string()).optional().describe("FACTS: cards known to be at the top of the deck, one by one, first = the top card. Only when every card of that stretch is known"),
  known_bottom: z.array(z.string()).optional().describe("FACTS: cards known to be at the bottom of the deck, in order from the upper one down to the very bottom card"),
  copies: z.array(fetch).optional().describe("FACTS: exactly this many copies of `card` are unseen (not in play or the discard pile), overriding what the decklist says. With no decklist, the copies the other facts need are assumed and no more"),
};
// A table described in words, for a question with no replay behind it (a hypothetical, or a game that is not in a log).
const situationFields = {
  deck_size: z.number().int().min(0).max(60).optional().describe("WITHOUT a link: the number of cards in the deck"),
  hand: z.array(fetch).optional().describe("WITHOUT a link: the cards known to be in the hand"),
  in_play: z.array(fetch).optional().describe("WITHOUT a link: cards in play (Pokémon and everything attached), for conditions like \"7 Energy in play\""),
  discard: z.array(fetch).optional().describe("WITHOUT a link: the discard pile"),
};
const situationRequest = (a) => ({ deckSize: a.deck_size, ...given({ hand: a.hand, inPlay: a.in_play, discard: a.discard }) });
const linkOrSituation = "Viewer link, TrainingCourt link, or fixture path. OMIT it for a situation described in words (a hypothetical, or a game with no log): then give deck_size, hand, in_play, discard and the facts, and the odds are worked out from those.";
const factFields = {
  ...factShape,
  facts: z.object(factShape).optional().describe("The same facts as one object, e.g. the `facts` that odds_state returns, with your own additions. Fields given directly are added to it"),
};
// A fact written with `A|B` used to be taken for one card named "AB": it applied to nothing, silently. `A|B` has a clear meaning
// only for the "no copy of ..." facts, so those are split into one entry per card; for the others it is refused.
const splitNames = (name) => String(name).split("|").map((t) => t.trim()).filter(Boolean);
const SPLIT_FACTS = ["not_in_top", "not_in_bottom"];
const SPLIT_NAME_LISTS = ["not_in_deck", "not_prized"];
const CARD_FACTS = ["prized", "in_deck", "copies", "in_top", "in_bottom"];
const normaliseFacts = (a) => {
  const out = { ...a };
  for (const key of SPLIT_FACTS) if (Array.isArray(out[key])) out[key] = out[key].flatMap((f) => splitNames(f.card).map((card) => ({ ...f, card })));
  for (const key of SPLIT_NAME_LISTS) if (Array.isArray(out[key])) out[key] = out[key].flatMap(splitNames);
  for (const key of CARD_FACTS) {
    const bad = (out[key] || []).find((f) => String(f.card).includes("|"));
    if (bad) throw new Error(`The fact ${key} has "${bad.card}": a fact about copies cannot name several cards with A|B (it would apply to no card). Write one entry per card. Only not_in_deck, not_prized, not_in_top and not_in_bottom accept A|B (no copy of any of them).`);
  }
  for (const key of ["known_top", "known_bottom"]) {
    const bad = (out[key] || []).find((c) => String(c).includes("|"));
    if (bad) throw new Error(`The fact ${key} has "${bad}": a known card is one card, not A|B.`);
  }
  return out;
};

// `facts` and the fields given next to it are ADDED together: lists are merged (an entry for the same card and depth in the fields
// replaces the one in `facts`), other fields given directly win.
const mergeFacts = (fromFacts, direct) => {
  const merged = { ...fromFacts };
  for (const [key, value] of Object.entries(direct)) {
    const before = fromFacts[key];
    if (!Array.isArray(value) || !Array.isArray(before)) merged[key] = value;
    else if (value.every((v) => typeof v === "string")) merged[key] = [...new Set([...before, ...value])];
    else merged[key] = [...before.filter((b) => !value.some((v) => v.card === b.card && v.depth === b.depth)), ...value];
  }
  return merged;
};

const factsRequest = (all) => {
  const a = normaliseFacts(mergeFacts(all.facts || {}, all));
  return given({
    prizes: a.prizes,
    prized: a.prized,
    inDeck: a.in_deck,
    notInDeck: a.not_in_deck,
    notPrized: a.not_prized,
    inTop: a.in_top,
    inBottom: a.in_bottom,
    notInTop: a.not_in_top,
    notInBottom: a.not_in_bottom,
    knownTop: a.known_top,
    knownBottom: a.known_bottom,
    copies: a.copies,
  });
};

server.registerTool(
  "odds_state",
  {
    description:
      "ALWAYS give the decklist when you have it: it is optional, but only with it do you get `unseenCopies`, `knownInDeck` (copies seen earlier in the game and now back in the deck: not Prized, already in `facts.in_deck`) and `prizeReading` (the chance of each unseen card being Prized, and how many copies are certainly in the deck). " +
      "Turn the position (and an optional decklist) into the input the odds tools need: the pool (deck size, unknown Prize cards, hidden hand), what is in the hand, in play (with attached cards), the Stadium and in the discard pile, the unseen copies of each decklist card, and `facts` in the shape draw_odds, draw_chain and check_plan.odds accept. " +
      "Call it first, then ADD what you know from the card effects and the log that the position cannot tell (a card put on top or bottom, \"a Pokémon is in the top 6\", known Prize cards, copies in the deck) to `facts` and pass the result as `facts` to the odds tool. " +
      "`facts` holds only what the log really shows (the number of Prize cards, a card known to be on top of the deck); nothing is guessed. With a decklist the answer also has `prizeReading`: every unseen card with its count and its chance of being (at least one copy / all copies) a Prize card; no card is known Prized or not Prized unless a card effect proved it. Works for the recorder (red) by default; for the opponent pass player `blue`.",
    inputSchema: {
      link: z.string().describe("Viewer link, TrainingCourt link, or fixture path (the position)"),
      decklist: z.string().optional().describe("Optional: with it the unseen copies of each card are listed"),
      player: z.string().optional().describe("`red` (default, the recorder), `blue`, or a player name"),
      section: z.number().int().min(0).optional(),
      group: z.number().int().min(0).optional(),
    },
  },
  async ({ link, decklist, player, section, group }) => {
    try {
      const { linker, at, request } = await replayRequest(link, section, group);
      const result = await bridge.ask("oddsState", { ...request, ...at, ...given({ decklist, player }) });
      if (linker) result.position.viewerLink = linker.to(result.position.section, result.position.group);
      const reading = prizeReading(result);
      if (reading) result.prizeReading = reading;
      return text(result);
    } catch (e) {
      return failed(e);
    }
  }
);

server.registerTool(
  "draw_odds",
  {
    description:
      "Probabilities of drawing specific cards from a position (or, with no link, from a situation you describe: deck_size, hand, in_play, discard, facts), given the player's 60-card decklist (paste it as lines like `4 Boss's Orders SVI 172`; set codes are optional). " +
      "Works out the unseen cards (decklist minus everything the player has seen: in play, attached, hand, discard, Stadium), then gives for each target and each number of draws " +
      "P(at least one), P(exactly k), the expected number of copies, and the chance the copies are in the Prize cards. " +
      "A target is a card name; `A|B` means any of those cards. Defaults to the recorder (red); for the opponent pass player `blue` and their decklist (their hidden hand then counts as unseen). " +
      "Check `warnings`: they say when the decklist and the game's card counts do not match, in which case the odds are approximate. " +
      "FACTS (in_top, not_in_top, in_bottom, in_deck, prized, known_top, copies, ...) say where cards are, from the log or from card effects you know happened; with any of them the odds are exact for that knowledge (same engine as draw_chain), and the decklist is optional. Facts are never derived from one another: say each one you know.",
    inputSchema: {
      link: z.string().optional().describe(linkOrSituation),
      ...situationFields,
      decklist: z.string().optional().describe("The 60-card decklist, one `count name [set number]` per line. Optional when facts say where the cards are"),
      targets: z.array(z.string()).min(1).max(20).describe("Card names to compute odds for; `A|B` for any of several"),
      draws: z.array(z.number().int().min(1).max(60)).optional().describe("Numbers of cards drawn from the top of the deck (default 1, 2, 3, 5, 7, 10)"),
      ...factFields,
      player: z.string().optional().describe("`red` (default, the recorder), `blue`, or a player name"),
      section: z.number().int().min(0).optional(),
      group: z.number().int().min(0).optional(),
    },
  },
  async ({ link, decklist = "", targets, draws, player, section, group, deck_size, hand, in_play, discard, ...facts }) => {
    try {
      if (!link) {
        if (deck_size === undefined) throw new Error("Without a link, give deck_size (and hand, in_play, discard, facts) to describe the situation.");
        const result = await bridge.ask("oddsFree", { decklist, targets, ...(draws ? { draws } : {}), ...(player ? { player } : {}), ...factsRequest(facts), ...situationRequest({ deck_size, hand, in_play, discard }) });
        return text(result);
      }
      const { linker, at, request } = await replayRequest(link, section, group);
      const result = await bridge.ask("odds", { ...request, ...at, decklist, targets, ...(draws ? { draws } : {}), ...(player ? { player } : {}), ...factsRequest(facts) });
      if (linker) result.position.viewerLink = linker.to(result.position.section, result.position.group);
      return text(result);
    } catch (e) {
      return failed(e);
    }
  }
);

const condition = z.object({
  card: z.string().optional().describe("A card name, or A|B for any of several (for zone limit_left: the limit's name; not needed for size:<pile>)"),
  atLeast: z.number().int().min(0).optional().describe("Default 1, or 0 when only atMost is given ({card, atMost: 0} means none of it)"),
  atMost: z.number().int().min(0).optional(),
  zone: z
    .union([z.string(), z.array(z.string()).min(1)])
    .optional()
    .describe(
      "WHERE the copies are counted (default hand). `<pile>`: in that pile now (a pile name you chose, or hand / board / discard; board is what is in play already plus what the chain put there); `moved:<pile>`: only what the chain moved INTO that pile (a goal on `moved:board` counts only what the chain attached or benched); `size:<pile>`: the number of cards in the pile, known or not (no `card`); " +
        "stack_top / stack_bottom (goals only): among the first `depth` cards of that end of the stack; stacked: copies sitting in the known top / bottom blocks of the stack (cards the chain put there); revealed: among the cards just revealed (use it in `when` to branch on what you saw); offer_pending: 1 while revealed cards are on offer (see offer_revealed); limit_left: the uses left of the limit named in `card` (see change_limit). A list (or names joined with `+`) sums the zones: [hand, moved:board] is what a goal of \"in hand or newly attached\" counts"
    ),
  depth: z.number().int().min(1).max(60).optional().describe("For zone stack_top / stack_bottom: how many cards from that end"),
});
// A goal says where it counts the copies: there is no default.
const goalCondition = condition.extend({ zone: condition.shape.zone.unwrap() });
const pilesSchema = z
  .array(z.object({ name: z.string(), cards: z.array(z.object({ card: z.string(), count: z.number().int().min(1).optional() })).optional().describe("The known cards in it, each with its number of copies (default 1)") }))
  .max(6)
  .optional()
  .describe("Extra named piles to start with (hand, board and discard exist already, from the position or from `hand` / `in_play` / `discard`): a Lost Zone, a second player's hand, a separate attacker. A pile's size is the number of cards listed; anything you move into a pile that is not declared starts it empty");
const place = z.string().describe("A place: a pile name (hand, board, discard, or one you declared in `piles`), `revealed` (the cards just revealed), `stack` (the stack: the deck), `stack_top`, `stack_bottom` or `hidden` (the Prize cards)");
const plainAction = z.object({
  do: z.enum(["reveal", "put", "move", "shuffle_stack", "shuffle_into_stack", "remove_any", "change_limit", "offer_revealed", "close_offer"]),
  from: z.string().optional().describe("reveal: stack_top (default), stack_bottom or hidden. move: the place the cards come from"),
  to: place.optional().describe("put / move: where it goes"),
  card: z.string().optional().describe("move: the card (A|B: first one present is taken)"),
  count: z.number().int().min(1).max(20).optional().describe("reveal / remove_any: how many cards; move: how many copies (default 1)"),
  pile: z.string().optional().describe("shuffle_into_stack / remove_any: the pile"),
  name: z.string().optional().describe("change_limit: the name of the limit (the same name an event carries in `limits`)"),
  by: z.number().int().min(-20).max(20).optional().describe("change_limit: how many uses to add (negative: take away; the uses left never go below none)"),
});
// `choose` is the LAST action of an event: after what was revealed or looked at so far, the player picks ONE of the options, whichever
// gives the first goal the best chance (the pick can see the cards revealed). It is written out as plain events by `expandChoices`.
const action = plainAction.extend({
  do: z.enum(["reveal", "put", "move", "shuffle_stack", "shuffle_into_stack", "remove_any", "change_limit", "offer_revealed", "close_offer", "choose"]),
  options: z
    .array(z.object({ label: z.string().describe("Shown in the answer, e.g. `take Fire`"), when: z.array(condition).optional().describe("Extra conditions for this option (zone `revealed` = among the cards just revealed). A move from `revealed` adds its own"), actions: z.array(plainAction).describe("What this pick does, e.g. move the Energy from revealed to board, then put the rest on the stack_bottom") }))
    .min(2)
    .max(6)
    .optional()
    .describe("choose: the picks to choose between. Each one's actions run after the actions before `choose`; put the shared tail (e.g. `put`) in each option"),
  otherwise: z.array(plainAction).optional().describe("choose: what happens when no option is played (the revealed cards go back on top by default)"),
});

const eventSchema = z.object({
  label: z.string().optional().describe("What it is, for the answer"),
  when: z.array(condition).optional().describe("All must hold for the event to happen"),
  actions: z.array(action).optional().describe("State changes, in order. A `move` out of a pile also needs those cards to be there (otherwise the event does not happen); `remove_any` needs that many cards in its pile"),
  optional: z.boolean().optional().describe("A CHOICE the player may make or skip (play Buddy-Buddy Poffin or not, use an optional Ability). The tool decides each time, from the state reached, whichever gives the FIRST goal the best chance, and reports the decision (decisions: situations, probability, bestToPlay, chanceIfPlayed, chanceIfSkipped). Events are in play order; an optional event skipped is simply not played."),
  repeat: z.number().int().min(1).max(10).optional().describe("Run the event up to this many times in a row (default 1)"),
  once: z.boolean().optional().describe("The event can happen at most once (events with the same label share the mark): one Supporter, one Ability use per Pokémon, a card that is played once. Without it an event can be repeated by listing it twice"),
  limits: z
    .array(z.object({ name: z.string().describe("Any name you choose for the limit, e.g. 'supporter'. The tool gives it no meaning: it only counts the events that carry it"), max: z.number().int().min(1).optional().describe("How many events carrying this name can happen (default 1)") }))
    .optional()
    .describe("Named limits the event counts against: once `max` events with the same name have happened, no further event with that name can. This is how you write the game's per-turn rules without gating events on each other with `when` conditions (which needs extra card names). You translate the rule: the turn's one Supporter is `[{name: 'supporter', max: 1}]` on every event that plays one (Judge, Lillie's Determination, Crispin... any two of them exclude each other); the one manual Energy attachment from the hand is `[{name: 'attach', max: 1}]` (not an Ability or card effect that attaches); an Ability that may be used twice is `[{name: 'that-ability', max: 2}]`. An event can carry several limits and then counts against all of them"),
});

const chooseOrder = z
  .array(eventSchema.extend({ label: z.string() }))
  .min(2)
  .max(6)
  .optional()
  .describe(
    "ACTIONS THE PLAYER MAY PLAY IN ANY ORDER, each at most once, choosing the next one from what has been revealed so far (Roar, Ultra Ball, Crispin, an attach...). The tool solves the best next action in every situation (backward induction on the first goal) and reports it in `decisions`, so you get a playbook: 'after Roar 1 shows 4 Energy do X, after 0 do Y'. Each needs a unique `label`; give conditions in `when` (Roar needs a Mega Rayquaza ex in play: when {card, zone:'board'}). Use it instead of trying orders one by one with `alternatives`; events in `events` run first, in order. At most 6 actions and 8 distinct card names in all"
  );

// An event whose last action is `choose` becomes plain events the engine solves:
//   the event itself (its actions, then `offer_revealed`: keep what is revealed for the pick),
//   one optional event per option (needs the offer pending, starts with `close_offer`), then one "(default)" event for no pick (the `otherwise` actions).
// The optional events come in order and the best policy plays at most one: the first one it plays closes the offer.
const DEFAULT_SUFFIX = " (default)";
function expandChoices(e) {
  const actions = e.actions || [];
  const at = actions.findIndex((a) => a.do === "choose");
  if (at === -1) return [e];
  if (at !== actions.length - 1) throw new Error("`choose` must be the last action of its event: put what follows into each option.");
  const last = actions[at];
  if (!last.options || last.options.length < 2) throw new Error("`choose` needs `options` (at least two).");
  const name = e.label || "event";
  const pending = [{ zone: "offer_pending", atLeast: 1 }];
  return [
    { ...e, actions: [...actions.slice(0, at), { do: "offer_revealed" }] },
    ...last.options.map((o) => {
      // An option that takes a named card from the cards looked at needs that card to be there.
      const takes = o.actions.filter((a) => a.do === "move" && (a.from || "") === "revealed" && a.card).map((a) => ({ card: a.card, zone: "revealed" }));
      return { label: `${name}: ${o.label}`, optional: true, when: [...pending, ...takes, ...(o.when || [])], actions: [{ do: "close_offer" }, ...o.actions] };
    }),
    { label: `${name}${DEFAULT_SUFFIX}`, when: pending, actions: [{ do: "close_offer" }, ...(last.otherwise || [])] },
  ];
}

// A case adds to the call's facts: in_deck, prized, copies, in_top ... lists are MERGED with the base ones (a case entry replaces the base
// entry for the same card and depth), so a case that says "Red Card is in the deck" keeps the base's "Stamp is in the deck". The
// situation itself (deck_size, hand, in_play, discard), prizes and the exact-stack facts (known_top / known_bottom) are replaced.
const REPLACED_BY_CASE = new Set(["deck_size", "hand", "in_play", "discard", "prizes", "known_top", "known_bottom"]);
const applyCase = (base, override) => {
  const merged = { ...base };
  for (const [key, value] of Object.entries(override)) {
    const before = base[key];
    if (REPLACED_BY_CASE.has(key) || !Array.isArray(value) || !Array.isArray(before)) {
      merged[key] = value;
    } else if (value.every((v) => typeof v === "string")) {
      merged[key] = [...new Set([...before, ...value])];
    } else {
      const same = (a, b) => a.card === b.card && a.depth === b.depth;
      merged[key] = [...before.filter((b) => !value.some((v) => same(v, b))), ...value];
    }
  }
  return merged;
};

// What changes between the cases: the weighted chance (when cases carry a weight) and, against the first case, which opening
// and which rules of play ("A over B") appear or disappear. This is the answer to "does the situation change the play?".
const casesSummary = (rows) => {
  const rules = (row) => new Set((row.choicePatterns || []).map((p) => `${p.best.join(" + ")} over ${p.over}`));
  const base = rules(rows[0]);
  const weighted = rows.every((r) => r.weight !== undefined) && rows.some((r) => r.weight > 0);
  const total = weighted ? rows.reduce((sum, r) => sum + r.weight, 0) : 0;
  return {
    ...(weighted ? { weightedProbability: Math.round(rows.reduce((sum, r) => sum + r.weight * (r.probability || 0), 0) / total * 10000) / 10000 } : {}),
    comparedWith: rows[0].label,
    cases: rows.map((r, i) => {
      const mine = rules(r);
      return {
        label: r.label,
        probability: r.probability,
        opening: r.opening,
        ...(i === 0 ? {} : { openingChanged: r.opening !== rows[0].opening, newRules: [...mine].filter((x) => !base.has(x)), droppedRules: [...base].filter((x) => !mine.has(x)) }),
      };
    }),
  };
};

// ROTOMI_PROJECT=0 turns off the engine's state projection (debugging only: it must never change an answer).
const chainRequest = ({ decklist = "", events, alternatives, choose_order, limits, piles, goals, include_hand, player, simulate, samples, exact_transitions, max_bounds_width, ...facts }) => {
  const fix = (list) => list.flatMap(expandChoices).map((e) => given({ ...e }));
  // Any order: the set, optional and once each, repeated as many times as there are actions: every order is one way through.
  // An action with a `choose` is played as a whole: only its first event is the optional, once one.
  const asPass = (e) => expandChoices(e).map((x, i) => (i === 0 ? { ...x, optional: true, once: true } : x));
  const passes = choose_order ? Array.from({ length: choose_order.length }, () => choose_order.flatMap(asPass)).flat() : [];
  const withPasses = (list) => (choose_order ? [...(list || []), ...passes] : list);
  return {
    decklist,
    ...given({ events: (events || choose_order) && fix(withPasses(events)), alternatives: alternatives && alternatives.map((a) => ({ label: a.label, events: fix(withPasses(a.events)) })) }),
    goals,
    ...given({ includeHand: include_hand, player, limits, piles }),
    // A `choose_order` playbook needs the exact decisions: it is never estimated unless that is asked for outright.
    ...given({ simulate: choose_order && simulate !== "always" ? "never" : simulate, samples, exact_transitions, max_bounds_width, project: process.env.ROTOMI_PROJECT === "0" ? false : undefined }),
    ...factsRequest(facts),
  };
};

// For `choose_order`: the actions the best policy really plays, per situation (what is in hand / on the board / in the discard),
// in the order they come up, with how likely the situation is and the chance of success after playing the action.
function playbookOf(result, options = {}) {
  if (!Array.isArray(result.decisions)) return result;
  const rows = [];
  for (const d of result.decisions) {
    for (const x of d.situations) {
      if (x.bestToPlay && x.probability > 0) rows.push({ action: d.label, situation: x.situation, probability: x.probability, successIfPlayed: x.chanceIfPlayed, ...(x.chanceIfPlayed === 0 ? { hopeless: true } : {}), order: d.event });
    }
  }
  rows.sort((a, b) => a.order - b.order || b.probability - a.probability);
  const allRows = rows.map(({ order, ...r }) => r);
  // Per action: in how many situations the best policy plays it and how likely it is played at all (situations never overlap).
  const byAction = new Map();
  for (const r of allRows) {
    const a = byAction.get(r.action) || { action: r.action, situations: 0, probabilityPlayed: 0, hopelessSituations: 0 };
    a.situations += 1;
    a.probabilityPlayed = Math.min(1, a.probabilityPlayed + r.probability);
    if (r.hopeless) a.hopelessSituations += 1;
    byAction.set(r.action, a);
  }
  result.playbookSummary = [...byAction.values()].map((a) => ({ ...a, probabilityPlayed: Math.round(a.probabilityPlayed * 1e4) / 1e4 }));
  result.playbook = allRows;
  // Situations where several different actions could be played next: the best one, the runner-up and the gap in success chance.
  // Every situation counts, however unlikely: the engine lists every playable action (`options`) per situation.
  const groups = new Map();
  for (const d of result.decisions) {
    for (const x of d.situations) {
      const g = groups.get(x.situation) || { situation: x.situation, probability: 0, options: new Map() };
      g.probability = Math.max(g.probability, x.probability);
      g.options.set(d.label, Math.max(g.options.get(d.label) ?? 0, x.chanceIfPlayed));
      for (const o of x.options || []) g.options.set(o.action, Math.max(g.options.get(o.action) ?? 0, o.chance));
      groups.set(x.situation, g);
    }
  }
  const points = [];
  for (const g of groups.values()) {
    const sorted = [...g.options.entries()].sort((a, b) => b[1] - a[1]);
    if (sorted.length < 2) continue;
    const top = sorted[0][1];
    const best = sorted.filter(([, v]) => top - v < 1e-9).map(([k]) => k);
    const next = sorted.find(([, v]) => top - v >= 1e-9);
    if (!next) continue;
    points.push({ situation: g.situation, probability: g.probability, best, bestChance: top, runnerUp: next[0], runnerUpChance: next[1], gapPp: Math.round((top - next[1]) * 1000) / 10 });
  }
  points.sort((a, b) => b.probability - a.probability);
  result.choicePoints = points;
  // The same choice grouped by what it is (which action wins over which): rare situations stay visible next to common ones.
  const patterns = new Map();
  for (const pt of points) {
    const key = `${pt.best.join("/")} over ${pt.runnerUp}`;
    const g = patterns.get(key) || { best: pt.best, over: pt.runnerUp, situations: 0, probability: 0, gapPpMin: Infinity, gapPpMax: -Infinity, examples: [] };
    g.situations += 1;
    g.probability += pt.probability;
    g.gapPpMin = Math.min(g.gapPpMin, pt.gapPp);
    g.gapPpMax = Math.max(g.gapPpMax, pt.gapPp);
    if (g.examples.length < 3) g.examples.push({ situation: pt.situation, probability: pt.probability, bestChance: pt.bestChance, runnerUpChance: pt.runnerUpChance });
    patterns.set(key, g);
  }
  result.choicePatterns = [...patterns.values()];
  // Long answers are unreadable: by default only the most likely rows (kept in play order) and the biggest-impact choice points.
  // `detail: true` returns everything.
  const maxRows = options.detail ? Infinity : options.maxRows ?? 20;
  if (allRows.length > maxRows) {
    const keep = new Set([...allRows.keys()].sort((i, j) => allRows[j].probability - allRows[i].probability).slice(0, maxRows));
    result.playbook = allRows.filter((_, i) => keep.has(i));
    result.playbookRows = { shown: result.playbook.length, total: allRows.length, note: "Only the most likely rows are shown (still in play order); playbookSummary covers every action; pass detail: true for all rows, or max_rows for more." };
  }
  if (points.length > maxRows) {
    result.choicePoints = [...points].sort((a, b) => b.probability * b.gapPp - a.probability * a.gapPp).slice(0, maxRows);
    result.choicePointsShown = { shown: result.choicePoints.length, total: points.length, note: "The choice points with the biggest probability × gap; choicePatterns covers all of them. detail: true for all." };
  }
  // The passes the server expanded the actions into are not events the player has: drop them from the answer.
  delete result.events;
  result.playbookNote = "A row with `hopeless: true` is a situation where no action reaches the goal (success 0 whatever is played): it is not an error, the goal is out of reach from there. `situation` names what is in hand, on the board and discarded, and which actions were already played. Rows are in play order. Each is an action the best policy plays when the situation is as described (what the player knows); an action that is not listed for a situation is not played there. The first row is the opening action; later rows show how the next action depends on what was revealed.";
  delete result.decisions;
  return result;
}

// An event that can never happen makes every later figure meaningless: say so (usually its `when` names the wrong zone or count, or a card has no copies).
function finishChain(result, given_, options = {}) {
  const optionalLabels = new Set();
  const lists = [given_.events, ...(given_.alternatives || []).map((a) => a.events), given_.choose_order];
  for (const list of lists) for (const e of list || []) if (e.optional || list === given_.choose_order) optionalLabels.add(e.label);
  if (given_.choose_order) playbookOf(result, options);
  else if (!options.detail) {
    // Each decision keeps its 12 most likely situations (they come sorted): with `alternatives` the decisions sit inside each
    // alternative, and left whole they were 100 kB+ per alternative (answers of 300-400 kB).
    for (const node of [result, ...(result.alternatives || [])]) {
      if (!Array.isArray(node.decisions)) continue;
      for (const d of node.decisions) {
        if (d.situations.length > 12) d.situationsNotShown = d.situations.length - 12;
        d.situations = d.situations.slice(0, 12);
      }
    }
  }
  flagCertainGoals(result);
  flagImpossibleEvents(result, optionalLabels);
  addVerdict(result);
  return result;
}

// The answer in a few lines, to report as it stands: how each figure was got (exact, bounded, refined, simulated), the best line
// and its margin, whether the ranges leave the winner in doubt, and every warning. Built last, so it sees the warnings added above.
function addVerdict(result) {
  const s = summariseResult(result);
  const rows = (s.alternatives || (s.goals ? [{ label: "(this chain)", goals: s.goals, how: s.how, lostMass: s.lostMass, standardError: s.standardError, range: s.range }] : [])).filter((r) => r.goals && typeof r.goals[0] === "number");
  if (!rows.length) return;
  const pct = (x) => `${(x * 100).toFixed(1)}%`;
  const low = (r) => (r.range ? r.range[0] : r.standardError ? r.goals[0] - 2 * r.standardError : r.goals[0]);
  const high = (r) => (r.range ? r.range[1] : r.standardError ? r.goals[0] + 2 * r.standardError : r.goals[0]);
  const lines = rows.map((r) => ({
    label: r.label,
    chance: pct(r.goals[0]),
    how: r.how || "exact",
    ...(r.range ? { between: `${pct(r.range[0])} and ${pct(r.range[1])}` } : {}),
    ...(r.standardError ? { standardError: `${(r.standardError * 100).toFixed(2)} points` } : {}),
  }));
  const sorted = [...rows].sort((a, b) => b.goals[0] - a.goals[0]);
  const verdict = { lines, allExact: rows.every((r) => (r.how || "exact") === "exact") };
  if (sorted.length > 1) {
    verdict.best = sorted[0].label;
    verdict.marginPoints = Math.round((sorted[0].goals[0] - sorted[1].goals[0]) * 1000) / 10;
    verdict.winnerClear = low(sorted[0]) > high(sorted[1]);
    // The line that does nothing special (labelled hold / do nothing / baseline / skip), when there is one: how much the best line gains over it.
    const base = rows.find((r) => /\b(hold|do nothing|nothing|baseline|skip|without|no )/i.test(r.label || ""));
    if (base) {
      verdict.baseline = base.label;
      if (base === sorted[0]) verdict.baselineIsBest = true;
      else verdict.gainOverBaselinePoints = Math.round((sorted[0].goals[0] - base.goals[0]) * 1000) / 10;
    }
  }
  const warnings = [...new Set([result, ...(result.alternatives || [])].flatMap((n) => (Array.isArray(n.warnings) ? n.warnings : [])))];
  if (warnings.length) verdict.warnings = warnings;
  verdict.note = "Report these lines as they stand: say `exact` only where how is exact, give the range for bounded or refined lines, quote every warning, and do not call a winner clear when winnerClear is false. Also state your assumptions: how each card's text was modelled (see `modelled`) and where that differs from what the user described.";
  result.verdict = verdict;
}

// What was modelled, in one line per event, so the answer can state its assumptions and the user can compare them with the
// situation they described (the engine only knows what was typed in: a card effect that was left out or simplified is invisible).
function describeNeed(n) {
  const bound = n.atLeast !== undefined ? `>=${n.atLeast}` : n.atMost !== undefined ? `<=${n.atMost}` : "";
  return `${n.card}${bound ? " " + bound : ""}${n.zone ? " in " + n.zone : ""}`;
}
function describeAction(a) {
  const { do: kind, ...rest } = a || {};
  const bits = Object.entries(rest).map(([k, v]) => (typeof v === "object" ? `${k}=${JSON.stringify(v)}` : `${k}=${v}`));
  return bits.length ? `${kind}(${bits.join(", ")})` : String(kind);
}
function describeEvents(events) {
  return (events || []).map((e) => {
    const flags = [e.optional ? "optional" : null, e.once ? "once" : null].filter(Boolean).join(", ");
    const when = e.when && e.when.length ? ` when ${e.when.map(describeNeed).join(" and ")}` : "";
    const limits = e.limits && e.limits.length ? ` limits ${e.limits.map((l) => `${l.name}<=${l.max}`).join(", ")}` : "";
    return `${e.label || "(unnamed)"}${flags ? " [" + flags + "]" : ""}${when}${limits}: ${(e.actions || []).map(describeAction).join("; ")}`;
  });
}

// ---- Checking a request against the verified examples -------------------------------------------------------------------------
const canon = (v) => JSON.stringify(v, (k, x) => (x && typeof x === "object" && !Array.isArray(x) ? Object.fromEntries(Object.keys(x).sort().map((key) => [key, x[key]])) : x));
const shortJson = (v) => { const t = typeof v === "string" ? v : JSON.stringify(v); return t === undefined ? "(none)" : t.length > 110 ? `${t.slice(0, 110)}…` : t; };
const STRUCTURE_KEYS = new Set(["events", "alternatives", "goals", "link", "decklist", "detail", "max_rows", "check_only", "simulate", "exact_transitions", "seed", "include_hand", "player", "section", "group"]);
function diffEventLists(yours = [], theirs = [], where) {
  const out = [];
  const by = (list) => new Map(list.map((e, i) => [e.label || `#${i + 1}`, e]));
  const a = by(yours), b = by(theirs);
  for (const [label, e] of a) {
    if (!b.has(label)) out.push(`${where}: event "${label}" is not in the example`);
    else if (canon(e) !== canon(b.get(label))) out.push(`${where}: event "${label}" differs (yours ${shortJson(e)} / example ${shortJson(b.get(label))})`);
  }
  for (const label of b.keys()) if (!a.has(label)) out.push(`${where}: example has event "${label}" which yours lacks`);
  const orderA = [...a.keys()].filter((l) => b.has(l)).join("|"), orderB = [...b.keys()].filter((l) => a.has(l)).join("|");
  if (orderA !== orderB) out.push(`${where}: the shared events are in a different order`);
  return out;
}
function diffAgainstExample(req, ex) {
  const out = [];
  for (const k of new Set([...Object.keys(req), ...Object.keys(ex)])) {
    if (STRUCTURE_KEYS.has(k)) continue;
    if (canon(req[k]) !== canon(ex[k])) out.push(`${k}: yours ${shortJson(req[k])} / example ${shortJson(ex[k])}`);
  }
  if (canon(req.goals) !== canon(ex.goals)) out.push(`goals: yours ${shortJson(req.goals)} / example ${shortJson(ex.goals)}`);
  const ra = req.alternatives, ea = ex.alternatives;
  if (!!ra !== !!ea) out.push(ra ? "yours has alternatives, the example is a single chain" : "the example has alternatives, yours is a single chain");
  else if (ra) {
    if (ra.length !== ea.length) out.push(`alternatives: yours ${ra.length} / example ${ea.length}`);
    for (let i = 0; i < Math.min(ra.length, ea.length); i++) out.push(...diffEventLists(ra[i].events, ea[i].events, `alternative ${i + 1} (${ra[i].label})`));
  } else out.push(...diffEventLists(req.events, ex.events, "events"));
  return out;
}
// Which verified example the request is closest to, what differs, and (when it IS the example) whether the numbers reproduce.
function exampleCheck(request, verdict) {
  let best;
  for (const ex of exampleIndex()) {
    let input;
    try { input = JSON.parse(fs.readFileSync(path.join(examplesDir, ex.file), "utf8")); } catch { continue; }
    const differences = diffAgainstExample(request, input);
    if (!best || differences.length < best.differences.length) best = { ex, differences };
  }
  if (!best || best.differences.length > 40) return undefined;
  const { ex, differences } = best;
  const out = { name: ex.name, verified: ex.verified, differenceCount: differences.length };
  if (differences.length === 0 && ex.baseline && verdict) {
    const tol = ex.baseline.tolerancePoints ?? 0.1;
    const wanted = ex.baseline.percent;
    const wantedList = typeof wanted === "object" ? wanted : null;
    const bad = [];
    for (const l of verdict.lines) {
      const exp = wantedList ? wantedList[l.label] : undefined;
      const got = parseFloat(l.chance);
      if (exp !== undefined && Math.abs(got - exp) > tol) bad.push(`${l.label}: got ${l.chance}, verified ${exp}%`);
    }
    out.baseline = bad.length ? `DIFFERS from the verified numbers (${bad.join("; ")}). Something in the build or the engine changed: say so, do not report these as the example's answer.` : "matches the verified numbers";
  } else if (differences.length) {
    out.differences = differences.slice(0, 15);
    if (differences.length > 15) out.differencesNotShown = differences.length - 15;
    out.note = "Only these differences from the closest verified example can explain a gap to its numbers (see `verified`). If a number differs from it, say which difference moved it, or run the example unchanged and change one thing at a time.";
  }
  return out;
}

// ---- Cheap sanity checks on the model, for check_only --------------------------------------------------------------------------
function modelChecks(req) {
  const names = (c) => String(c).split("|").map((x) => x.trim()).filter(Boolean);
  const walk = (x, into) => {
    if (Array.isArray(x)) x.forEach((y) => walk(y, into));
    else if (x && typeof x === "object") {
      if (typeof x.card === "string") names(x.card).forEach((n) => into.add(n));
      for (const v of Object.values(x)) walk(v, into);
    }
  };
  const known = new Set(), touched = new Set(), goalNames = new Set(), handNames = new Set();
  for (const [k, v] of Object.entries(req)) if (!["events", "alternatives", "goals", "link", "decklist"].includes(k)) walk(v, known);
  walk(req.hand, handNames);
  const lists = [req.events, ...(req.alternatives || []).map((a) => a.events)].filter(Boolean);
  lists.forEach((l) => walk(l, touched));
  walk(req.goals, goalNames);
  const out = [];
  const counters = new Set();
  for (const l of lists) for (const e of l) for (const lim of e.limits || []) counters.add(lim.name);
  for (const g of goalNames) if (!touched.has(g) && !known.has(g) && !counters.has(g) && g !== "win") out.push(`Goal names "${g}", but no event moves it and nothing in the start state or facts mentions it: it can only be drawn if it is in \`copies\` or the pool. Check the spelling and whether the goal is reachable.`);
  const reshuffles = JSON.stringify(lists).includes("shuffle");
  for (const h of handNames) if (!touched.has(h) && !goalNames.has(h) && !reshuffles) out.push(`Hand card "${h}" is never used by an event or a goal: it plays no part in the model (fine if it truly cannot matter; say so in the assumptions).`);
  for (const t of touched) if (!goalNames.has(t) && !known.has(t) && !counters.has(t) && !handNames.has(t) && t.length) out.push(`Events name "${t}", which is in no start state, copies or facts: events that need it will never fire unless it is drawn.`);
  return [...new Set(out)];
}

function addModelled(result, { events, alternatives, choose_order, goals, deck_size, hand, in_play, discard, facts }) {
  const modelled = {
    note: "What was typed into the engine, nothing more. In the answer, say in a few lines how each card's text was modelled and where this differs from the situation the user described (simplified or left-out effects, assumed unknowns).",
    ...(deck_size !== undefined ? { start: { deck_size, hand, in_play, discard } } : {}),
    ...(facts && Object.keys(facts).length ? { facts } : {}),
    ...(alternatives ? { alternatives: alternatives.map((a) => ({ label: a.label, events: describeEvents(a.events) })) } : {}),
    ...(events ? { events: describeEvents(events) } : {}),
    ...(choose_order ? { choose_order: describeEvents(choose_order) } : {}),
    ...(goals ? { goals: goals.map(describeNeed) } : {}),
  };
  result.modelled = modelled;
}

// verdict and modelled first (a client that shows only the start of a long answer still sees them), then the example check.
function finalise(done, input) {
  addModelled(done, input);
  const check = exampleCheck(input.request, done.verdict);
  if (check) {
    done.modelled.closestExample = check;
    usage.annotate({ closestExample: check.name, exampleDifferences: check.differenceCount, ...(check.baseline ? { baseline: check.baseline.startsWith("matches") ? "matches" : "differs" } : {}) });
  }
  return Object.assign({ verdict: done.verdict, modelled: done.modelled }, done);
}

// A first goal that is exactly certain (or impossible) in EVERY alternative tells the reader nothing about the choice, and in
// practice it meant the goal was mis-built (read as always true, or never reachable). Said once, on the result.
function flagCertainGoals(result) {
  const nodes = Array.isArray(result.alternatives) && result.alternatives.length ? result.alternatives : [result];
  const firsts = nodes.map((n) => n.goals && n.goals[0] && n.goals[0].probability);
  if (!firsts.every((p) => typeof p === "number")) return;
  const exact = nodes.every((n) => n.simulated === false || n.simulated === undefined);
  const allOne = firsts.every((p) => p >= 1 - 1e-9);
  const allZero = firsts.every((p) => p <= 1e-9);
  if (!exact || !(allOne || allZero)) return;
  result.warnings = [...(result.warnings || []), `The first goal is ${allOne ? "certain (100%)" : "impossible (0%)"} in ${nodes.length > 1 ? "every alternative" : "this chain"}, so it cannot tell the choices apart. Check how the goal is built: its \`zone\`, \`atLeast\`/\`atMost\` (a limit counter is read with zone limit_left), and that the cards it names are the ones the events move. Do not report these percentages as an answer.`];
}

function flagImpossibleEvents(node, optionalLabels = new Set()) {
  if (!node || typeof node !== "object") return node;
  if (Array.isArray(node.events)) {
    const never = node.events.filter((e) => e && e.probabilityItHappens === 0 && !optionalLabels.has(e.label) && !String(e.label).endsWith(DEFAULT_SUFFIX)).map((e) => e.label || `event ${e.n}`);
    if (never.length) {
      node.warnings = [...(node.warnings || []), `Event(s) with probability 0: ${never.join(", ")}. Later figures are computed without them. Check their \`when\`: it is tested at that moment and the zone defaults to hand, so a card an earlier event moved to the board (a Pokémon benched, an Energy attached) is no longer in hand: use zone board (or total), and count the Pokémon already in play too and that every card they need has copies (\`copies\`, \`in_deck\`, a decklist). Fix the input and run it again; do not abandon the tool.`];
    }
  }
  for (const value of Object.values(node)) if (value && typeof value === "object") flagImpossibleEvents(value, optionalLabels);
  return node;
}

server.registerTool(
  "draw_chain",
  {
    description:
      "FIRST call get_patterns (verified building blocks, and a list of examples; get_patterns with `example` gives a full chain input) and pick the chain closest to yours: start from it and adapt it, instead of building the model from nothing. USE THIS for any Pokémon TCG question like \"which route should I take\", \"which gives me more chance of success\", \"what are my chances of hitting X this turn\", \"should I use A before B\", \"does it help to shuffle first\": exact odds and the best choices (for a chain too big to follow completely: bounds, or a labelled estimate, see BUDGET) for a CHAIN of events where each one changes the state the next one sees. No replay link needed (without one, describe the situation with deck_size, hand, in_play, discard and facts); put each route in `alternatives`. Do not estimate such odds by hand, and if a figure comes back 0 or odd, read `warnings`, fix the input (usually a card with no `copies` / `in_deck`, or a `when` in the wrong zone) and run it again instead of simulating yourself.  \"how likely is it that this turn plays out as planned\" when cards are drawn, searched, put back, discarded or attached along the way. " +
      "BUDGET (read before building the first call). A CHAIN THAT DOES NOT FIT IS NO LONGER REFUSED (default `simulate: auto`): after 30 to 80 s you get a `bounded` answer (`probability` floor, `atMost` ceiling, `lostMass` the probability left out; measured on four oversized Judge/Lillie/Stamp turns: lost mass 1.4% to 8% at 3 million transitions) or, if the bounds are more than 0.1 apart, a `refined` answer (the left-out states sampled: an estimate with a small standard error, always between `floor` and `atMost`), or, if most of the probability had to be left out, a `simulated` estimate (the whole chain sampled, `standardError`, no `decisions`). Both say so in `method`; treat the gap as the honest uncertainty and still prefer splitting the question when the bounds are wide. `simulate: never` brings back the exact-or-refuse behaviour. Leave `simulate` out (do not try `never` for an exact figure, do not use `always` to tighten an estimate): a `simulated` answer is the weakest kind (its choices come from noisy playouts, so it can sit 1 to 4 points below the true best chance although its error bar is small), and alternatives must not be ranked by less than about 5 points when one of them is `simulated`. Measured costs: up to 4 actions about 1 s, 5 actions a few seconds, 6 actions with a Roar-style `choose` about 20 s; a `choose_order` of 5 or more actions that contains a hand reset (shuffle_into_stack of the hand) can go over the limit (5 million states or 3 million transitions: a `choose_order` is always exact, so it then stops after about 45 seconds with \"Too many states\"; some such shapes fit in seconds, others do not); fixed `events` or `alternatives` with several hand resets are cheap (measured: 4 resets, 312k states, 25 s). WHEN A `choose_order` WOULD NEED 5 OR MORE ACTIONS AND ONE IS A HAND RESET (Judge, Lillie's, Stamp), do not write it as a `choose_order`: write the same decision as fixed `alternatives`, one per order or timing you want to compare, with the resets and the other plays as `optional: true` events in each (the tool still decides each optional event from what it has seen, and the Supporters share one named limit, `limits: [{name: 'supporter', max: 1}]`, so only one is played). That shape is cheap even with several resets (a whole-turn model with Crispin, Judge, Lillie's and a Stamp dig ran in about 25 s), while the `choose_order` form of the same turn often fails after a minute. A `choose_order` run that fails with \"Too many states\" after about 45 seconds is that shape: do not retry it, rewrite it this way. So your FIRST call has at most 4 actions and, if it uses `choose_order`, at most one hand reset: answer a big question in parts (the core of the turn first, then one call per Supporter or per extra route, then `cases` for the unknowns) and combine the parts in your answer. Do not start with the whole turn in one chain hoping it fits: a chain that does not fit takes 30 to 80 s and gives bounds or an estimate instead of the exact chance, and a `choose_order` that does not fit gives nothing. TEMPLATE FOR \"SHOULD I PLAY JUDGE / LILLIE'S / STAMP NOW, OR AFTER MY DRAWS?\" (measured: 15 actions, 3 hand resets, 26k states, 10 s; the same question written as a choose_order was refused after a minute, four times; as one big chain it takes 30 to 80 s and gives bounds). Two `alternatives` with the SAME certain setup events. HOLD: the draws first (draw events, `[{do:'reveal',count:n},{do:'put',to:'hand'}]`, in the order you would really use them), then the hand-resets as `optional: true, limits: [{name: 'supporter', max: 1}]` events, each `{actions: [{do: 'move', card: <the Supporter>, from: 'hand', to: 'discard'}, {do: 'shuffle_into_stack', pile: 'hand'}, {do: 'reveal', count: N}, {do: 'put', to: 'hand'}]}`, and Stamp (not a Supporter) as a last `optional: true` event. PLAY NOW: the same, but the Supporter's reset event comes BEFORE the draws, NOT optional (it is the line being compared), still with `limits: [{name: 'supporter', max: 1}]`. Put what is known as `facts` (in_deck, not_in_bottom for a Roar that showed 4 cards, prizes) and the goal as one condition on the card that matters (`Judge|Unfair Stamp` at least 1 in the discard for 'a disruption was played'). Read each alternative's chance and the `decisions` of the HOLD line (which Supporter the best policy plays after which draws). Do not model: Supporters you will not play, coin flips, the attack. A card that sits in the hand but is named nowhere in the chain is fine (it is counted). " +
      "draw_odds answers for a fixed number of draws from the current pool; here the deck is a stack and every effect moves cards between places, so the odds of what follows change. " +
      "YOU translate each card's text into plain state changes (read it with describe_position / lookup_card first; never guess what a card does). The state is made of two kinds of containers. PILES: named bags of known cards with no order: `hand`, `board` (in play) and `discard` always exist, and you may declare more in `piles` ({name, cards:[{card,count}]}, e.g. a Lost Zone or a second player's hand), or just move cards into a new name. THE STACK: one ordered deck (the unseen cards in random order, plus any blocks the chain put on its top or bottom) with an optional HIDDEN part (the Prize cards: face down, so they may hold known and unknown cards). Plus `revealed`: the cards just revealed, before they are placed. A pile you never mention costs nothing; leave out what the question does not read. " +
      "Each event is a list of `actions`, in order: " +
      "reveal (count N, from stack_top (default) or stack_bottom: look at those cards: random, like a draw, or known where an earlier action put them; from hidden: turn over N cards of the hidden part, uniformly random among its cards, known ones included); " +
      "put (to: where everything still revealed goes: a pile, stack (shuffled in), stack_top or stack_bottom (a block in the order revealed), hidden); " +
      "move (one card named by `card` from a place to another: `from` a pile, revealed, stack (a SEARCH: found unless every copy left is hidden) or hidden; `to` a pile, stack_top, stack_bottom, stack (shuffled in) or hidden; a move out of a pile needs the card there, else the event does not happen); " +
      "shuffle_stack (forgets everything put on the top or bottom: cards are anywhere in the stack again); shuffle_into_stack (pile: the whole pile goes into the stack and the stack is shuffled: Judge, Lillie's Determination, Unfair Stamp use pile hand); remove_any (pile, count: N unnamed cards leave the pile, assumed not to matter: Ultra Ball's 2 discards, with the cards that matter written as moves); change_limit (see limits). " +
      "Revealed cards you do not place go back on top. `when` conditions (copies of a card in a zone, atLeast / atMost, or the size of a pile) decide whether the event happens at all (checked at that moment; zone defaults to hand: after an earlier event benched a Pokémon or attached an Energy, test zone `board`, e.g. {card:'Mega Rayquaza ex', zone:'board', atLeast:2} meaning the second copy is in play); `limits` count the uses of a rule or Ability (`change_limit` adds or takes uses away, zone `limit_left` reads what is left); `repeat` runs the event up to N times. " +
      "Cards put on the bottom or top are remembered, so later draws reach them in order (they matter once the unknown middle of the deck is used up), until a shuffle. " +
      "TRANSLATING CARDS: read the card with lookup_card, then reduce it to the few things this tool tracks (the stack, the piles, revealed, the hidden Prize part). Almost every card is one of these, so do not call an effect \"not representable\" before trying; a card that changes none of the cards the goal reads (Boss's Orders, Switch, retreat, damage, an effect on the opponent's board) is simply left out of the chain. Recipes (D = draw): DRAW N (Run Errand, Flip the Script, Lillie's after the shuffle): [{do:'reveal',count:N},{do:'put',to:'hand'}], once per Ability copy ({once:true}; with several copies a limit whose `max` is the number of copies, e.g. three Metang with Metal Maker = `limits: [{name: 'metal-maker', max: 3}]`, and a `change_limit` action (`{do: 'change_limit', name: 'metal-maker', by: 1}`, negative to take uses away) in the event that puts one more copy into play or takes one away). SEARCH (Ultra Ball, Cyrano, Talon Hunt, Last-Ditch Catch, Adventure Lantern, Crispin): `move` the card from `stack` to `hand`, then {do:'shuffle_stack'}; the card played is {do:'move', card:'Ultra Ball', from:'hand', to:'discard'} (first, so it is not in the hand any more), Ultra Ball also {do:'remove_any', pile:'hand', count:2}; Adventure Lantern = [move Adventure Lantern hand\u2192discard, move Basic Fire Energy stack\u2192hand, move Basic Lightning Energy stack\u2192hand, shuffle_stack]. ATTACH FROM HAND (the manual attachment, Golden Flame, Teal Dance): move the card hand\u2192board, `limits: [{name: 'attach', max: 1}]` on the manual one (one per turn); Golden Flame and Teal Dance are Abilities, not the manual attachment. CRISPIN takes TWO Basic Energy of different types out of the deck: one to hand and one attached, so write two moves from `stack` (one to 'hand', one to 'board') and then {do:'shuffle_stack'}; a single move leaves one Energy too many in the deck and understates how much Crispin thins it. ATTACH FROM DECK / TOP (Ruler's Roar): move \u2026 from `stack` or `revealed` to 'board'. LOOK AT THE TOP N (Roar, Fezandipiti-style looks): {do:'reveal',count:N}, then moves from `revealed`, then {do:'put',to:'stack_bottom'|'stack_top'|'stack'} as the text says. DISCARD COST (Blowtorch's Energy, Ultra Ball's 2 cards): move the named card hand\u2192discard, or remove_any for unnamed ones. PLAY A POK\u00c9MON (bench Rayquaza to enable Roar): move the card hand\u2192board, and gate Roar on {card, zone:'board'}. ENERGY SWITCH / MOVING ENERGY BETWEEN POK\u00c9MON: `board` is one pile, so a move changes nothing in the count; if the question is how many Energy sit on ONE Pok\u00e9mon, declare a pile for it (e.g. `attacker`) and move the Energy between piles. HAND RESETS (Judge, Lillie's Determination, Unfair Stamp: shuffle the hand into the deck): {do:'shuffle_into_stack', pile:'hand'} puts the whole hand back into the stack at random places and shuffles it (known top/bottom blocks dissolve too), then draw with {do:'reveal',count:N},{do:'put',to:'hand'}; move the card played to the discard first (it is not shuffled in). Cards held before the reset are drawn again only by chance, so use it as a real choice: do everything that needs the hand first, or play it when the hand is worthless. OPPONENT-ONLY EFFECTS (Special Red Card, the opponent's draw): a marker move if the goal needs \"was played\", nothing otherwise. COIN FLIPS and damage: outside the chain; compute separately and multiply. Fixed limits to remember: at most 8 names and 6 actions; a card that is certain and not tested later does not need to be in the chain at all. " +
"KEEP A CHAIN SMALL: its cost grows multiplicatively with every action, choice and tracked name (5 actions: seconds; 6 actions with two choices: 20 s; one more: out of memory), and past the budget (see BUDGET) the answer is bounded or estimated instead of exact. So do not model the whole turn in one call. (1) Split by question: one call for the order (plain `events` or `alternatives`), one for the playbook of the part that depends on what was revealed, one `cases` call for the unknowns (Prize configurations, deck size): each stays small and answers one thing. (2) Fold in what is certain: an attachment that always happens goes into in_play / hand, an Ultra Ball already played goes into the starting facts, a Roar already seen becomes `not_in_bottom` / `in_top` facts instead of events. (3) Keep only choices that can matter: where two options are equal for the goal use one fixed `move` with `A|B` (first present is taken) instead of `choose`; a `choose` with two real options is worth it, a third is rarely. (4) Merge actions that are always used together (two draw Abilities: one reveal of the summed count, unless something must happen between them), and drop an action whose card cannot change the goal. (5) Compare variants coarsely first (4 actions, `detail` off), read in the playbook which actions are never played, remove those, and only then add the detail you still need. (6) Read `method` and `size`: exact with a few hundred thousand states is fine; if the answer is `bounded` with `lostMass` above about 5%, `refined` or `simulated`, the chain was too big: report the bounds or the estimate with its error as such, and split the question if you need an exact figure; do not retry the same request. (7) Supporters share ONE slot per turn (Crispin, Judge, Lillie's Determination, Cyrano, Boss's Orders...): they are alternatives, so run one call per Supporter on the shared core of the turn (the draws, the attachments, the Items), keep one hand reset per `choose_order` chain: giving them the same `limits` name keeps the rules right, but each reset adds its own states (a shuffled-back deck and a draw of 4 to 6). Several resets in fixed `events` / `alternatives` (Judge, Lillie's, a Stamp dig as optional events) are fine and are how you compare when to play which. (8) The tool optimises the FIRST goal only and reports the other goals under that same policy: to weigh two aims (the Energy for an attack against a disruption card), run it once with each as the first goal and compare what each costs the other. (9) Weights for `cases` over Prize configurations: odds_state with the decklist gives them in its `prizeReading` (every unseen card with its chance of having at least one copy, or all copies, Prized, and `atLeastInDeck`); without a link, draw_odds gives them in its `prizes` field. Do not build chains for this, and say that is where the weights came from. " +
      "MODELLING TRICKS. (1) A goal is ONE condition and goals are not combined: for \"X AND Y\" make an event, gated by `when` on what must already hold, that moves a marker card (the Item you play, say) to the board, and make the goal that marker (or a sum over A|B|C markers with atLeast 2, if the gates keep each part at most 1). (2) \"None of this card\" is {card, zone, atMost: 0} (atLeast then defaults to 0). (3) At most 6 actions and 8 distinct card names in all, counting names in facts and `when`: put what is certain into in_play (an Energy you will surely attach), merge names that only matter as a count (cards that are always written together as `A|B` in every condition, goal and move are merged into one name automatically, so write Special Red Card|Unfair Stamp, or two Energy types that only count, that way everywhere), or run one question per call. (4) One Supporter per turn: give every Supporter event `limits: [{name: 'supporter', max: 1}]` (Crispin, Judge, Lillie's, Cyrano, Boss's Orders...) and the tool lets only one of them happen; likewise `limits: [{name: 'attach', max: 1}]` on the manual Energy attachment from the hand (Golden Flame, Teal Dance and card effects are NOT the manual attachment). The name is yours: the tool only counts the events that share it, so any once-per-turn or at-most-N rule is written the same way (an Ability that may be used twice: max 2; uses can be added or taken away later with a `change_limit` action, and the uses left read with a condition of zone `limit_left` and the limit's name as `card`). No `when` gates, no extra names. (5) Whatever the chain cannot do (coin flips, damage, per-Pokémon Energy) is computed outside or tracked with a marker, and the answer says so. (6) `alternatives` compares FIXED orders: a line cannot react to what an earlier event revealed. When the right play depends on what a Roar or look showed (Crispin before or after the draws, depending on whether a disruption card went under the bottom), put the reveal first and mark the later action `optional` (or use `choose_order`) and read `decisions`: a rule found that way can beat both fixed orders. (7) Prize cards: run `cases` with `prized` / `prizes` per configuration (a card the log shows was shuffled back into the deck goes in `in_deck`) and report which configurations change the play, not only the chances. " +
      "CHECK THE WARNINGS: when a link is given, start from odds_state WITH the player's decklist: it reads the board, the Stadium, the discard and the hand from the replay, and its `facts` already carry what the log proves (the Prize count, `in_deck` for copies seen earlier in the game that are now back in the deck, so not Prized): pass them on, and add only what the log cannot know (known top/bottom cards, what card effects did). Its `prizeReading` lists which cards can be Prized and with what chance: use it, do not work it out. Retyping the position is fine if it is complete: every card in play with its attached Energy and Tools, the Stadium, the whole discard pile, the hand. If the answer carries the warning \"The decklist minus the cards seen leaves N cards, but the game says ...\", something is missing or counted twice: fix the input and rerun, and do not report numbers from a run that carries it. " +
      "Examples. Draw 2: {actions:[{do:'reveal',count:2},{do:'put',to:'hand'}]}. Ultra Ball (play it, discard 2 other cards, search the deck for a Pokémon): {actions:[{do:'move',card:'Ultra Ball',from:'hand',to:'discard'},{do:'remove_any',pile:'hand',count:2},{do:'move',card:'Mega Rayquaza ex',from:'stack',to:'hand'},{do:'shuffle_stack'}]} (a move out of a pile and a remove_any also need the cards to be there). "+
      "'Look at the top 4, put 1 Energy into play, put the other 3 on the bottom': actions [{do:'reveal',count:4},{do:'move',card:'Basic Fire Energy|Basic Lightning Energy',from:'revealed',to:'board'},{do:'put',to:'stack_bottom'}]. " +
      "`goals` say what you want at the end (card, atLeast, zone; default total = hand + moved). A goal can also ask where a card is in the deck: {card:'Mega Rayquaza ex', zone:'top', depth:5} is the chance it is among the top 5 cards, zone 'bottom' the bottom ones. " +
      "Hidden part (Prize cards): `to: 'hidden'` (put / move) puts cards into it and {do:'reveal', from:'hidden', count:N} turns N of them over, random among the hidden cards (known ones included, uniformly), then put / move places them: \"take 1 Prize card\" = [{do:'reveal',from:'hidden',count:1},{do:'put',to:'hand'}], and Redeemable Ticket (put your Prize cards on the bottom, then the top of the deck as new Prize cards) is [{do:'reveal',from:'hidden',count:6},{do:'put',to:'stack_bottom'},{do:'reveal',count:6},{do:'put',to:'hidden'}]. Only the stack keeps an order; piles and the hidden part do not. KNOWN FACTS: build the state from the log and the card effects, do not let the tool guess, and say every fact you know (none is derived from another): `prized`, `in_deck`, `not_in_deck`, `not_prized`, `known_top` / `known_bottom` (exact cards, in order), `in_top` / `in_bottom` / `not_in_top` / `not_in_bottom` (X among the first / last N cards, any number with any depths: X in the top 3, Y in the top 5, Z in the bottom 6), `copies` (how many copies are unseen), `prizes` (how many Prize cards are still unknown). Known prized cards stay in the hidden part, so a Redeemable Ticket moves them. The decklist is optional: without it the copies the facts mention are all that are assumed to exist. For GENERAL SEQUENCING RULES (\"is it ever better to X before Y?\") judge by the cases, not by their probability: a rare situation (the reveal that shows 4 Energy) is as important as a common one, so include and check every case, extremes included, and report each rule with its condition, the gap in percentage points and what ignoring it costs; use `cases` to vary the unknowns (deck size, type split) in one call. CHOOSING THE ORDER: when the question is in what order to play several actions and what to do next depending on what was revealed, do NOT compare fixed orders by hand: give the actions as `choose_order` (each with a unique label, `once` is implied, conditions in `when`) and read the `playbook`: per situation, the action the best policy plays next, how likely the situation is and the chance after it. Read each card's text for where unplaced revealed cards go (Ruler's Roar puts them on the BOTTOM of the deck, not back in a shuffled deck: that is what makes the reveal informative; a shuffle later in the line dissolves it). SHUFFLES ARE NEVER IMPLIED: when a card's text says to shuffle the deck (Ultra Ball, Crispin and every other search), add `{do:'shuffle_stack'}` as the last action of that event, in that order; without it cards the chain put on the top or bottom stay there and later draws and Roars see the wrong deck. Read each card's text for this. PICKING AFTER A REVEAL: when the text lets the player choose among the cards looked at (Ruler's Roar, Crispin: which Energy to take or attach), make `choose` the last action of the event with `options` [{label, actions}], e.g. [{label:'take Fire', actions:[move Fire revealed→board, put→stack_bottom]}, {label:'take Lightning', ...}]: the best pick is solved for every reveal and reported per situation. Do NOT give a fixed preference (`move card:'A|B'` takes the first one present) when the player really chooses. ADAPTIVE CHOICES: mark an event `optional: true` when the player may choose to play it depending on what has been seen (e.g. 3 cards put on the bottom: shuffle with Buddy-Buddy Poffin or not). The tool then solves the best policy (backward induction on the first goal) and reports `decisions`. Example, 10 cards in deck, 2 Energy, need 2 Ruler's Roar hits: events [roar, {label:'Poffin', optional:true, actions:[{do:'shuffle_stack'}]}, roar] with roar = reveal 4, move Energy revealed→board, put→stack_bottom; the answer shows shuffle is right only when the other Energy was among the 3 buried cards. To compare orders (`roar first` vs `poffin first`) pass `alternatives`. " +
      "WHICH POKÉMON HOLDS AN ENERGY is not tracked (the board is one pile of cards): do that bookkeeping yourself, as extra conditions the goal reads: count the Energy that must be on one Pokémon as separate `board` cards or marker cards moved by `when`-gated events, and say what you assumed. That is not a reason to leave this tool. If it errors or returns 0, read `warnings` and the error text (it lists the counted names), shrink the question (fewer names, `known_top` for what an earlier step revealed, `remove_any` for fodder, `cases` for sweeps) and run it again; never switch to a script of your own. A playbook row with `hopeless: true` is a branch where the goal cannot be reached, not an error. A long calculation returns {job, status:'running'} after about 45 seconds: call chain_job with the job id until it is done (never start the same question again; chain_job cancel:true stops one you no longer need). A choose_order answer shows the 20 most likely playbook rows and a `playbookSummary` per action; `max_rows` / `detail: true` give more (large). " +
      "The answer gives each event's probability of happening, each goal's probability and expected copies, and the same warnings as draw_odds. For '7 Energy in play' use zone board (it already counts what is attached). Card names must be in the decklist; the known hand counts by default.",
    inputSchema: {
      link: z.string().optional().describe(linkOrSituation),
      ...situationFields,
      decklist: z.string().optional().describe("The 60-card decklist, one `count name [set number]` per line. Optional: with only facts (below) the copies they mention are all that are assumed to exist"),
      events: z.array(eventSchema).min(1).max(20).optional().describe("The line to evaluate (give this OR alternatives, or only choose_order)"),
      choose_order: chooseOrder,
      cases: z
        .array(z.object({ label: z.string(), weight: z.number().min(0).optional().describe("How likely this situation is (any scale): the answer then also gives the weighted chance over all cases"), deck_size: z.number().int().min(0).max(60).optional(), hand: z.array(fetch).optional(), in_play: z.array(fetch).optional(), discard: z.array(fetch).optional(), ...factShape }))
        .min(1)
        .max(24)
        .optional()
        .describe("SWEEP: run the same question for one or several situations in one call (a single case is fine: it is the plain question with that situation applied, to compare with the call without cases), each case overriding the situation (deck_size, hand, in_play, discard, prizes) and ADDING to the facts (copies, prized, in_deck, in_top ... are merged with the call's own: a case that says Red Card is in the deck keeps the Stamp fact; a case entry for the same card replaces the call's). Give each case a `weight` to get the weighted chance over all of them; the answer's `summary` lists, for every case, whether the opening and the rules of play differ from the first case (`openingChanged`, `newRules`, `droppedRules`): that is how to say whether a situation (Prizes, deck size) changes the play, not only the chance. Use it for GENERAL SEQUENCING RULES (\"when is it better to Crispin before the second Roar, depending on deck size and the Energy split?\"): with `choose_order`, each case returns its success chance, the opening action and the `choicePoints` where the best next action beats the runner-up (gapPp, how likely the situation is). Read them to state a rule with its conditions, and run the default order as `events` in a case-free call to say what ignoring the rule costs"),
      alternatives: z
        .array(z.object({ label: z.string(), events: z.array(eventSchema).min(1).max(20) }))
        .min(2)
        .max(6)
        .optional()
        .describe("Several lines to compare (e.g. roar first vs poffin first). Each is evaluated like a single `events` line (exactly when it fits, see `simulate`; optional events inside each are decided optimally); the answer lists each and `best`"),
      simulate: z
        .enum(["auto", "never", "always", "bounds"])
        .optional()
        .describe("LEAVE THIS OUT. The default `auto` is the right choice almost always. When the chain is too big to follow every state it follows the most likely states exactly within a budget (about 30 to 80 s; chains that fit are exact and fast) and leaves the least likely ones out: if few are left out the answer is `bounded` (`probability` is a floor, `atMost` the ceiling, `lostMass` the probability left out; best play is chosen over the followed states); if the bounds are further apart than 0.1 it REFINES them (the left-out states are sampled: `probability` is the best estimate, `floor` and `atMost` still hold as hard bounds, `standardError` is small); if more than half the probability had to be left out it samples the whole chain (`simulated: true`, no `decisions`). Measured on real Judge / Lillie's / Stamp chains: `auto` gave answers exact to 4 digits in 45 s where whole-chain sampling for 3 to 6 minutes was 1 to 4 points too low. Do NOT pass `never` to try for an exact figure first: a chain that does not fit is then refused after 40 to 80 s and you have lost the time (`bounded` with a small `lostMass` is as good as exact). Do NOT pass `always` to tighten an estimate: it is slower and its choices are made by noisy playouts, so its chance can sit several points BELOW the best play although its `standardError` is small (more `samples` do not fix that); it exists for diagnosis. `bounds`: like auto but never samples, however far apart the bounds are. A `choose_order` is always exact unless you pass `always`."),
      limits: z
        .array(z.object({ name: z.string(), max: z.number().int().min(0).max(50).describe("Uses available at the start") }))
        .optional()
        .describe("Named limits with their uses at the start, when no event carries the limit's name (an event's own `limits` entry also starts it, at the first `max` given). Change it later with a `change_limit` action; read it with a condition of zone `limit_left` and the limit's name as `card`"),
      piles: pilesSchema,
      exact_transitions: z.number().int().min(1).max(3000000).optional().describe("With simulate `auto` or `bounds`: how many transitions the run may build before it leaves the least likely states out (default 3,000,000, about 30 s; 300,000 is about 5 s and gives wide bounds on a chain that does not fit)"),
      max_bounds_width: z.number().min(0).max(1).optional().describe("With simulate `auto`: how far apart the lower and upper chance of the first goal may be before the tool samples instead of giving bounds (default 0.1; 0 always samples when anything was left out, 1 never does)"),
      samples: z.number().int().min(200).max(5000).optional().describe("Paths to sample when estimating (default 1500, at most 5000: each path costs milliseconds, so 20000 would take minutes; more paths shrink the standard error but not the shortfall of a `simulated` answer)"),
      extends: z.string().optional().describe("Name of a verified example (see get_patterns). Its whole input is the starting point and every field you give here REPLACES the same field of the example (hand, deck_size, copies, goals, alternatives, ...). Use it instead of pasting a big chain: send only what differs. The answer's `modelled.closestExample` then lists the differences"),
      check_only: z.boolean().optional().describe("DRY RUN: run the request with a small budget (a second or two) and return only whether it is valid, its size class (small / medium / large, with what to expect from the real run) and the warnings. Use it before a big chain: mistakes in the goal, the facts or the names show up in seconds instead of after a minute. Not for `cases` or `choose_order`"),
      detail: z.boolean().optional().describe("choose_order: return every playbook row and choice point (can be hundreds of thousands of characters). Default: the most likely rows plus a summary per action"),
      max_rows: z.number().int().min(1).max(500).optional().describe("choose_order: how many playbook rows and choice points to show (default 20)"),
      goals: z.array(goalCondition).min(1).max(10).optional().describe("What you want in the end; probability that the condition holds. Each says its `zone` (hand, or [hand, moved:board] for \"in hand or newly attached\", ...)"),
      include_hand: z.boolean().optional().describe("Count the known cards in hand (default true)"),
      ...factFields,
      player: z.string().optional().describe("`red` (default, the recorder), `blue`, or a player name"),
      section: z.number().int().min(0).optional(),
      group: z.number().int().min(0).optional(),
    },
  },
  async ({ cases, check_only, extends: from, ...given_ }) => {
    try {
      let base = given_;
      if (from) {
        const ex = exampleIndex().find((e) => e.name === from);
        if (!ex) throw new Error(`No example "${from}". Examples: ${exampleIndex().map((e) => e.name).join(", ")}`);
        base = { ...JSON.parse(fs.readFileSync(path.join(examplesDir, ex.file), "utf8")), ...given_ };
        if (given_.events && !given_.alternatives) delete base.alternatives;
        if (given_.alternatives && !given_.events) delete base.events;
      }
      if (!base.goals) throw new Error("Give `goals` (or `extends` an example that has them).");
      if (check_only && (cases || base.choose_order)) throw new Error("`check_only` works on `events` or `alternatives`, not on `cases` or `choose_order` (a choose_order is always exact and cannot be previewed cheaply).");
      const job = jobs.start("draw_chain", async (job) => {
        const ask = (kind, request) => job.ask(pool, kind, request);
        if (check_only) return { ...dryRunSummary(await chainOnce({ ...base, simulate: "bounds", exact_transitions: DRY_RUN_TRANSITIONS, detail: false }, ask), DRY_RUN_TRANSITIONS), ...(modelChecks(base).length ? { modelChecks: modelChecks(base) } : {}) };
        if (!cases) return chainOnce(base, ask);
        // Several situations at once: the same question with some inputs changed, condensed to what decides the order.
        const rows = await Promise.all(
          cases.map(async (c) => {
            const { label, weight, ...override } = c;
            const r = await chainOnce(applyCase(base, override), ask);
            const first = r.playbook?.[0];
            return {
              label,
              ...(weight !== undefined ? { weight } : {}),
              probability: r.goals?.[0]?.probability,
              opening: first ? first.action : undefined,
              choicePatterns: r.choicePatterns || [],
              ...(r.warnings ? { warnings: r.warnings } : {}),
            };
          })
        );
        return { cases: rows, summary: casesSummary(rows), note: "Per case: the chance of the first goal under the best policy, the opening action, and choicePatterns: every kind of choice the policy makes (which action beats which), with how many situations, their total probability, the gap in percentage points (min to max) and examples. Rare situations are included on purpose: judge a rule by its cases, not by how likely they are." };
      });
      usage.annotate({ job: job.id });
      await jobs.wait(job, CHAIN_WAIT_MS);
      return jobAnswer(job);
    } catch (e) {
      return failed(e);
    }
  }
);

// check_only: the same request run with a small budget (a second or two), to find mistakes and the size before the real run.
const DRY_RUN_TRANSITIONS = 30000;
function dryRunSummary(r, budget) {
  const nodes = Array.isArray(r.alternatives) && r.alternatives.length ? r.alternatives : [r];
  const lost = Math.max(...nodes.map((n) => n.lostMass || 0));
  const exact = nodes.every((n) => !n.bounded && !n.refined && n.simulated !== true);
  const states = Math.max(...nodes.map((n) => n.size?.states || 0));
  const transitions = Math.max(...nodes.map((n) => n.size?.transitions || 0));
  const warnings = [...new Set([r, ...nodes].flatMap((n) => (Array.isArray(n.warnings) ? n.warnings : [])))];
  const size = exact
    ? { class: "small", expect: "The real run is exact and takes about a second or a few seconds." }
    : lost < 0.3
      ? { class: "medium", expect: "The real run will probably take 10 to 60 seconds and is likely exact, or bounded with a small loss." }
      : { class: "large", expect: "The real run will probably take 1 to 2 minutes and come back bounded (some probability left out); consider fewer names, fewer optional events or splitting the question." };
  return {
    checkOnly: true,
    ok: true,
    size: { ...size, previewBudgetTransitions: budget, previewStates: states, previewTransitions: transitions, probabilityLeftOutAtPreview: Math.round(lost * 10000) / 10000 },
    warnings,
    ...(exact ? { previewGoals: nodes.map((n) => ({ label: n.label, probability: n.goals?.[0]?.probability })), previewNote: "These are exact (the chain fit the small budget): the real run would give the same figures." } : {}),
    note: "No errors: the request is valid. Warnings above come from a run with a small budget; an 'event with probability 0' warning is reliable only when the preview was exact. Fix what they say before the real run. Run the same request without check_only for the answer.",
  };
}

// The answer of a finished job, or what to do while it runs.
function jobAnswer(job) {
  if (job.status === "done") return text(job.result);
  if (job.status === "running") {
    return text({
      ...jobs.summary(job),
      message: "Still calculating (long chains take a while). Call chain_job with this job id to wait for the answer (wait_seconds, up to 55) and poll until its status is done; the answer is also written to a file when ready. Do not start the same question again.",
    });
  }
  return failed(new Error(job.status === "cancelled" ? "The calculation was cancelled." : job.error));
}

server.registerTool(
  "chain_job",
  {
    description:
      "The answer of a draw_chain that was still calculating (draw_chain returned `job` and status `running`). Waits up to `wait_seconds` (default 45, at most 55) and returns the finished answer, or the status again if it is still running: call it again. " +
      "Use `cancel: true` to stop a calculation that is no longer needed (or that was started with too many actions: shrink the question and run draw_chain again). Jobs are kept while the server runs.",
    inputSchema: {
      job: z.string().describe("The job id draw_chain returned"),
      wait_seconds: z.number().min(0).max(55).optional().describe("How long to wait for it to finish (default 45)"),
      cancel: z.boolean().optional().describe("Stop the calculation"),
    },
  },
  async ({ job: id, wait_seconds, cancel }) => {
    try {
      const job = jobs.get(id);
      if (!job) {
        const saved = jobs.finished(id);
        if (saved) return text(saved);
        throw new Error(`No job ${id}: the server was restarted (or the job is one of more than the last 50) while it was running, and its answer was not saved. Run draw_chain again.`);
      }
      if (cancel) {
        jobs.cancel(job);
        await jobs.wait(job, 2000);
        return text(jobs.summary(job));
      }
      await jobs.wait(job, (wait_seconds ?? 45) * 1000);
      return jobAnswer(job);
    } catch (e) {
      return failed(e);
    }
  }
);

async function chainOnce({ link, decklist = "", events, alternatives, goals, include_hand, player, section, group, deck_size, hand, in_play, discard, choose_order: args_choose, detail, max_rows, ...facts }, ask = (kind, request) => bridge.ask(kind, request)) {
  {
    {
      if (!events && !alternatives && !args_choose) throw new Error("Give `events`, `alternatives` or `choose_order`.");
      if (!link) {
        if (deck_size === undefined) throw new Error("Without a link, give deck_size (and hand, in_play, discard, facts) to describe the situation.");
        const result = await ask("chainFree", { ...chainRequest({ decklist, events, alternatives, choose_order: args_choose, goals, include_hand, player, ...facts }), ...situationRequest({ deck_size, hand, in_play, discard }) });
        const done = finishChain(result, { events, alternatives, choose_order: args_choose }, { detail, maxRows: max_rows });
        return finalise(done, { events, alternatives, choose_order: args_choose, goals, deck_size, hand, in_play, discard, facts, request: { ...facts, events, alternatives, goals, deck_size, hand, in_play, discard } });
      }
      const { linker, at, request } = await replayRequest(link, section, group);
      const asked = { ...request, ...at, ...chainRequest({ decklist, events, alternatives, choose_order: args_choose, goals, include_hand, player, ...facts }) };
      const result = await ask("chain", asked);
      if (linker) result.position.viewerLink = linker.to(result.position.section, result.position.group);
      const done = finishChain(result, { events, alternatives, choose_order: args_choose }, { detail, maxRows: max_rows });
      return finalise(done, { events, alternatives, choose_order: args_choose, goals, facts, request: { ...facts, events, alternatives, goals } });
    }
  }
}

// The whole game, for timeline, search_log, get_log and review_range: ask Elm for the view, with the log and the saved choices.
async function viewOfGame(link, kind, params) {
  const { source, linker } = await replayRequest(link);
  return { result: await bridge.ask(kind, { log: source.log, choices: source.choices, ...params }), linker };
}

// Only the parameters that were given: Elm has the defaults.
function given(params) {
  return Object.fromEntries(Object.entries(params).filter(([, value]) => value !== undefined));
}

server.registerTool(
  "timeline",
  {
    description:
      "The whole game as one line per step, grouped by section (Setup, each Turn, Result). Each line starts with its position `section.group`, " +
      "usable as `section` and `group` in describe_position, and ends with tags for moves used (`used X`, with damage when the log gives it; attacks and Abilities both read \"used\"), KOs, prizes, Stadiums, evolutions, retreats and `problem`. " +
      "Use it to summarise a game or find where something happened; `highlights_only` keeps only tagged steps (a short game summary). " +
      "Card ids are removed; use describe_position for card text.",
    inputSchema: {
      link: linkSchema,
      highlights_only: z.boolean().optional().describe("Only steps with a move used, KO, prize, Stadium, evolution, retreat or problem"),
      from_section: z.number().int().min(0).optional(),
      to_section: z.number().int().min(0).optional(),
    },
  },
  async ({ link, highlights_only, from_section, to_section }) => {
    try {
      const { result, linker } = await viewOfGame(link, "timeline", given({ highlightsOnly: highlights_only, fromSection: from_section, toSection: to_section }));
      const header = `Players: ${result.players.red} (red, the recorder) vs ${result.players.blue} (blue)\n` + linkHeader(linker) + "\n";
      return { content: [{ type: "text", text: header + result.text }] };
    } catch (e) {
      return failed(e);
    }
  }
);

server.registerTool(
  "search_log",
  {
    description:
      "Find the steps of a game whose log text contains a phrase (case-insensitive), e.g. a card name, a Pokémon, an attack, a player. " +
      "Returns each step's position `section.group`, its title, its first line and the matching lines.",
    inputSchema: {
      link: linkSchema,
      query: z.string().min(1).describe("Text to look for, e.g. `Iono` or `Knocked Out`"),
      max_results: z.number().int().min(1).max(200).optional().describe("Default 40"),
    },
  },
  async ({ link, query, max_results }) => {
    try {
      const { result, linker } = await viewOfGame(link, "search", given({ query, maxResults: max_results }));
      return text(linker ? { viewerLinkTemplate: linker.template, howToLink: HOW_TO_LINK, ...result } : result);
    } catch (e) {
      return failed(e);
    }
  }
);

server.registerTool(
  "get_log",
  {
    description:
      "The full log text of one or more whole sections (a turn is one section), with every step's detail lines (discards, damage, knockouts). " +
      "Positions are `section.group`. Output is capped at max_lines; ask for the next section to continue. Use timeline first to find the section numbers.",
    inputSchema: {
      link: linkSchema,
      from_section: z.number().int().min(0),
      to_section: z.number().int().min(0).optional().describe("Defaults to from_section"),
      max_lines: z.number().int().min(10).max(2000).optional().describe("Default 300"),
      card_ids: z.boolean().optional().describe("Keep card ids in the lines (default: names only)"),
    },
  },
  async ({ link, from_section, to_section, max_lines, card_ids }) => {
    try {
      const { result, linker } = await viewOfGame(link, "getLog", given({ fromSection: from_section, toSection: to_section, maxLines: max_lines, ids: card_ids }));
      return { content: [{ type: "text", text: linkHeader(linker) + "\n" + result.text }] };
    } catch (e) {
      return failed(e);
    }
  }
);

server.registerTool(
  "review_range",
  {
    description:
      "Walk through a stretch of the game step by step, with what each step CHANGED: the log lines, where cards moved (zone to zone; `(inferred)` marks the viewer's guesses), " +
      "the damage each Pokémon gained or lost, how hand, deck, discard and Prize counts moved, and problems. " +
      "Use it to review a turn (`from` \"7\", or \"7\" to \"9\") or a few steps (\"7.2\" to \"7.6\"): positions are as timeline shows them. " +
      "Output is capped at max_lines and says where it stopped. For the full board at one step use describe_position; to SHOW an alternative play, use render_position with `changes`.",
    inputSchema: {
      link: linkSchema,
      from: z.string().describe('Start: a section like "7" (that whole turn) or a step like "7.4"'),
      to: z.string().optional().describe('End, inclusive: "9" (to the end of section 9) or "7.6". Defaults to the end of the same section as from when from is a section, else to from'),
      max_lines: z.number().int().min(20).max(2000).optional().describe("Default 400"),
      with_options: z
        .boolean()
        .optional()
        .describe("Also list, for each move of the player in the range, what the rules allowed right before it (tier 1; `?` = depends on card text) and whether the move played was among them. Capped at 40 moves; narrow the range for more."),
      lang: langSchema,
    },
  },
  async ({ link, from, to, max_lines, with_options, lang }) => {
    try {
      // Elm notes the steps that took cards by choice (search effects); it needs those cards' text first. Never fatal.
      let searchCards;
      try {
        const { source } = await replayRequest(link);
        const { needCards } = await bridge.ask("reviewNeeds", { log: source.log, choices: source.choices, ...given({ from, to }) });
        if (needCards.length) searchCards = (await cards.lookup(needCards, lang)).cards;
      } catch {
        // the review stands without the notes
      }
      const { result, linker } = await viewOfGame(link, "review", given({ from, to, maxLines: max_lines, cards: searchCards }));
      let extra = "";
      const body = result.text;
      if (with_options) {
        const { source } = await replayRequest(link);
        const asked = { log: source.log, choices: source.choices, ...given({ from, to }) };
        const { needCards } = await bridge.ask("reviewOptions", asked);
        const found = await cards.lookup(needCards, lang);
        const options = await bridge.ask("reviewOptions", { ...asked, cards: found.cards });
        extra = "\n\n" + options.text;
        if (found.missing.length) extra += `\n(card data missing for: ${found.missing.join(", ")})`;
        if (found.error) extra += `\n(card data could not be fully loaded: ${found.error})`;
      }
      return { content: [{ type: "text", text: linkHeader(linker) + "\n" + body + extra }] };
    } catch (e) {
      return failed(e);
    }
  }
);

// A turn described in words (no replay): the board, hand and what this turn already used.
const pokemonShape = z.object({
  card: z.string().describe("The Pokémon's card name"),
  attached: z.array(fetch).optional().describe("Energy and Tools attached, `{card, count}`"),
  damage: z.number().int().min(0).optional(),
  evolved_from: z.array(z.string()).optional().describe("Names of the Pokémon underneath, if it is an evolution"),
  conditions: z.array(z.string()).optional().describe("Special Conditions: asleep, paralyzed, confused, burned, poisoned"),
  came_this_turn: z.boolean().optional().describe("Put into play or evolved THIS turn (cannot evolve again or, if it came this turn, evolve at all)"),
});
const turnFields = {
  active: pokemonShape.optional().describe("WITHOUT a link: your Active Pokémon"),
  bench: z.array(pokemonShape).max(8).optional().describe("WITHOUT a link: your Benched Pokémon"),
  hand: z.array(fetch).optional().describe("WITHOUT a link: the cards in your hand"),
  hand_unknown: z.number().int().min(0).optional().describe("Hand cards not listed in `hand`"),
  deck_size: z.number().int().min(0).max(60).optional(),
  discard: z.array(fetch).optional().describe("WITHOUT a link: your discard pile"),
  stadium: z.string().optional().describe("WITHOUT a link: the Stadium in play, if any"),
  turn_number: z.number().int().min(1).optional().describe("WITHOUT a link: the game's turn count (1 = the first player's first turn, 2 = the other player's first turn, ...). Default 3"),
  going_first: z.boolean().optional().describe("WITHOUT a link: whether you went first (default true)"),
  energy_attached: z.boolean().optional().describe("WITHOUT a link: already attached an Energy this turn"),
  supporter_played: z.boolean().optional().describe("WITHOUT a link: already played a Supporter this turn"),
  stadium_played: z.boolean().optional().describe("WITHOUT a link: already played a Stadium this turn"),
  retreated: z.boolean().optional().describe("WITHOUT a link: already retreated this turn"),
};
const turnRequest = (a) => {
  const mon = (m) => ({ card: m.card, ...given({ attached: m.attached, damage: m.damage, evolvedFrom: m.evolved_from, conditions: m.conditions, cameThisTurn: m.came_this_turn }) });
  return given({
    active: a.active ? mon(a.active) : undefined,
    bench: a.bench ? a.bench.map(mon) : undefined,
    hand: a.hand,
    handUnknown: a.hand_unknown,
    deckSize: a.deck_size,
    discard: a.discard,
    stadium: a.stadium,
    turnNumber: a.turn_number,
    goingFirst: a.going_first,
    energyAttached: a.energy_attached,
    supporterPlayed: a.supporter_played,
    stadiumPlayed: a.stadium_played,
    retreated: a.retreated,
  });
};
const turnLinkText = "Viewer link, TrainingCourt link or fixture path. OMIT it to describe the turn in words: then give active, bench, hand, discard, stadium, turn_number, going_first and what the turn already used (energy_attached, supporter_played, ...).";
// Everything on the board (Pokémon and what is attached) as odds input.
const inPlayOf = (a) => {
  const out = [];
  for (const m of [a.active, ...(a.bench || [])].filter(Boolean)) {
    out.push({ card: m.card }, ...(m.attached || []));
  }
  return out.length ? out : undefined;
};
const noLinkNeeds = (a) => {
  if (!a.active && !(a.hand && a.hand.length)) throw new Error("Without a link, describe the turn: active (and bench), hand, and the turn's state.");
};

server.registerTool(
  "legal_actions",
  {
    description:
      "What the player whose turn it is could do right BEFORE a step, as far as the RULES decide it: attach an Energy (once per turn), put a Basic on the Bench, evolve, retreat, attack, play an Item, Supporter, Tool or Stadium, or end the turn. " +
      "Use it to check an alternative before you suggest it, and to compare the move actually played (`played`, with `listed`: whether it was among the options) with what else was possible. " +
      "Each option is `certain` (the rules allow it) or `check-card-text` (it depends on what a card's text does, e.g. a Special Energy's Energy). " +
      "NOT covered, so check card text yourself: Abilities, Rare Candy and effects that change these rules, cost changes, and what an Item's text needs. `notes` says what was left out and why. " +
      "Position is `section`/`group` of the step as the timeline shows them (the options are those before that step). For the recorder (red) the hand is known; for the opponent only options that need no hidden card are listed.",
    inputSchema: {
      link: z.string().optional().describe(turnLinkText),
      ...turnFields,
      section: z.number().int().min(0).optional(),
      group: z.number().int().min(0).optional(),
      lang: langSchema,
    },
  },
  async ({ link, section, group, lang, ...state }) => {
    try {
      if (!link) {
        noLinkNeeds(state);
        const asked = turnRequest(state);
        const { needCards } = await bridge.ask("legalFree", asked);
        const found = await cards.lookup(needCards, lang);
        const result = await bridge.ask("legalFree", { ...asked, cards: found.cards });
        if (found.missing.length) result.cardDataMissing = found.missing;
        if (found.error) result.cardDataError = `Card data could not be fully loaded: ${found.error}`;
        return text(result);
      }
      const { linker, at, request } = await replayRequest(link, section, group);
      const asked = { ...request, ...at };
      const { needCards } = await bridge.ask("legal", asked);
      const found = await cards.lookup(needCards, lang);
      const result = await bridge.ask("legal", { ...asked, cards: found.cards });
      if (linker) result.position.viewerLink = linker.to(result.position.section, result.position.group);
      if (found.missing.length) result.cardDataMissing = found.missing;
      if (found.error) result.cardDataError = `Card data could not be fully loaded: ${found.error}`;
      return text(result);
    } catch (e) {
      return failed(e);
    }
  }
);

server.registerTool(
  "check_plan",
  {
    description:
      "Check a PLAN: several moves in a row in one turn (\"attach, play Boss's Orders, retreat, attack\"). Use it for EVERY multi-move turn plan or line you propose, before you present it. " +
      "legal_actions only answers for one step; a plan needs each move checked against what the earlier moves used up: one Supporter per turn, one Energy attachment, one retreat, one Stadium, and an attack ends the turn. " +
      "Give the position BEFORE the plan starts (`section`/`group`, as for legal_actions) and the moves in order. The first move that is not allowed stops the check and says why; the later ones are not checked. " +
      "Each move is `certain` or `check-card-text`, and `stillAllowedAfter` says what the turn still allows. Card effects are not executed (an Item or Supporter only leaves the hand), so when a move's effect changes your hand (an Ultra Ball fetching a card, a Supporter drawing), say what it did with `gains` (cards that entered the hand) and `discards` (other cards that left it) on that step, read from the card text: later moves are then checked with that hand. For the ODDS of a line that depends on draws or searches, use draw_chain with the same line translated into events.",
    inputSchema: {
      link: z.string().optional().describe(turnLinkText),
      ...turnFields,
      section: z.number().int().min(0).optional(),
      group: z.number().int().min(0).optional(),
      steps: z
        .array(
          z.object({
            kind: z.enum(["attach", "bench", "evolve", "retreat", "attack", "item", "supporter", "tool", "stadium", "ability", "pass"]),
            card: z.string().optional().describe("The card played (Energy, Basic, evolution, Trainer) or the attack's or Ability's name"),
            target: z.string().optional().describe("The Pokémon it goes onto (attach, tool, evolve) or becomes Active (retreat), by name"),
            gains: z.array(z.string()).optional().describe("Cards that enter the hand because of this move's effect (a search, a draw), by name, from the card text and the situation; later moves may use them"),
            discards: z.array(z.string()).optional().describe("Other cards that leave the hand because of the effect (a cost such as Ultra Ball's 2 cards), by name"),
          })
        )
        .min(1)
        .describe("The moves in the order they would be played"),
      odds: z
        .object({
          decklist: z.string().optional().describe("Optional when facts say where the cards are"),
          events: z.array(eventSchema).min(1).max(20).optional().describe("The same line, translated into events (see draw_chain)"),
          alternatives: z.array(z.object({ label: z.string(), events: z.array(eventSchema).min(1).max(20) })).min(2).max(6).optional(),
          goals: z.array(goalCondition).min(1).max(10),
          include_hand: z.boolean().optional(),
          piles: pilesSchema,
          player: z.string().optional(),
          ...factFields,
        })
        .optional()
        .describe("Also work out the odds of the line from the same position, with facts about where cards are (same as draw_chain): one call says whether the line is legal AND how likely it is to work"),
      lang: langSchema,
    },
  },
  async ({ link, section, group, steps, odds, lang, ...state }) => {
    try {
      if (!link) {
        noLinkNeeds(state);
        const asked = { ...turnRequest(state), steps };
        const { needCards } = await bridge.ask("planFree", asked);
        const found = await cards.lookup(needCards, lang);
        const result = await bridge.ask("planFree", { ...asked, cards: found.cards });
        if (found.missing.length) result.cardDataMissing = found.missing;
        if (found.error) result.cardDataError = `Card data could not be fully loaded: ${found.error}`;
        if (odds) {
          try {
            if (!odds.events && !odds.alternatives) throw new Error("odds needs `events` or `alternatives`.");
            const chain = await bridge.ask("chainFree", { ...chainRequest(odds), ...situationRequest({ deck_size: state.deck_size ?? 0, hand: state.hand, in_play: inPlayOf(state), discard: state.discard }) });
            delete chain.position;
            result.odds = chain;
          } catch (e) {
            result.oddsError = String(e.message || e);
          }
        }
        return text(result);
      }
      const { linker, at, request } = await replayRequest(link, section, group);
      const asked = { ...request, ...at, steps };
      const { needCards } = await bridge.ask("plan", asked);
      const found = await cards.lookup(needCards, lang);
      const result = await bridge.ask("plan", { ...asked, cards: found.cards });
      if (linker) result.viewerLink = linker.to(at.section, at.group);
      if (found.missing.length) result.cardDataMissing = found.missing;
      if (found.error) result.cardDataError = `Card data could not be fully loaded: ${found.error}`;
      if (odds) {
        try {
          if (!odds.events && !odds.alternatives) throw new Error("odds needs `events` or `alternatives`.");
          const chain = await bridge.ask("chain", { ...request, ...at, ...chainRequest(odds) });
          delete chain.position;
          result.odds = chain;
        } catch (e) {
          result.oddsError = String(e.message || e);
        }
      }
      return text(result);
    } catch (e) {
      return failed(e);
    }
  }
);

server.registerTool(
  "lookup_card",
  {
    description:
      "Card text from the card database: HP, type, weakness, retreat, abilities and attacks with their full text, for several cards in ONE call. " +
      "Only for cards that are not already in describe_position's `cardText` (for example a card in a decklist or one you are considering). " +
      "Each entry is a log card id (e.g. `sv1_173`) or a card name (e.g. `Energy Switch`); a name returns ONE printing, which is not necessarily the one the user means: Trainers and Energy with one text are safe, but a Pokémon can exist with different abilities and attacks in different sets (a name search for Metang gives an old one without the Ability the user talks about). Check that the text has what the user described (the Ability, the attack). If it does not, the printing is the wrong one: ask the user which one they mean (set and number) and look it up again as `Name SET number` (for example `Metang TEF 114`); never guess the printing and never invent the effect of an Ability you could not find",
    inputSchema: {
      cards: z.array(z.string()).min(1).max(60).describe("Card ids or names, all in one call"),
      lang: langSchema,
    },
  },
  async ({ cards: entries, lang }) => {
    try {
      // A log id looks like set_number (sv1_173); `Name SET number` (Metang TEF 114) is one exact printing; anything else is a name.
      const printing = (entry) => {
        const m = entry.match(/^(.+?)\s+([A-Z][A-Z0-9]{1,4})\s+(\d+[A-Za-z]?)$/);
        return m ? { id: `printing:${m[2]}|${m[3]}`, line: `1 ${m[1]} ${m[2]} ${m[3]}`, key: `${m[2].toLowerCase()}|${m[3]}` } : null;
      };
      const kinds = entries.map((entry) => {
        const exact = printing(entry);
        if (exact) return { exact };
        return { ref: /^[A-Za-z0-9-]+_\S+$/.test(entry) ? { id: entry, name: "" } : { id: `name:${entry}`, name: entry } };
      });
      const refs = kinds.filter((k) => k.ref).map((k) => k.ref);
      const found = refs.length ? await cards.lookup(refs, lang) : { cards: {} };
      const exact = kinds.filter((k) => k.exact).map((k) => k.exact);
      const foundExact = exact.length ? await cards.lookupPrintings(exact, lang) : { cards: {} };
      const result = {};
      const missing = [];
      kinds.forEach((k, i) => {
        const card = k.exact ? foundExact.cards[k.exact.id] : found.cards[k.ref.id];
        result[entries[i]] = card ? card.brief : null;
        if (!card) missing.push(entries[i]);
      });
      const error = found.error || foundExact.error;
      if (error) result._error = error;
      if (missing.length) {
        result._notFound = `Not found: ${missing.join("; ")}. Cards are found by their full official name or as \`Name SET number\`: the user may have used a short name or a misspelling (\"Petrel\" is \"Team Rocket's Petrel\", \"Scarmory\" is \"Skarmory\", an Ability name is not a card name). Retry with the official name you know before asking the user, and if you still cannot find it, ask the user for the exact name or the set and number.`;
      }
      return text(result);
    } catch (e) {
      return failed(e);
    }
  }
);

// Attack uses of the saved fixtures, for solve_choices' Energy check; built once, only when the fixtures exist.
let corpusPromise;
function fixtureCorpus(attackUsesOf, attackCorpus) {
  corpusPromise ??= (async () => {
    const { runCheck, savedChoices, fixtureFiles } = require("../scripts/fixtures-lib.js");
    const games = new Map();
    for (const f of fixtureFiles(path.join(__dirname, "..", "replay_fixtures"))) {
      const result = await runCheck({ name: path.basename(f), content: fs.readFileSync(f, "utf8"), choices: savedChoices(f) });
      games.set(path.basename(f), attackUsesOf(result));
    }
    return attackCorpus(games)("replay");
  })();
  return corpusPromise;
}

server.registerTool(
  "solve_choices",
  {
    description:
      "Works out which same-name Pokémon a log line means (the viewer asks \"Which Drakloak?\") from card-count evidence: for each open question it replays with every candidate and keeps the one that gets further with fewer warnings. " +
      "When the counts tie, a second check prefers the candidate whose attacker holds at least as many Energy as the same attack was ever used with in the saved fixtures (no card data needed). " +
      "Returns `determined` (backed by evidence), `undecided` (evidence cannot tell: counts come out the same, so the viewer's guess stands) and `choices`, a string for the viewer's `choices=` parameter. " +
      "With `save: true` and a fixture path, writes the determined choices to the fixture's .choices file. Needs the card-count worker: npm run card-count-check:build.",
    inputSchema: {
      link: linkSchema,
      save: z.boolean().optional().describe("Write determined choices to <fixture>.choices (fixture paths only)"),
    },
  },
  async ({ link, save }) => {
    try {
      const { solve, attackUsesOf, attackCorpus } = require("../scripts/solve-choices-lib.js");
      const source = await resolveLink(link);
      const result = await solve({ name: "replay", content: source.log, choices: source.choices, extra: await fixtureCorpus(attackUsesOf, attackCorpus) });
      if (save) {
        if (/^https?:\/\//.test(link.trim())) throw new Error("save needs a fixture path, not a link");
        const file = path.resolve(link.trim()).replace(/\.txt$/, ".choices");
        fs.writeFileSync(file, "choices=" + result.choices + "\n");
        result.saved = file;
      }
      return text(result);
    } catch (e) {
      return failed(e);
    }
  }
);

if (require.main === module) server.connect(new StdioServerTransport());
else module.exports = { chainRequest, bridge };
