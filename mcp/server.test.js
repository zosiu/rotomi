// The server end to end: a real MCP client talking to the real server over stdio, on the fixture replays.
// The logic itself is tested in Elm (tests/); this checks that the tools are wired to it.

const test = require("node:test");
const assert = require("node:assert");
const fs = require("fs");
const os = require("os");
const path = require("path");
const { Client } = require("@modelcontextprotocol/sdk/client/index.js");
const { StdioClientTransport } = require("@modelcontextprotocol/sdk/client/stdio.js");

const { modern } = require("./legacy-chain.js");

const MATCH = "replay_fixtures/match_875c8c29.txt";
const DUMMY = "replay_fixtures/dummy_layout.txt";

// replay_fixtures/ is git-ignored (local replays), so a fresh checkout has none: those tests are skipped, not failed.
const hasFixtures = fs.existsSync(path.join(__dirname, "..", MATCH)) && fs.existsSync(path.join(__dirname, "..", DUMMY));
function fixtureTest(name, fn) {
  return test(name, { skip: hasFixtures ? false : "replay_fixtures/ is missing (git-ignored); fetch some with npm run fetch-fixture" }, fn);
}

let client;
let outDir;

test.before(async () => {
  outDir = fs.mkdtempSync(path.join(os.tmpdir(), "rotomi-out-"));
  client = new Client({ name: "test", version: "1" });
  await client.connect(
    new StdioClientTransport({
      command: "node",
      args: [path.join(__dirname, "server.js")],
      cwd: path.join(__dirname, ".."),
      env: { ...process.env, ROTOMI_OUT_DIR: outDir },
    })
  );
});

test.after(async () => {
  await client.close();
});

async function call(name, args) {
  const result = await client.callTool({ name, arguments: name === "draw_chain" || name === "check_plan" ? modern(args) : args });
  return { error: result.isError === true, text: result.content.map((c) => c.text).join("\n") };
}

test("the tools are all there", async () => {
  const { tools } = await client.listTools();
  assert.deepStrictEqual(
    tools.map((t) => t.name).sort(),
    ["chain_job", "check_plan", "describe_position", "draw_chain", "draw_odds", "get_log", "get_patterns", "get_rules", "legal_actions", "lookup_card", "odds_state", "render_position", "review_range", "search_log", "solve_choices", "timeline"]
  );
});

test("get_rules gives a section, or says which sections there are", async () => {
  assert.match((await call("get_rules", { section: "special COND" })).text, /Poisoned/);
  const unknown = await call("get_rules", { section: "nonsense" });
  assert.ok(unknown.error);
  assert.match(unknown.text, /Sections: .*Turn structure/);
});

fixtureTest("timeline, search_log, get_log and review_range read the same game", async () => {
  const timeline = await call("timeline", { link: MATCH, highlights_only: true });
  assert.match(timeline.text, /Players: .* \(red, the recorder\) vs/);
  assert.match(timeline.text, /\{used Talon Hunt \(150 damage\)/);

  const search = JSON.parse((await call("search_log", { link: MATCH, query: "energy switch" })).text);
  assert.ok(search.steps >= 2);

  assert.match((await call("get_log", { link: MATCH, from_section: 7 })).text, /## \[7\] Turn 7/);

  const review = (await call("review_range", { link: MATCH, from: "7.4" })).text;
  assert.match(review, /7\.4 +zosiu played Energy Switch/);
  assert.match(review, /moves +zosiu: hand → discard: Energy Switch/);
  assert.ok((await call("review_range", { link: MATCH, from: "turn 7" })).error);
});

fixtureTest("draw_odds works from a decklist and the position", async () => {
  const result = await call("draw_odds", { link: MATCH, section: 7, group: 4, decklist: "4 Ultra Ball SVI 196\n56 Basic Fire Energy SVE 2", targets: ["Ultra Ball"], draws: [1] });
  const odds = JSON.parse(result.text);
  assert.ok(odds.pool.size > 0);
  assert.ok(odds.results["Ultra Ball"].byDraws[0].atLeastOne >= 0);
  assert.ok(odds.warnings.length > 0, "a made-up list does not match the game, and the answer says so");
});

fixtureTest("draw_chain follows a chain where a draw unlocks the next event", async () => {
  const result = JSON.parse(
    (
      await call("draw_chain", {
        link: MATCH,
        section: 7,
        group: 4,
        decklist: "4 Ultra Ball SVI 196\n56 Basic Fire Energy SVE 2",
        events: [{ label: "draw 2", draw: 2 }, { label: "draw 2 more if an Ultra Ball showed up", draw: 2, when: [{ card: "Ultra Ball" }] }],
        goals: [{ card: "Ultra Ball", atLeast: 1 }],
        include_hand: false,
      })
    ).text
  );
  const [first, second] = result.events;
  assert.strictEqual(first.probabilityItHappens, 1);
  assert.ok(second.probabilityItHappens > 0 && second.probabilityItHappens < 1);
  assert.ok(result.goals[0].probability >= second.probabilityItHappens, "drawing 2 more can only help");
});

fixtureTest("draw_chain models a search, a discard cost and a move out of the hand", async () => {
  const result = JSON.parse(
    (
      await call("draw_chain", {
        link: MATCH,
        section: 7,
        group: 4,
        decklist: "4 Ultra Ball SVI 196\n56 Basic Fire Energy SVE 2",
        include_hand: false,
        events: [
          { label: "search", search: [{ card: "Ultra Ball" }] },
          { label: "attach it", moves: [{ card: "Ultra Ball" }], when: [{ card: "Ultra Ball" }] },
          { label: "draw", draw: 1 },
        ],
        goals: [{ card: "Ultra Ball", atLeast: 1, zone: "moved" }],
      })
    ).text
  );
  assert.deepStrictEqual(result.events.map((e) => e.label), ["search", "attach it", "draw"]);
  const found = result.events[1].probabilityItHappens;
  assert.ok(found > 0.5 && found <= 1, "the search finds one unless every copy is a Prize card");
  assert.strictEqual(result.goals[0].probability, found);
});

fixtureTest("draw_chain: look at the top cards and take some, the rest goes back", async () => {
  const chain = async (rest) =>
    JSON.parse(
      (
        await call("draw_chain", {
          link: MATCH,
          section: 7,
          group: 4,
          decklist: "4 Ultra Ball SVI 196\n56 Basic Fire Energy SVE 2",
          include_hand: false,
          events: [{ label: "look at 4", look: { count: 4, take: [{ card: "Basic Fire Energy" }], rest } }],
          goals: [{ card: "Basic Fire Energy", atLeast: 1 }],
        })
      ).text
    );
  const shuffled = await chain(undefined);
  assert.ok(shuffled.goals[0].probability > 0.9, "4 random cards from a deck that is mostly Energy");
  assert.strictEqual((await chain("bottom")).goals[0].probability, shuffled.goals[0].probability, "where the rest goes cannot change this event's own odds");
});

fixtureTest("draw_chain from plain actions: look at 4, one Energy into play, the other 3 on the bottom; and where cards are in the deck", async () => {
  const ask = async (events) =>
    JSON.parse(
      (
        await call("draw_chain", {
          link: MATCH,
          section: 7,
          group: 4,
          decklist: "4 Ultra Ball SVI 196\n56 Basic Fire Energy SVE 2",
          include_hand: false,
          events,
          goals: [
            { card: "Basic Fire Energy", atLeast: 1, zone: "moved" },
            { card: "Ultra Ball", atLeast: 1, zone: "bottom", depth: 3 },
          ],
        })
      ).text
    );
  const none = await ask([{ label: "nothing", draw: 0 }]);
  const chain = await ask([
    {
      label: "look at 4",
      actions: [{ do: "reveal", count: 4 }, { do: "move", card: "Basic Fire Energy", from: "revealed", to: "board" }, { do: "rest", to: "bottom" }],
    },
  ]);
  assert.ok(chain.goals[0].probability > 0.99, "4 random cards from a deck that is mostly Energy");
  assert.strictEqual(none.goals[0].probability, 0);
  assert.ok(chain.goals[1].probability > none.goals[1].probability, "the 3 cards put on the bottom are the ones that were not taken, so they are likelier to be Ultra Balls than a random bottom");
});

fixtureTest("draw_chain: optional events get a policy, and alternatives are compared", async () => {
  const roar = { label: "roar", actions: [{ do: "reveal", count: 4 }, { do: "move", card: "Basic Fire Energy", from: "revealed", to: "board" }, { do: "rest", to: "bottom" }] };
  const poffin = { label: "poffin", optional: true, actions: [{ do: "shuffle" }] };
  const ask = async (extra) =>
    JSON.parse(
      (
        await call("draw_chain", {
          link: MATCH,
          section: 7,
          group: 4,
          decklist: "4 Ultra Ball SVI 196\n56 Basic Fire Energy SVE 2",
          include_hand: false,
          goals: [{ card: "Basic Fire Energy", atLeast: 2, zone: "moved" }],
          ...extra,
        })
      ).text
    );
  const policy = await ask({ events: [roar, poffin, roar] });
  assert.ok(policy.decisions.length >= 1);
  assert.ok(policy.decisions[0].situations.every((s) => "bestToPlay" in s && "chanceIfPlayed" in s && "chanceIfSkipped" in s));
  const compared = await ask({ alternatives: [{ label: "roar twice", events: [roar, roar] }, { label: "with poffin between", events: [roar, poffin, roar] }] });
  assert.strictEqual(compared.alternatives.length, 2);
  assert.ok(compared.best.label);
  assert.ok(compared.best.chanceOfFirstGoal >= policy.goals[0].probability - 1e-9);
});

fixtureTest("draw_chain: facts about the deck and Prize cards, and taking a Prize card", async () => {
  const ask = async (extra) =>
    JSON.parse(
      (
        await call("draw_chain", {
          link: MATCH,
          section: 7,
          group: 4,
          decklist: "4 Ultra Ball SVI 196\n56 Basic Fire Energy SVE 2",
          include_hand: false,
          events: [{ label: "search", search: [{ card: "Ultra Ball" }] }],
          goals: [{ card: "Ultra Ball", atLeast: 1, zone: "hand" }],
          ...extra,
        })
      ).text
    );
  const sure = await ask({ in_deck: [{ card: "Ultra Ball", count: 1 }] });
  assert.strictEqual(sure.goals[0].probability, 1);
  const prize = await ask({ events: [{ label: "take a prize", actions: [{ do: "prize", count: 1 }, { do: "rest", to: "hand" }] }], in_deck: [{ card: "Ultra Ball", count: 4 }] });
  assert.strictEqual(prize.goals[0].probability, 0);
  const known = await ask({ prized: [{ card: "Ultra Ball", count: 4 }] });
  assert.strictEqual(known.goals[0].probability, 0);
});

fixtureTest("draw_chain: facts about where a card is in the deck", async () => {
  const ask = async (extra, events) =>
    JSON.parse(
      (
        await call("draw_chain", {
          link: MATCH,
          section: 7,
          group: 4,
          decklist: "4 Ultra Ball SVI 196\n56 Basic Fire Energy SVE 2",
          include_hand: false,
          events: events || [{ label: "draw 1", draw: 1 }],
          goals: [{ card: "Ultra Ball", atLeast: 1, zone: "hand" }],
          ...extra,
        })
      ).text
    );
  const top = await ask({ in_top: [{ card: "Ultra Ball", depth: 1 }] });
  assert.strictEqual(top.goals[0].probability, 1);
  const none = await ask({ not_in_top: [{ card: "Ultra Ball", depth: 5 }] }, [{ label: "draw 5", draw: 5 }]);
  assert.strictEqual(none.goals[0].probability, 0);
  // Several stretches at once, and no decklist at all: only what the facts say exists.
  const nested = JSON.parse(
    (
      await call("draw_chain", {
        link: MATCH,
        section: 7,
        group: 4,
        include_hand: false,
        events: [{ label: "draw 3", draw: 3 }],
        goals: [{ card: "Alpha", atLeast: 1 }, { card: "Beta", atLeast: 1 }],
        in_top: [{ card: "Alpha", depth: 3 }, { card: "Beta", depth: 5 }],
        in_bottom: [{ card: "Gamma", depth: 6 }],
      })
    ).text
  );
  assert.strictEqual(nested.goals[0].probability, 1);
  assert.ok(nested.goals[1].probability > 0.3 && nested.goals[1].probability < 1);
  const impossible = await call("draw_chain", { link: MATCH, section: 7, group: 4, events: [{ draw: 1 }], goals: [{ card: "Alpha" }], in_top: [{ card: "Alpha", depth: 1 }, { card: "Beta", depth: 1 }] });
  assert.match(JSON.stringify(impossible), /cannot all hold/);
});

fixtureTest("draw_odds with facts and no decklist; check_plan carries odds", async () => {
  const odds = JSON.parse((await call("draw_odds", { link: MATCH, section: 7, group: 4, targets: ["Alpha"], draws: [1, 3], in_top: [{ card: "Alpha", depth: 3 }] })).text);
  const rows = odds.results.Alpha.byDraws;
  assert.strictEqual(rows[0].atLeastOne, 0.3333);
  assert.strictEqual(rows[1].atLeastOne, 1);
  const none = JSON.parse((await call("draw_odds", { link: MATCH, section: 7, group: 4, targets: ["Alpha"], draws: [3], in_deck: [{ card: "Alpha" }], not_in_top: [{ card: "Alpha", depth: 3 }] })).text);
  assert.strictEqual(none.results.Alpha.byDraws[0].atLeastOne, 0);
  const plan = JSON.parse(
    (
      await call("check_plan", {
        link: MATCH,
        section: 7,
        group: 4,
        steps: [{ kind: "pass" }],
        odds: { events: [{ label: "draw 3", draw: 3 }], goals: [{ card: "Alpha", atLeast: 1 }], in_top: [{ card: "Alpha", depth: 3 }], include_hand: false },
      })
    ).text
  );
  assert.strictEqual(plan.odds.goals[0].probability, 1);
});

test("a position typed in words that adds up gives no pool warning (prizes read, in-play stand-in not a card)", async () => {
  const decklist = "4 Mega Kangaskhan ex\n2 Mega Rayquaza ex\n2 Ethan's Ho-Oh ex\n2 Latias ex\n2 Talonflame ex\n1 Fezandipiti ex\n1 Meowth ex\n1 Iron Thorns ex\n4 Energy Switch\n4 Ultra Ball\n4 Cyrano\n2 Crispin\n2 Boss's Orders\n2 Judge\n2 Lillie's Determination\n2 Switch\n1 Adventure Lantern\n1 Blowtorch\n1 Special Red Card\n1 Unfair Stamp\n4 Legendary Pyroduct\n10 Basic Fire Energy\n5 Basic Lightning Energy";
  const odds = JSON.parse(
    (
      await call("draw_odds", {
        decklist,
        deck_size: 32,
        prizes: 3,
        hand: [{ card: "Crispin" }],
        in_play: [{ card: "Mega Kangaskhan ex" }, { card: "Basic Lightning Energy", count: 2 }, { card: "Ethan's Ho-Oh ex" }, { card: "Latias ex" }, { card: "Fezandipiti ex" }, { card: "Mega Rayquaza ex", count: 2 }, { card: "Legendary Pyroduct", count: 2 }],
        discard: [{ card: "Cyrano", count: 2 }, { card: "Ethan's Ho-Oh ex" }, { card: "Basic Fire Energy", count: 6 }, { card: "Energy Switch" }, { card: "Talonflame ex" }, { card: "Ultra Ball" }, { card: "Latias ex" }, { card: "Switch" }],
        targets: ["Unfair Stamp"],
        draws: [5]
      })
    ).text
  );
  assert.deepStrictEqual(odds.warnings ?? [], []);
});

test("draw_chain accepts a single case (one Prize configuration against the plain run)", async () => {
  const base = { deck_size: 21, copies: [{ card: "Metal Energy", count: 3 }], events: [{ label: "draw", draw: 4 }], goals: [{ card: "Metal Energy", atLeast: 1, zone: "hand" }] };
  const plain = JSON.parse((await call("draw_chain", base)).text);
  const swept = JSON.parse((await call("draw_chain", { ...base, cases: [{ label: "two prized", prized: [{ card: "Metal Energy", count: 2 }] }] })).text);
  assert.strictEqual(swept.cases.length, 1);
  assert.ok(swept.cases[0].probability < plain.goals[0].probability);
});

test("draw_chain cases add to the call's facts: a case's in_deck keeps the base's in_deck", async () => {
  const base = {
    deck_size: 32,
    prizes: 3,
    copies: [{ card: "Special Red Card", count: 1 }, { card: "Unfair Stamp", count: 1 }],
    in_deck: [{ card: "Unfair Stamp" }],
    events: [{ label: "draw5", draw: 5 }],
    goals: [{ card: "Special Red Card|Unfair Stamp", atLeast: 1 }]
  };
  const swept = JSON.parse((await call("draw_chain", { ...base, cases: [{ label: "Red Card in deck", in_deck: [{ card: "Special Red Card" }] }, { label: "nothing added", prizes: 3 }] })).text);
  const [both, plain] = swept.cases;
  // Both in the deck: 1 - (27/32)(26/31) = 0.2923. If the case replaced the base's in_deck it would equal the plain case (0.2803).
  assert.ok(Math.abs(both.probability - 0.2923) < 0.0005, `got ${both.probability}`);
  assert.ok(both.probability > plain.probability);
});

test("draw_chain runs several hand resets in fixed events (measured cheap) and stops cleanly at its own limit when a shape is too big", async () => {
  const reset = (label, n) => ({ label, optional: true, actions: [{ do: "shuffle_hand" }, { do: "reveal", count: n }, { do: "rest", to: "hand" }] });
  const base = { deck_size: 32, copies: [{ card: "Metal Energy", count: 3 }], goals: [{ card: "Metal Energy", atLeast: 1 }] };
  const many = JSON.parse((await call("draw_chain", { ...base, events: [{ label: "a", draw: 2 }, reset("Judge", 4), reset("Lillie", 6), reset("Stamp", 5)] })).text);
  assert.ok(many.goals[0].probability > 0.4, JSON.stringify(many.goals));
  // A shape that cannot fit comes back as the engine's own "Too many states" with the way to split it, not as a crash.
  const huge = await call("draw_chain", { ...base, copies: [{ card: "Metal Energy", count: 3 }, { card: "A", count: 3 }, { card: "B", count: 3 }, { card: "C", count: 3 }], choose_order: ["a", "b", "c", "d", "e", "f"].map((l) => ({ label: l, draw: 3 })), goals: [{ card: "Metal Energy", atLeast: 3 }] });
  assert.ok(!huge.error || /Too many states|Split it/.test(huge.text), huge.text);
});

test("draw_chain: an optional event that changes nothing for the first goal is still played, so the other goals see it", async () => {
  const answer = JSON.parse(
    (
      await call("draw_chain", {
        deck_size: 32,
        prizes: 3,
        hand: [{ card: "Crispin" }],
        in_play: [{ card: "Basic Lightning Energy", count: 2 }],
        copies: [{ card: "Unfair Stamp", count: 1 }, { card: "Basic Fire Energy", count: 4 }, { card: "Basic Lightning Energy", count: 3 }],
        in_deck: [{ card: "Unfair Stamp" }],
        events: [
          { label: "draw5", draw: 5 },
          { label: "Crispin", optional: true, discards: [{ card: "Crispin" }], actions: [{ do: "move", card: "Basic Fire Energy|Basic Lightning Energy", from: "deck", to: "board" }, { do: "shuffle" }] }
        ],
        goals: [{ card: "Unfair Stamp", atLeast: 1 }, { card: "Basic Fire Energy|Basic Lightning Energy", zone: "board", atLeast: 3 }]
      })
    ).text
  );
  assert.strictEqual(answer.goals[1].probability, 1);
  assert.strictEqual(answer.events[1].probabilityItHappens, 1);
});

test("draw_chain: in_deck and in_bottom for the same card are ONE copy, not two", async () => {
  const answer = JSON.parse(
    (
      await call("draw_chain", {
        deck_size: 32,
        prizes: 3,
        copies: [{ card: "Unfair Stamp", count: 1 }],
        in_deck: [{ card: "Unfair Stamp" }],
        in_bottom: [{ card: "Unfair Stamp", depth: 4 }],
        events: [{ label: "draw5", draw: 5 }],
        goals: [{ card: "Unfair Stamp", atLeast: 1 }]
      })
    ).text
  );
  // One Stamp, among the 4 cards that the 5 draws cannot reach: 0. Counted as two copies it would be about 0.15.
  assert.strictEqual(answer.goals[0].probability, 0);
  assert.ok(!(answer.warnings || []).some((w) => /need more copies/.test(w)), JSON.stringify(answer.warnings));
});

test("draw_chain: A|B in a not_in_bottom fact applies to both cards (it used to apply to a card called AB, silently), and is refused where it is meaningless", async () => {
  const base = {
    deck_size: 12,
    prizes: 0,
    copies: [{ card: "Alpha", count: 2 }, { card: "Beta", count: 2 }],
    events: [{ label: "look", actions: [{ do: "reveal", count: 4, from: "bottom" }, { do: "move", card: "Alpha|Beta", from: "revealed", to: "hand" }, { do: "rest", to: "bottom" }] }],
    goals: [{ card: "Alpha|Beta", atLeast: 1 }]
  };
  const joined = JSON.parse((await call("draw_chain", { ...base, not_in_bottom: [{ card: "Alpha|Beta", depth: 4 }] })).text);
  const apart = JSON.parse((await call("draw_chain", { ...base, not_in_bottom: [{ card: "Alpha", depth: 4 }, { card: "Beta", depth: 4 }] })).text);
  assert.strictEqual(joined.goals[0].probability, 0);
  assert.strictEqual(apart.goals[0].probability, 0);
  const refused = await call("draw_chain", { ...base, in_deck: [{ card: "Alpha|Beta" }] });
  assert.ok(refused.error || /cannot name several cards/.test(refused.text), refused.text);
});

test("draw_chain: cards that are only forbidden from the same stretch of the deck still merge into one name (7 names fit)", async () => {
  const SR = "Unfair Stamp|Special Red Card";
  const E = "Basic Fire Energy|Basic Lightning Energy";
  const answer = await call("draw_chain", {
    deck_size: 32,
    prizes: 3,
    hand: [{ card: "Crispin" }],
    copies: [{ card: "Unfair Stamp", count: 1 }, { card: "Special Red Card", count: 1 }, { card: "Judge", count: 2 }, { card: "Basic Fire Energy", count: 4 }, { card: "Basic Lightning Energy", count: 3 }, { card: "Energy Switch", count: 3 }],
    not_in_bottom: [{ card: E, depth: 4 }, { card: SR, depth: 4 }, { card: "Judge", depth: 4 }],
    events: [
      { label: "draw", draw: 5 },
      { label: "Crispin", optional: true, discards: [{ card: "Crispin" }], actions: [{ do: "move", card: E, from: "deck", to: "board" }, { do: "shuffle" }] },
      { label: "Item", optional: true, when: [{ card: SR }, { card: E, zone: "board", atLeast: 1 }], discards: [{ card: SR }] }
    ],
    goals: [{ card: SR, zone: "discard" }]
  });
  assert.ok(!answer.error, answer.text.slice(0, 300));
});

test("a card that is not in the bottom N cards is likelier to be drawn: the draws feel a fact about the bottom even when the card might be Prized", async () => {
  const chance = async (extra) => {
    const r = await call("draw_chain", { deck_size: 32, prizes: 3, copies: [{ card: "X" }], events: [{ label: "draw5", draw: 5 }], goals: [{ card: "X", atLeast: 1, zone: "hand" }], ...extra });
    return JSON.parse(r.text).goals[0].probability;
  };
  const plain = await chance({});
  const roared = await chance({ facts: { not_in_bottom: [{ card: "X", depth: 4 }] } });
  // 35 cards: deck 32 + 3 Prizes. Without the fact 5/35; with it X is in one of 28 deck places or a Prize: 5/31.
  assert.ok(Math.abs(plain - 5 / 35) < 1e-3, String(plain));
  assert.ok(Math.abs(roared - 5 / 31) < 1e-3, String(roared));
});

test("the usage log records every call with run, number, outcome, and a chain's engine job with its size", async () => {
  await call("draw_chain", { deck_size: 21, copies: [{ card: "Metal Energy", count: 3 }], events: [{ label: "draw", draw: 4 }], goals: [{ card: "Metal Energy", atLeast: 1 }] });
  await call("draw_chain", { events: [{ label: "draw", draw: 1 }], goals: [{ card: "X" }] });
  const lines = fs.readFileSync(path.join(outDir, "usage-log.jsonl"), "utf8").split("\n").filter(Boolean).map((l) => JSON.parse(l));
  const calls = lines.filter((l) => l.event === "call" && l.tool === "draw_chain").slice(-2);
  assert.strictEqual(calls.length, 2);
  assert.strictEqual(calls[0].outcome, "ok");
  assert.strictEqual(calls[1].outcome, "error");
  assert.match(calls[1].error, /deck_size/);
  assert.ok(calls[0].run && calls[1].run === calls[0].run && calls[1].n === calls[0].n + 1);
  assert.ok(calls[0].shape && calls[0].args.deck_size === 21);
  const job = lines.find((l) => l.event === "job" && l.job === calls[0].job);
  assert.ok(job && job.status === "done" && job.size.states > 0 && job.goals.length === 1, JSON.stringify(job));
});

test("a hand card the chain never names still goes back into the deck with a hand reset", async () => {
  // Deck 8 with 2 copies of E, a hand of Foo + Bar (named nowhere else), a reset, then a draw of 3: the deck is 10 cards
  // (1 - C(8,3)/C(10,3) = 0.5333), and no probability may be lost (it was 0.3 when the unnamed cards disappeared).
  const r = await call("draw_chain", {
    deck_size: 8,
    hand: [{ card: "Foo" }, { card: "Bar" }],
    copies: [{ card: "E", count: 2 }],
    events: [
      { label: "reset", actions: [{ do: "shuffle_hand" }] },
      { label: "draw", actions: [{ do: "reveal", count: 3 }, { do: "rest", to: "hand" }] },
    ],
    goals: [{ card: "E", atLeast: 1 }],
  });
  assert.ok(!r.error, r.text);
  assert.strictEqual(JSON.parse(r.text).goals[0].probability, 0.5333);
});

fixtureTest("odds_state lists the Stadium in play, so a copy of its output is complete", async () => {
  const link = "replay_fixtures/dr_001.txt";
  let found = null;
  for (let section = 1; section <= 12 && !found; section++) {
    const state = JSON.parse((await call("odds_state", { link, section, group: 0, player: "zosiu" })).text);
    if (state.stadium) found = state;
  }
  assert.ok(found, "a Stadium shows up in some turn of the fixture");
  assert.ok(Object.keys(found.stadium).some((name) => name.includes("Pyroduct")));
});

fixtureTest("odds_state turns the position into pool, zones and facts that the odds tools take back", async () => {
  const state = JSON.parse((await call("odds_state", { link: MATCH, section: 7, group: 4, decklist: "4 Ultra Ball SVI 196\n56 Basic Fire Energy SVE 2" })).text);
  assert.ok(state.pool.deck > 0 && state.pool.prizes >= 0 && state.pool.size >= state.pool.deck);
  assert.strictEqual(typeof state.hand.unknownCount, "number");
  assert.ok(state.unseenCopies["Basic Fire Energy"] > 0);
  assert.strictEqual(state.facts.prizes, state.pool.prizes);
  // Add a fact of our own and hand the whole object back.
  const facts = { ...state.facts, in_top: [{ card: "Ultra Ball", depth: 2 }] };
  const odds = JSON.parse((await call("draw_odds", { link: MATCH, section: 7, group: 4, decklist: "4 Ultra Ball SVI 196\n56 Basic Fire Energy SVE 2", targets: ["Ultra Ball"], draws: [2], facts })).text);
  assert.strictEqual(odds.results["Ultra Ball"].byDraws[0].atLeastOne, 1);
});

fixtureTest("describe_position and odds_state with a decklist list every unseen card with its chance of being Prized", async () => {
  const decklist = "4 Ultra Ball SVI 196\n56 Basic Fire Energy SVE 2";
  const state = JSON.parse((await call("odds_state", { link: MATCH, section: 7, group: 4, decklist })).text);
  const reading = state.prizeReading;
  assert.ok(reading && /unseen cards that could be Prized/.test(reading.note), JSON.stringify(reading));
  const total = Object.values(state.unseenCopies).reduce((a, b) => a + b, 0);
  const row = reading.cards.find((c) => c.card === "Ultra Ball");
  const n = state.pool.prizes;
  // one copy: n of the `total` unseen cards are Prizes
  if (state.unseenCopies["Ultra Ball"] === 1) assert.ok(Math.abs(row.atLeastOneInPrizes - n / total) < 0.001);
  assert.ok(row.atLeastOneInPrizes >= row.allCopiesInPrizes);
  for (const r of reading.cards) assert.strictEqual(r.atLeastInDeck, r.unseen - Math.min(r.unseen - (r.knownInDeck || 0), n), r.card);
  const described = JSON.parse((await call("describe_position", { link: MATCH, section: 7, group: 4, decklist })).text);
  assert.deepStrictEqual(described.prizeReading.cards, reading.cards);
  assert.strictEqual(JSON.parse((await call("describe_position", { link: MATCH, section: 7, group: 4 })).text).prizeReading, undefined);
});

fixtureTest("a card seen earlier in the game and not visible now is known to be in the deck, so it cannot be Prized", async () => {
  const decklist = "4 Ultra Ball SVI 196\n56 Basic Fire Energy SVE 2";
  const state = JSON.parse((await call("odds_state", { link: MATCH, section: 7, group: 4, decklist })).text);
  const known = state.knownInDeck || {};
  // whatever was returned: never more than the unseen copies, listed in the facts and excluded from the Prize candidates
  for (const [card, count] of Object.entries(known)) {
    assert.ok(count > 0 && count <= state.unseenCopies[card], card);
    assert.ok((state.facts.in_deck || []).some((f) => f.card === card && f.count === count), card);
    const row = state.prizeReading.cards.find((c) => c.card === card);
    assert.strictEqual(row.knownInDeck, count);
    if (count === state.unseenCopies[card]) assert.strictEqual(row.atLeastOneInPrizes, 0);
  }
  assert.strictEqual(Object.keys(known).length > 0, /KNOWN NOT PRIZED/.test(state.prizeReading.note));
});

test("draw_chain and draw_odds work with no link, from a situation described in words", async () => {
  // 21 cards, 3 Metal Energy; Metal Maker twice: look at 4, Energy to play, the rest to the bottom.
  const maker = { label: "Metal Maker", actions: [{ do: "reveal", count: 4 }, { do: "move", card: "Metal Energy", from: "revealed", to: "board" }, { do: "rest", to: "bottom" }] };
  const chain = JSON.parse(
    (await call("draw_chain", { deck_size: 21, copies: [{ card: "Metal Energy", count: 3 }], events: [maker, maker], goals: [{ card: "Metal Energy", atLeast: 1, zone: "moved" }] })).text
  );
  assert.ok(Math.abs(chain.goals[0].probability - 0.785) < 0.001, String(chain.goals[0].probability));
  const odds = JSON.parse((await call("draw_odds", { deck_size: 21, copies: [{ card: "Metal Energy", count: 3 }], targets: ["Metal Energy"], draws: [4] })).text);
  assert.ok(Math.abs(odds.results["Metal Energy"].byDraws[0].atLeastOne - 0.4887) < 0.0002);
  const missing = await call("draw_chain", { events: [{ draw: 1 }], goals: [{ card: "X" }] });
  assert.match(JSON.stringify(missing), /deck_size/);
});

fixtureTest("a picture of a position, and of an alternative with edits", async () => {
  const plain = await call("render_position", { link: DUMMY, section: 3, group: 2, art: false });
  assert.match(plain.text, /Board at Turn 3/);
  const file = plain.text.match(/saved to (\S+\.svg)/)[1];
  assert.match(fs.readFileSync(file, "utf8"), /<svg/);

  const changes = [
    { op: "switch", to: "Celebi" },
    { op: "attach", card: "Basic Darkness Energy", to: "active" },
    { op: "damage", pokemon: "Yveltal", amount: 30 },
  ];
  const alternative = await call("render_position", { link: DUMMY, section: 3, group: 2, art: false, label: "Celebi in", changes });
  assert.match(alternative.text, /Alternative to Turn 3.*not rule-checked.*zosiu switches Celebi in for Beldum/);
  const svg = fs.readFileSync(alternative.text.match(/saved to (\S+\.svg)/)[1], "utf8");
  assert.match(svg, />Celebi in</);
  assert.match(svg, />90</, "Yveltal's damage 60 + 30");
});

fixtureTest("legal_actions: options before a step, and the move played is one of them", async () => {
  const result = JSON.parse((await call("legal_actions", { link: MATCH, section: 7, group: 4 })).text);
  assert.strictEqual(result.player, "zosiu");
  assert.strictEqual(result.turn.alreadyThisTurn.supporterPlayed, true);
  assert.ok(!result.options.some((o) => o.kind === "supporter"), "one Supporter per turn");
  assert.ok(result.options.some((o) => o.kind === "pass"));
  assert.deepStrictEqual(result.played, { move: { kind: "item", card: "Energy Switch" }, listed: true });
});

fixtureTest("review_range with_options lists the options before each move and whether the played move was among them", async () => {
  const text = (await call("review_range", { link: MATCH, from: "7.2", to: "7.6", with_options: true })).text;
  assert.match(text, /Options before each move/);
  assert.match(text, /7\.4 +zosiu could: .*item/);
  assert.match(text, /played: item Energy Switch \(listed\)/);
  assert.ok(!/NOT listed/.test(text));
});

fixtureTest("describe_position carries the options before the step", async () => {
  const result = JSON.parse((await call("describe_position", { link: MATCH, section: 7, group: 4 })).text);
  assert.match(result.optionsBeforeThisStep, /7\.4 +zosiu could: .*\n +played: item Energy Switch \(listed\)/);
});

fixtureTest("describe_position reports cards a player took by choice (search effects), not random draws", async () => {
  const result = JSON.parse((await call("describe_position", { link: "replay_fixtures/match_6b2bae99.txt", section: 2, group: 2 })).text);
  const searches = result.tutoring.searches;
  assert.deepStrictEqual(
    searches.map((s) => [s.position, s.player, s.source, s.kind, s.cards]),
    [
      ["1.2", "zosiu", "Ultra Ball", "search", ["Slowpoke"]],
      ["2.2", "yaykalani", "Metallic Signal", "search", ["Metang", "Metang"]],
    ]
  );
  assert.match(result.tutoring.note, /BY CHOICE/);
});

fixtureTest("review_range notes a search under its step", async () => {
  const text = (await call("review_range", { link: "replay_fixtures/match_6b2bae99.txt", from: "2" })).text;
  assert.match(text, /2\.2 .*Metallic Signal\.[\s\S]*moves +yaykalani: deck → hand: Metang, Metang[\s\S]*SEARCH yaykalani chose by Metallic Signal \(search\): Metang, Metang/);
});

fixtureTest("check_plan stops at the second Supporter of a turn and says why", async () => {
  // Before 7.4 the turn already has its Supporter (Crispin at 7.2).
  const own = JSON.parse((await call("check_plan", { link: MATCH, section: 7, group: 4, steps: [{ kind: "item", card: "Energy Switch" }, { kind: "supporter", card: "Boss's Orders" }, { kind: "pass" }] })).text);
  assert.strictEqual(own.valid, false);
  assert.deepStrictEqual(own.steps.map((s) => s.ok), [true, false, false]);
  assert.match(own.steps[1].problem, /Supporter was already played/);
  assert.match(own.steps[2].problem, /not checked/);
  assert.ok(own.steps[0].stillAllowedAfter.length > 0);
});

fixtureTest("check_plan: one Supporter then attack ends the turn", async () => {
  const plan = JSON.parse((await call("check_plan", { link: MATCH, section: 7, group: 2, steps: [{ kind: "supporter", card: "Crispin" }, { kind: "attack", card: "Rapid-Fire Combo" }, { kind: "item", card: "Ultra Ball" }] })).text);
  assert.deepStrictEqual(plan.steps.map((s) => s.ok), [true, true, false]);
  assert.match(plan.steps[2].problem, /turn already ended with an attack/);
});

fixtureTest("legal_actions: the first player's first turn has no Supporter and no attack", async () => {
  const result = JSON.parse((await call("legal_actions", { link: MATCH, section: 1, group: 3 })).text);
  assert.ok(!result.options.some((o) => o.kind === "supporter" || o.kind === "attack"));
  assert.ok(result.notes.some((n) => /First player's first turn/.test(n)));
});

fixtureTest("a change that cannot be made is an error that says why", async () => {
  const result = await call("render_position", { link: DUMMY, section: 3, group: 2, art: false, changes: [{ op: "attach", card: "Boss's Orders", to: "active" }] });
  assert.ok(result.error);
  assert.match(result.text, /Change 1 \(attach\).*not in zosiu's known hand/);
});

test("draw_chain: a `choose` action picks the best card after seeing what was revealed", async () => {
  const situation = {
    deck_size: 4,
    copies: [{ card: "Basic Fire Energy" }, { card: "Basic Lightning Energy" }],
    in_deck: [{ card: "Basic Fire Energy" }, { card: "Basic Lightning Energy" }],
    goals: [{ card: "Basic Lightning Energy", atLeast: 1, zone: "board" }],
  };
  const take = (card) => ({ label: `take ${card.split(" ")[1]}`, actions: [{ do: "move", card, from: "revealed", to: "board" }, { do: "rest", to: "bottom" }] });
  const look = (picker) => [{ label: "Roar", actions: [{ do: "reveal", count: 2 }, picker] }];
  const choose = { do: "choose", options: [take("Basic Fire Energy"), take("Basic Lightning Energy")] };
  const fixedPreference = { do: "move", card: "Basic Fire Energy|Basic Lightning Energy", from: "revealed", to: "board" };

  const chosen = JSON.parse((await call("draw_chain", { ...situation, events: look(choose) })).text);
  const fixed = JSON.parse((await call("draw_chain", { ...situation, events: [{ label: "Roar", actions: [{ do: "reveal", count: 2 }, fixedPreference, { do: "rest", to: "bottom" }] }] })).text);
  // Lightning is among the 2 cards revealed from 4 in half of the cases; taking Fire first whenever it is there loses the Lightning-with-Fire cases.
  assert.ok(Math.abs(chosen.goals[0].probability - 0.5) < 1e-3, `chosen ${chosen.goals[0].probability}`);
  assert.ok(Math.abs(fixed.goals[0].probability - 1 / 3) < 1e-3, `fixed ${fixed.goals[0].probability}`);
  // the decisions say what to take when
  const rows = chosen.decisions.flatMap((d) => d.situations.filter((s) => s.bestToPlay).map((s) => `${d.label} | ${s.situation}`));
  assert.ok(rows.some((r) => /take Lightning \| just looked at:.*Lightning/.test(r)), rows.join("\n"));
});

test("draw_chain choose_order: a long playbook is cut to the likely rows, with a summary; detail returns all", async () => {
  const F = "Basic Fire Energy";
  const L = "Basic Lightning Energy";
  const take = (card) => ({ label: `take ${card.split(" ")[1]}`, actions: [{ do: "move", card, from: "revealed", to: "board" }, { do: "rest", to: "bottom" }] });
  const args = {
    deck_size: 28,
    hand: [{ card: "Crispin" }, { card: "Flip the Script" }, { card: "Run Errand" }],
    in_play: [{ card: "Mega Rayquaza ex" }],
    copies: [{ card: F, count: 4 }, { card: L, count: 3 }],
    in_deck: [{ card: F, count: 4 }, { card: L, count: 3 }],
    goals: [{ card: `${F}|${L}`, atLeast: 5, zone: "total" }],
    choose_order: [
      { label: "Roar", when: [{ card: "Mega Rayquaza ex", zone: "board" }], actions: [{ do: "reveal", count: 4 }, { do: "choose", options: [take(F), take(L)] }] },
      { label: "Flip", discards: [{ card: "Flip the Script" }], draw: 3 },
      { label: "Errand", discards: [{ card: "Run Errand" }], draw: 2 },
      { label: "Crispin", discards: [{ card: "Crispin" }], actions: [{ do: "move", card: F, from: "deck", to: "board" }, { do: "move", card: L, from: "deck", to: "hand" }, { do: "shuffle" }] },
    ],
  };
  const short = JSON.parse((await call("draw_chain", args)).text);
  assert.ok(short.playbook.length <= 20);
  assert.ok(short.playbookRows.total > 20);
  assert.ok(short.playbookSummary.some((a) => a.action === "Roar: take Fire"));
  const full = JSON.parse((await call("draw_chain", { ...args, detail: true })).text);
  assert.strictEqual(full.playbook.length, short.playbookRows.total);
  assert.strictEqual(full.playbookRows, undefined);
  const few = JSON.parse((await call("draw_chain", { ...args, max_rows: 5 })).text);
  assert.strictEqual(few.playbook.length, 5);
});

test("draw_chain: a long calculation returns a job to poll, and can be cancelled", async () => {
  const slow = new Client({ name: "test", version: "1" });
  await slow.connect(
    new StdioClientTransport({
      command: "node",
      args: [path.join(__dirname, "server.js")],
      cwd: path.join(__dirname, ".."),
      env: { ...process.env, ROTOMI_OUT_DIR: outDir, ROTOMI_CHAIN_WAIT_MS: "1" },
    })
  );
  try {
    const run = async (name, args) => {
      const r = await slow.callTool({ name, arguments: name === "draw_chain" ? modern(args) : args });
      return { error: r.isError === true, text: r.content.map((c) => c.text).join("\n") };
    };
    const F = "Basic Fire Energy";
    const L = "Basic Lightning Energy";
    const roar = (label) => ({ label, when: [{ card: "Mega Rayquaza ex", zone: "board" }], actions: [{ do: "reveal", count: 4 }, { do: "move", card: `${F}|${L}`, from: "revealed", to: "board" }, { do: "rest", to: "bottom" }] });
    const args = {
      deck_size: 28,
      hand: [{ card: "Crispin" }, { card: "Flip the Script" }, { card: "Run Errand" }],
      in_play: [{ card: "Mega Rayquaza ex" }],
      copies: [{ card: F, count: 4 }, { card: L, count: 3 }],
      in_deck: [{ card: F, count: 4 }, { card: L, count: 3 }],
      goals: [{ card: `${F}|${L}`, atLeast: 5, zone: "total" }],
      choose_order: [
        roar("Roar"),
        roar("Roar2"),
        { label: "Flip", discards: [{ card: "Flip the Script" }], draw: 3 },
        { label: "Errand", discards: [{ card: "Run Errand" }], draw: 2 },
        { label: "Crispin", discards: [{ card: "Crispin" }], actions: [{ do: "move", card: F, from: "deck", to: "board" }, { do: "move", card: L, from: "deck", to: "hand" }, { do: "shuffle" }] },
        { label: "Attach", once: true, actions: [{ do: "move", card: `${F}|${L}`, from: "hand", to: "board" }] },
      ],
    };
    // finished job
    const started = JSON.parse((await run("draw_chain", args)).text);
    assert.strictEqual(started.status, "running");
    assert.ok(started.job);
    const polled = await run("chain_job", { job: started.job, wait_seconds: 30 });
    const answer = JSON.parse(polled.text);
    assert.ok(Math.abs(answer.goals[0].probability - 0.5549) < 1e-3, polled.text.slice(0, 200));
    // cancelled job
    const second = JSON.parse((await run("draw_chain", args)).text);
    const cancelled = JSON.parse((await run("chain_job", { job: second.job, cancel: true })).text);
    assert.strictEqual(cancelled.status, "cancelled");
    const after = await run("chain_job", { job: second.job });
    assert.ok(after.error && /cancelled/.test(after.text));
    const unknown = await run("chain_job", { job: "job-nope" });
    assert.ok(unknown.error);
  } finally {
    await slow.close();
  }
});

test("draw_chain cases: weights give a weighted chance, and the summary compares the play with the first case", async () => {
  const args = {
    deck_size: 10,
    copies: [{ card: "Basic Fire Energy", count: 2 }],
    in_deck: [{ card: "Basic Fire Energy", count: 2 }],
    events: [{ label: "draw", draw: 1 }],
    goals: [{ card: "Basic Fire Energy", atLeast: 1, zone: "hand" }],
    cases: [
      { label: "2 in deck", weight: 1 },
      { label: "both prized", weight: 3, prizes: 1, prized: [{ card: "Basic Fire Energy", count: 2 }], in_deck: [] },
    ],
  };
  const raw = (await call("draw_chain", args)).text;
  const r = JSON.parse(raw.startsWith("{") ? raw : (() => { throw new Error(raw); })());
  const [a, b] = r.cases;
  assert.ok(a.probability > 0.15 && a.probability < 0.25, `${a.probability}`);
  assert.equal(b.probability, 0);
  assert.ok(Math.abs(r.summary.weightedProbability - a.probability / 4) < 1e-3, JSON.stringify(r.summary));
  assert.equal(r.summary.comparedWith, "2 in deck");
  assert.equal(r.summary.cases[1].openingChanged, false);
});

test("jobs: a finished answer is read back from its file after a restart, and odd ids are refused", async () => {
  const fs = require("fs");
  const os = require("os");
  const path = require("path");
  const { createJobs } = require("./jobs.js");
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), "rotomi-jobs-"));
  const first = createJobs({ dir });
  const job = first.start("t", async () => ({ answer: 42 }));
  await first.wait(job, 1000);
  assert.deepEqual(createJobs({ dir }).finished(job.id), { answer: 42 }); // a new server instance
  assert.equal(createJobs({ dir }).finished("job-zzz-999"), undefined);
  assert.equal(createJobs({ dir }).finished("../../etc/passwd"), undefined);
});

test("draw_chain shuffle_hand: the hand goes back into the deck and the next draw can miss it", async () => {
  const args = {
    deck_size: 9,
    hand: [{ card: "Basic Fire Energy" }],
    goals: [{ card: "Basic Fire Energy", atLeast: 1, zone: "hand" }],
  };
  const judge = { label: "Judge", actions: [{ do: "shuffle_hand" }, { do: "reveal", count: 4 }, { do: "rest", to: "hand" }] };
  const withoutShuffle = JSON.parse((await call("draw_chain", { ...args, events: [{ label: "draw", draw: 4 }] })).text);
  const reset = JSON.parse((await call("draw_chain", { ...args, events: [judge] })).text);
  assert.ok(Math.abs(withoutShuffle.goals[0].probability - 1) < 1e-3);
  // 10 cards in the deck now (9 + the Fire), 4 drawn
  assert.ok(Math.abs(reset.goals[0].probability - 0.4) < 1e-3, `${reset.goals[0].probability}`);
});

test("draw_chain: names always written together as A|B are merged, so 8 cards in 4 pairs fit under the limit of 6", async () => {
  const pairs = [["Card A1", "Card A2"], ["Card B1", "Card B2"], ["Card C1", "Card C2"], ["Card D1", "Card D2"]];
  const names = pairs.flat();
  const either = ([x, y]) => `${x}|${y}`;
  const args = {
    deck_size: 10,
    copies: names.map((card) => ({ card })),
    in_deck: names.map((card) => ({ card })),
    events: [{ label: "draw", draw: 2 }, { label: "check", when: pairs.slice(1).map((p) => ({ card: either(p) })), actions: [] }],
    goals: [{ card: either(pairs[0]), atLeast: 1, zone: "hand" }],
  };
  const r = JSON.parse((await call("draw_chain", args)).text);
  assert.ok(Math.abs(r.goals[0].probability - 17 / 45) < 1e-3, JSON.stringify(r).slice(0, 300));
});

test("draw_chain: events that share a named limit stop at its max, with no gates and no extra names", async () => {
  const args = { deck_size: 10, copies: [{ card: "Basic Fire Energy" }], in_deck: [{ card: "Basic Fire Energy" }], goals: [{ card: "Basic Fire Energy", atLeast: 1, zone: "hand" }] };
  const chance = async (events) => JSON.parse((await call("draw_chain", { ...args, events })).text).goals[0].probability;
  const supporter = (label) => ({ label, draw: 1, limits: [{ name: "supporter", max: 1 }] });
  assert.ok(Math.abs((await chance([{ label: "A", draw: 1 }, { label: "B", draw: 1 }])) - 0.2) < 1e-3);
  assert.ok(Math.abs((await chance([supporter("Judge"), supporter("Lillie's")])) - 0.1) < 1e-3);
  assert.ok(Math.abs((await chance([supporter("Judge"), { label: "Attach", draw: 1, limits: [{ name: "attach" }] }])) - 0.2) < 1e-3);
  assert.ok(Math.abs((await chance([{ label: "A", draw: 1, limits: [{ name: "attach" }] }, { label: "B", draw: 1, limits: [{ name: "attach" }] }])) - 0.1) < 1e-3);
  // Any name, any maximum: two uses allowed of "x" means both events happen; a third would not.
  const x = (label) => ({ label, draw: 1, limits: [{ name: "x", max: 2 }] });
  assert.ok(Math.abs((await chance([x("A"), x("B")])) - 0.2) < 1e-3);
  // change_limit adds or takes away uses: one more use lets the second event happen; taking one away (or more) blocks it.
  const one = (label) => ({ label, draw: 1, limits: [{ name: "x", max: 1 }] });
  const change = (by) => ({ label: "change", actions: [{ do: "change_limit", name: "x", by }] });
  assert.ok(Math.abs((await chance([one("A"), one("B")])) - 0.1) < 1e-3);
  assert.ok(Math.abs((await chance([change(1), one("A"), one("B")])) - 0.2) < 1e-3);
  assert.ok(Math.abs((await chance([one("A"), change(-1), one("B")])) - 0.1) < 1e-3);
  // limits declared on the call start at their max (here 2, so both happen), and `limit_left` can gate an event on what is left.
  const declared = JSON.parse((await call("draw_chain", { ...args, limits: [{ name: "x", max: 2 }], events: [one("A"), one("B")] })).text).goals[0].probability;
  assert.ok(Math.abs(declared - 0.2) < 1e-3, "the declared start (2) wins over the max of the events (1)");
  const gated = JSON.parse((await call("draw_chain", { ...args, events: [one("A"), { label: "B", draw: 1, when: [{ card: "x", zone: "limit_left", atLeast: 1 }] }] })).text);
  assert.ok(Math.abs(gated.goals[0].probability - 0.1) < 1e-3, "nothing is left after A, so B waits for it");
});

// Sampling instead of refusing: a chain too big to follow exactly is estimated, unless `simulate: "never"`.
const resetChain = {
  deck_size: 8,
  hand: [{ card: "Foo" }, { card: "Bar" }],
  copies: [{ card: "E", count: 2 }],
  events: [
    { label: "reset", actions: [{ do: "shuffle_hand" }] },
    { label: "draw", actions: [{ do: "reveal", count: 3 }, { do: "rest", to: "hand" }] },
  ],
  goals: [{ card: "E", atLeast: 1 }],
};

test("simulate: exact is the default for a chain that fits, and says so", async () => {
  const r = JSON.parse((await call("draw_chain", resetChain)).text);
  assert.strictEqual(r.simulated, false);
  assert.strictEqual(r.goals[0].probability, 0.5333);
});

test("simulate: always estimates, within its own error of the exact answer, with the same seed giving the same estimate", async () => {
  const a = JSON.parse((await call("draw_chain", { ...resetChain, simulate: "always", samples: 5000 })).text);
  const b = JSON.parse((await call("draw_chain", { ...resetChain, simulate: "always", samples: 5000 })).text);
  assert.strictEqual(a.simulated, true);
  assert.strictEqual(a.samples, 5000);
  assert.ok(a.standardError > 0 && a.standardError < 0.01, String(a.standardError));
  assert.ok(Math.abs(a.goals[0].probability - 0.5333) < 4 * a.standardError + 1e-4, JSON.stringify(a.goals));
  assert.deepStrictEqual(a.goals, b.goals);
  assert.strictEqual(a.exactFailure, null);
  assert.match(a.method, /ESTIMATE/);
});

test("simulate: auto leaves the least likely states out when the budget is small, and estimates when the bounds are too far apart; never refuses nothing and stays exact", async () => {
  const wide = {
    deck_size: 40,
    copies: [{ card: "E", count: 4 }, { card: "F", count: 4 }, { card: "G", count: 4 }],
    events: [
      { label: "first", actions: [{ do: "reveal", count: 6 }, { do: "rest", to: "hand" }] },
      { label: "second", actions: [{ do: "reveal", count: 6 }, { do: "rest", to: "hand" }] },
    ],
    goals: [{ card: "E", atLeast: 2 }],
  };
  const exact = JSON.parse((await call("draw_chain", { ...wide, simulate: "never" })).text);
  assert.strictEqual(exact.simulated, false);
  assert.ok(!exact.bounded);
  // A budget of one transition: almost everything is left out, the bounds are far apart, so it falls back to sampling.
  const auto = JSON.parse((await call("draw_chain", { ...wide, exact_transitions: 1, samples: 5000 })).text);
  assert.strictEqual(auto.simulated, true);
  assert.match(auto.exactFailure, /Too many states/);
  assert.ok(Math.abs(auto.goals[0].probability - exact.goals[0].probability) < 4 * auto.standardError + 1e-4);
  // `bounds` keeps the bounds however wide: they contain the exact answer.
  const bounds = JSON.parse((await call("draw_chain", { ...wide, simulate: "bounds", exact_transitions: 1 })).text);
  assert.strictEqual(bounds.bounded, true);
  assert.ok(bounds.lostMass > 0.5);
  assert.ok(bounds.goals[0].probability <= exact.goals[0].probability + 1e-4 && exact.goals[0].probability <= bounds.goals[0].atMost + 1e-4);
});

test("simulate: a choose_order is exact unless sampling is asked for outright", async () => {
  const r = await call("draw_chain", {
    deck_size: 20,
    copies: [{ card: "E", count: 2 }],
    choose_order: [{ label: "draw2", draw: 2 }, { label: "draw3", draw: 3 }],
    goals: [{ card: "E", atLeast: 1 }],
    exact_transitions: 1,
  });
  assert.ok(!r.error, r.text);
  assert.notStrictEqual(JSON.parse(r.text).simulated, true);
});

test("the usage log says how a chain's numbers were got: exact, bounded, refined or sampled, with the left-out probability and the error", async () => {
  const wide = {
    deck_size: 40,
    copies: [{ card: "E", count: 4 }, { card: "F", count: 4 }, { card: "G", count: 4 }],
    events: [
      { label: "first", actions: [{ do: "reveal", count: 6 }, { do: "rest", to: "hand" }] },
      { label: "second", actions: [{ do: "reveal", count: 6 }, { do: "rest", to: "hand" }] },
    ],
    goals: [{ card: "E", atLeast: 2 }],
  };
  await call("draw_chain", wide);
  await call("draw_chain", { ...wide, simulate: "bounds", exact_transitions: 8 });
  await call("draw_chain", { ...wide, exact_transitions: 1, samples: 300 });
  const lines = fs.readFileSync(path.join(outDir, "usage-log.jsonl"), "utf8").split("\n").filter(Boolean).map((l) => JSON.parse(l));
  const jobs = lines.filter((l) => l.event === "job").slice(-3);
  assert.deepStrictEqual(jobs.map((j) => j.how), ["exact", "bounded", "simulated"]);
  assert.ok(jobs[1].lostMass > 0 && Array.isArray(jobs[1].range) && jobs[1].range[0] <= jobs[1].range[1], JSON.stringify(jobs[1]));
  assert.ok(jobs[2].standardError > 0 && /Too many states/.test(jobs[2].exactFailure), JSON.stringify(jobs[2]));
  const calls = lines.filter((l) => l.event === "call" && l.tool === "draw_chain").slice(-3);
  assert.strictEqual(calls[1].shape.simulate, "bounds");
  assert.strictEqual(calls[1].shape.exactTransitions, 8);
});

test("draw_chain in the generic vocabulary: a declared pile, zone lists, size: and moved:", async () => {
  // Lost Zone is a pile of the caller's own: two Fire Energy start in it; the chain moves one to the hand, then one card to the board.
  const args = {
    deck_size: 10,
    hand: [{ card: "Cyrano" }],
    copies: [{ card: "Basic Fire Energy", count: 1 }],
    in_deck: [{ card: "Basic Fire Energy", count: 1 }],
    piles: [{ name: "lost", cards: [{ card: "Basic Fire Energy", count: 2 }] }],
    events: [
      { label: "recover", actions: [{ do: "move", card: "Basic Fire Energy", from: "lost", to: "hand" }] },
      { label: "attach", actions: [{ do: "move", card: "Basic Fire Energy", from: "hand", to: "board" }] },
    ],
    goals: [
      { card: "Basic Fire Energy", atLeast: 1, zone: "moved:board" },
      { atLeast: 1, zone: "size:lost" },
      { card: "Basic Fire Energy", atLeast: 2, zone: ["lost", "moved:board"] },
    ],
  };
  const r = await call("draw_chain", args);
  assert.ok(!r.error, r.text.slice(0, 300));
  const result = JSON.parse(r.text);
  assert.deepStrictEqual(result.goals.map((g) => g.probability), [1, 1, 1]);
  assert.deepStrictEqual(result.events.map((e) => e.probabilityItHappens), [1, 1]);
});

test("draw_chain warns about a reveal nobody places, and about multi-use limits with cards put into play but no change_limit", async () => {
  const base = { deck_size: 10, hand: [{ card: "Metang" }], copies: [{ card: "Basic Fire Energy", count: 2 }], in_deck: [{ card: "Basic Fire Energy", count: 2 }], goals: [{ card: "Basic Fire Energy", atLeast: 1, zone: "hand" }] };
  const ask = async (events, extra = {}) => JSON.parse((await call("draw_chain", { ...base, events, ...extra })).text);
  const looked = await ask([{ label: "look", actions: [{ do: "reveal", count: 2 }] }]);
  assert.ok((looked.warnings || []).some((w) => w.includes("reveal cards but never place them") && w.includes("look")));
  const placed = await ask([{ label: "draw", actions: [{ do: "reveal", count: 1 }, { do: "put", to: "hand" }] }]);
  assert.ok(!(placed.warnings || []).some((w) => w.includes("never place")));
  const bench = [{ label: "bench", actions: [{ do: "move", card: "Metang", from: "hand", to: "board" }] }, { label: "use", limits: [{ name: "mm", max: 3 }], actions: [{ do: "reveal", count: 1 }, { do: "put", to: "hand" }] }];
  const warned = await ask(bench);
  assert.ok((warned.warnings || []).some((w) => w.includes("change_limit")));
  const fixed = await ask([{ ...bench[0], actions: [...bench[0].actions, { do: "change_limit", name: "mm", by: 1 }] }, bench[1]]);
  assert.ok(!(fixed.warnings || []).some((w) => w.includes("change_limit")));
});

test("draw_chain goals can read a limit (zone limit_left): a counter used as a win flag, no 'no copy' warning for the limit's name", async () => {
  const args = {
    deck_size: 10,
    hand: [{ card: "A" }],
    copies: [{ card: "B", count: 3 }],
    limits: [{ name: "win", max: 1 }],
    events: [
      { label: "draw", actions: [{ do: "reveal", count: 1 }, { do: "put", to: "hand" }] },
      { label: "check", when: [{ card: "B", zone: "hand" }], actions: [{ do: "change_limit", name: "win", by: -1 }] },
    ],
  };
  const spent = JSON.parse((await call("draw_chain", { ...args, goals: [{ card: "win", atMost: 0, zone: "limit_left" }] })).text);
  assert.ok(Math.abs(spent.goals[0].probability - 0.3) < 1e-9, JSON.stringify(spent.goals));
  const left = JSON.parse((await call("draw_chain", { ...args, goals: [{ card: "win", atLeast: 1, zone: "limit_left" }] })).text);
  assert.ok(Math.abs(left.goals[0].probability - 0.7) < 1e-9, JSON.stringify(left.goals));
  assert.ok(!(spent.warnings || []).some((w) => w.includes("No copy")), JSON.stringify(spent.warnings));
});

test("draw_chain with alternatives keeps each decision to its 12 likeliest situations, and says how many were left out", async () => {
  const args = JSON.parse(require("fs").readFileSync(require("path").join(__dirname, "docs", "examples", "hand-disruption-compare.json"), "utf8"));
  const result = JSON.parse((await call("draw_chain", args)).text);
  const decisions = result.alternatives.flatMap((a) => a.decisions || []);
  assert.ok(decisions.length > 0);
  assert.ok(decisions.every((d) => d.situations.length <= 12), JSON.stringify(decisions.map((d) => d.situations.length)));
  assert.ok(decisions.some((d) => d.situationsNotShown > 0), "at least one decision had more than 12 situations");
  const full = JSON.parse((await call("draw_chain", { ...args, detail: true })).text);
  assert.ok(full.alternatives.flatMap((a) => a.decisions || []).some((d) => d.situations.length > 12));
});

test("draw_chain: not_in_bottom is felt by the draws before the stretch, also when the chain names a card the fact leaves out (exact values by enumeration)", async () => {
  const base = { deck_size: 30, hand: [{ card: "Crispin" }], prizes: 3, copies: [{ card: "Judge", count: 2 }, { card: "Basic Lightning Energy", count: 3 }], not_in_bottom: [{ card: "Judge", depth: 4 }], events: [{ label: "draw", actions: [{ do: "reveal", count: 8 }, { do: "put", to: "hand" }] }] };
  const ask = async (extra) => JSON.parse((await call("draw_chain", { ...base, ...extra })).text);
  const judge = { card: "Judge", atLeast: 1, zone: "hand" };
  const light = { card: "Basic Lightning Energy", atLeast: 1, zone: "hand" };
  const alone = await ask({ goals: [judge] });
  const both = await ask({ goals: [judge, light] });
  const sure = await ask({ goals: [judge, light], in_deck: [{ card: "Judge", count: 1 }] });
  assert.ok(Math.abs(alone.goals[0].probability - 14 / 29) < 1e-3, JSON.stringify(alone.goals));
  assert.ok(Math.abs(both.goals[0].probability - 14 / 29) < 1e-3, JSON.stringify(both.goals));
  assert.ok(Math.abs(both.goals[1].probability - 0.5746) < 1e-3, JSON.stringify(both.goals));
  assert.ok(Math.abs(sure.goals[0].probability - 0.50549) < 1e-3 && Math.abs(sure.goals[1].probability - 0.57283) < 1e-3, JSON.stringify(sure.goals));
});

test("draw_chain warns about not_in_bottom entries with different depths (approximate), and not about one depth", async () => {
  const base = { deck_size: 30, hand: [{ card: "Crispin" }], copies: [{ card: "Judge", count: 2 }, { card: "Basic Lightning Energy", count: 3 }], events: [{ label: "draw", actions: [{ do: "reveal", count: 8 }, { do: "put", to: "hand" }] }], goals: [{ card: "Judge", atLeast: 1, zone: "hand" }] };
  const mixed = JSON.parse((await call("draw_chain", { ...base, not_in_bottom: [{ card: "Judge", depth: 4 }, { card: "Basic Lightning Energy", depth: 2 }] })).text);
  assert.ok((mixed.warnings || []).some((w) => w.includes("not_in_bottom") && w.includes("different depths")), JSON.stringify(mixed.warnings));
  const one = JSON.parse((await call("draw_chain", { ...base, not_in_bottom: [{ card: "Judge", depth: 4 }, { card: "Basic Lightning Energy", depth: 4 }] })).text);
  assert.ok(!(one.warnings || []).some((w) => w.includes("not_in_bottom")), JSON.stringify(one.warnings));
});

test("draw_chain flags a first goal that is certain or impossible in every alternative", async () => {
  const base = { deck_size: 10, hand: [{ card: "A" }], copies: [{ card: "B", count: 3 }], events: [{ label: "draw", actions: [{ do: "reveal", count: 1 }, { do: "put", to: "hand" }] }] };
  const certain = JSON.parse((await call("draw_chain", { ...base, goals: [{ card: "B", atLeast: 0, zone: "hand" }] })).text);
  assert.ok((certain.warnings || []).some((w) => w.includes("cannot tell the choices apart")), JSON.stringify(certain.warnings));
  const normal = JSON.parse((await call("draw_chain", { ...base, goals: [{ card: "B", atLeast: 1, zone: "hand" }] })).text);
  assert.ok(!(normal.warnings || []).some((w) => w.includes("cannot tell the choices apart")), JSON.stringify(normal.warnings));
});

test("draw_chain answers carry a verdict block: method per line, margin, whether the winner is clear, every warning", async () => {
  const args = JSON.parse(fs.readFileSync(path.join(__dirname, "docs", "examples", "hand-disruption-compare.json"), "utf8"));
  const result = JSON.parse((await call("draw_chain", args)).text);
  const v = result.verdict;
  assert.ok(v && v.lines.length === 2 && v.allExact === true && v.winnerClear === true, JSON.stringify(v));
  assert.strictEqual(v.best, "Lillie now");
  assert.ok(v.marginPoints > 5, String(v.marginPoints));
  assert.ok(v.lines.every((l) => l.how === "exact" && /%$/.test(l.chance)));
  assert.ok((v.warnings || []).length === (result.alternatives.flatMap((a) => a.warnings || []).filter((w, i, all) => all.indexOf(w) === i).length), "the verdict carries the warnings in full");
});

test("draw_chain check_only: a dry run gives validity, size class and preview goals in seconds; refused for cases and choose_order", async () => {
  const small = JSON.parse((await call("draw_chain", { deck_size: 10, hand: [{ card: "A" }], copies: [{ card: "B", count: 3 }], events: [{ label: "draw", actions: [{ do: "reveal", count: 2 }, { do: "put", to: "hand" }] }], goals: [{ card: "B", atLeast: 1, zone: "hand" }], check_only: true })).text);
  assert.strictEqual(small.checkOnly, true);
  assert.strictEqual(small.size.class, "small");
  assert.ok(small.previewGoals, JSON.stringify(small));
  const big = JSON.parse((await call("draw_chain", { ...JSON.parse(fs.readFileSync(path.join(__dirname, "docs", "examples", "hand-disruption-compare.json"), "utf8")), check_only: true })).text);
  assert.ok(["medium", "large"].includes(big.size.class), JSON.stringify(big.size));
  assert.ok(big.size.probabilityLeftOutAtPreview > 0);
  const refused = await client.callTool({ name: "draw_chain", arguments: modern({ deck_size: 10, hand: [{ card: "A" }], copies: [{ card: "B", count: 3 }], goals: [{ card: "B", atLeast: 1, zone: "hand" }], cases: [{ label: "x" }], check_only: true }) });
  assert.ok(refused.isError || /check_only/.test(refused.content[0].text), refused.content[0].text);
});

test("draw_chain answers carry `modelled`: the events, goals and start as typed, for the answer to state its assumptions", async () => {
  const args = JSON.parse(fs.readFileSync(path.join(__dirname, "docs", "examples", "hand-disruption-compare.json"), "utf8"));
  const result = JSON.parse((await call("draw_chain", args)).text);
  const m = result.modelled;
  assert.ok(m && m.alternatives.length === 2 && m.goals.length >= 1 && m.start.deck_size === args.deck_size, JSON.stringify(m).slice(0, 300));
  assert.ok(m.alternatives[0].events.some((e) => e.startsWith("Lillie NOW") && e.includes("shuffle_into_stack")), m.alternatives[0].events.join("\n"));
  assert.ok(result.verdict.note.includes("modelled"));
});

test("get_patterns gives the patterns with the example list, one example's full input, and names the examples when it is wrong", async () => {
  const all = await call("get_patterns", {});
  assert.ok(all.text.includes("win flag") && all.text.includes("hand-disruption-compare"));
  const one = JSON.parse((await call("get_patterns", { example: "hand-disruption-compare" })).text);
  assert.ok(one.alternatives && one.deck_size);
  const bad = await client.callTool({ name: "get_patterns", arguments: { example: "nope" } });
  assert.ok(bad.isError && bad.content[0].text.includes("hand-disruption-compare"), bad.content[0].text);
});

test("draw_chain compares with the closest verified example: unchanged matches its numbers, a changed start lists exactly what differs", async () => {
  const args = JSON.parse(fs.readFileSync(path.join(__dirname, "docs", "examples", "hand-disruption-compare.json"), "utf8"));
  const same = JSON.parse((await call("draw_chain", args)).text);
  assert.strictEqual(same.modelled.closestExample.name, "hand-disruption-compare");
  assert.strictEqual(same.modelled.closestExample.baseline, "matches the verified numbers");
  assert.deepStrictEqual(Object.keys(same).slice(0, 2), ["verdict", "modelled"], "verdict and modelled come first");
  const changed = JSON.parse((await call("draw_chain", { ...args, deck_size: args.deck_size - 1 })).text);
  const c = changed.modelled.closestExample;
  assert.strictEqual(c.name, "hand-disruption-compare");
  assert.strictEqual(c.differenceCount, 1, JSON.stringify(c.differences));
  assert.ok(c.differences[0].startsWith("deck_size"), c.differences[0]);
  assert.ok(!c.baseline);
});

test("draw_chain verdict names the baseline line (hold / do nothing) and what the best line gains over it", async () => {
  const args = JSON.parse(fs.readFileSync(path.join(__dirname, "docs", "examples", "hand-disruption-compare.json"), "utf8"));
  args.alternatives[1].label = "HOLD: after Flip the Script";
  const v = JSON.parse((await call("draw_chain", args)).text).verdict;
  assert.strictEqual(v.baseline, "HOLD: after Flip the Script");
  assert.strictEqual(v.best, "Lillie now");
  assert.ok(Math.abs(v.gainOverBaselinePoints - 8.7) < 0.2, JSON.stringify(v));
});

test("check_only adds model checks: a goal nobody can reach, an unused hand card, an event naming an unknown card", async () => {
  const r = JSON.parse((await call("draw_chain", { deck_size: 10, hand: [{ card: "Idle" }], copies: [{ card: "B", count: 3 }], events: [{ label: "e", actions: [{ do: "reveal", count: 1 }, { do: "put", to: "hand" }] }, { label: "f", when: [{ card: "Ghost", atLeast: 1 }], actions: [{ do: "move", card: "Ghost", from: "hand", to: "discard" }] }], goals: [{ card: "Nowhere", atLeast: 1, zone: "hand" }], check_only: true })).text);
  const text = (r.modelChecks || []).join("\n");
  assert.ok(text.includes('Goal names "Nowhere"') && text.includes('Hand card "Idle"') && text.includes('"Ghost"'), text);
  const clean = JSON.parse((await call("draw_chain", { deck_size: 10, hand: [{ card: "A" }], copies: [{ card: "B", count: 3 }], events: [{ label: "d", actions: [{ do: "reveal", count: 1 }, { do: "put", to: "hand" }] }], goals: [{ card: "B", atLeast: 1, zone: "hand" }], check_only: true })).text);
  assert.ok((clean.modelChecks || []).every((m) => m.includes('Hand card "A"')), JSON.stringify(clean.modelChecks));
});

test("draw_chain extends: an example plus changed fields; its own numbers when unchanged, and the diff when one field changes", async () => {
  const same = JSON.parse((await call("draw_chain", { extends: "hand-disruption-compare" })).text);
  assert.strictEqual(same.modelled.closestExample.baseline, "matches the verified numbers");
  const args = JSON.parse(fs.readFileSync(path.join(__dirname, "docs", "examples", "hand-disruption-compare.json"), "utf8"));
  const moved = JSON.parse((await call("draw_chain", { extends: "hand-disruption-compare", deck_size: args.deck_size - 1 })).text);
  assert.deepStrictEqual(moved.modelled.closestExample.differences.map((d) => d.split(":")[0]), ["deck_size"]);
  const bad = await client.callTool({ name: "draw_chain", arguments: { extends: "nope" } });
  assert.ok(bad.isError && bad.content[0].text.includes("hand-disruption-compare"));
});

test("the patterns and the verified examples are resources, and every listed example file exists and runs as JSON", async () => {
  const listed = (await client.listResources()).resources.map((r) => r.uri);
  assert.ok(listed.includes("rotomi://patterns") && listed.includes("rotomi://examples"), listed.join(","));
  const patterns = await client.readResource({ uri: "rotomi://patterns" });
  assert.ok(patterns.contents[0].text.includes("win flag"));
  const index = JSON.parse((await client.readResource({ uri: "rotomi://examples" })).contents[0].text);
  assert.ok(index.length >= 4);
  for (const ex of index) {
    assert.ok(listed.includes(`rotomi://examples/${ex.name}`), ex.name);
    const body = JSON.parse((await client.readResource({ uri: `rotomi://examples/${ex.name}` })).contents[0].text);
    assert.ok(body.alternatives || body.events, ex.name);
    assert.ok(ex.verified && ex.verified.length > 0, `${ex.name} says what it gave when checked`);
  }
});
