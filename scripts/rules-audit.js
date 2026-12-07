#!/usr/bin/env node
// Which Standard cards might need a CardKnowledge entry?
//
//   npm run rules-audit                       full report
//   npm run rules-audit -- --only unverified  just the cards no replay contains yet
//   npm run rules-audit -- --only plain       the cards with nothing to add (no hidden card movement)
//   npm run rules-audit -- --category AttachesFromDiscard --offset 0 --limit 25
//   npm run rules-audit -- --refresh          fetch the card list again (once a year, after a rotation)
//   npm run rules-audit -- --force            re-read every fixture (they are cached per file; use after changing the parser)
//   npm run rules-audit -- --apply            put the cards marked "Add rule" into src/CardKnowledge.elm (--dry-run: show only)
//   npm run rules-audit -- --serve            interactive page at http://localhost:8765 (decisions save to the file below;
//                                             the Image button asks pokedata.ovh for ONE card per click, needs `npm run mcp:build`)
//   npm run rules-audit -- --html             write scratch/rules-audit.html (decisions stay in the browser; export them)
//
// The card list (every Standard card, unique by text) comes from limitlesstcg.com
// and is saved ONCE in card_data/limitless-standard.json. Every later run, and every
// batch, reads that file: the network is only used when the file is missing or with
// --refresh. The classification lives in src/RuleAudit.elm; this script only does
// network, disk and HTML parsing.
//
// Cards you have dealt with go into scripts/rules-audit-decisions.json as
// { "Card name|Move": "handled" | "rule-added" } (a Trainer or
// Energy has no "|Move") and drop out of later runs. The page also writes
// { "decision": "add-rule", "rule": "...", "note": "..." } for work still to do: those
// stay in the report.

const fs = require("fs");
const https = require("https");
const path = require("path");

const ROOT = path.resolve(__dirname, "..");
const DATA_FILE = path.join(ROOT, "card_data", "limitless-standard.json");
const DECISIONS_FILE = path.join(__dirname, "rules-audit-decisions.json");

// hand-made test replays (dummy_*, cond_*) are not real games: they never count as "seen in a fixture"
const SYNTHETIC_FIXTURE = /^(dummy|cond|test)_/;
const POSITIONS_FILE = path.join(ROOT, "card_data", "fixture-positions.json");
function readPositionCache() {
  try { return JSON.parse(fs.readFileSync(POSITIONS_FILE, "utf8")); } catch { return {}; }
}
function writePositionCache(cache, files) {
  const keep = {};
  for (const f of files) keep[f] = cache[f];   // drop entries of fixtures that no longer exist
  fs.mkdirSync(path.dirname(POSITIONS_FILE), { recursive: true });
  fs.writeFileSync(POSITIONS_FILE, JSON.stringify(keep));
}
const REPORT_FILE = path.join(ROOT, "scratch", "rules-audit.md");
const PAGE_TEMPLATE = path.join(__dirname, "rules-audit-page.html");
const PAGE_FILE = path.join(ROOT, "scratch", "rules-audit.html");
const PORT = Number(process.env.PORT ?? 8765);
const FIXTURES_DIR = path.join(ROOT, "replay_fixtures");
const SOURCE = "https://limitlesstcg.com/cards?q=format%3Astandard&unique=text&display=text&show=all";
const STALE_AFTER_DAYS = 330; // Standard rotates yearly

// --- HTML -> cards ---

const ENTITIES = { amp: "&", lt: "<", gt: ">", quot: '"', apos: "'", nbsp: " ", eacute: "é", Eacute: "É" };

function decode(text) {
  return text
    .replace(/&#x([0-9a-f]+);/gi, (_, h) => String.fromCodePoint(parseInt(h, 16)))
    .replace(/&#(\d+);/g, (_, d) => String.fromCodePoint(parseInt(d, 10)))
    .replace(/&([a-zA-Z]+);/g, (m, n) => ENTITIES[n] ?? m);
}

function plain(html) {
  return decode(
    html
      .replace(/<span class="reminder-text">[\s\S]*?<\/span>/g, "")
      .replace(/<br\s*\/?>/g, " ")
      .replace(/<[^>]+>/g, " ")
  )
    .replace(/\s+/g, " ")
    .trim();
}

function between(html, startPattern, endPattern) {
  const m = html.match(new RegExp(startPattern + "([\\s\\S]*?)" + endPattern));
  return m ? m[1] : "";
}

function parseCard(block) {
  const name = plain(between(block, '<span class="card-text-name">', "</span>"));
  const set = (block.match(/card-set-info">([A-Za-z0-9-]+) #([^<\s]+)/) ?? []).slice(1);
  const typeWords = plain(between(block, '<p class="card-text-type">', "</p>")).split(" - ").map((s) => s.trim()).filter(Boolean);
  const kind = typeWords[0] ?? "";
  const attacks = [...block.matchAll(/<div class="card-text-attack">([\s\S]*?)<\/div>/g)].map((m) => {
    const info = plain(between(m[1], '<p class="card-text-attack-info">', "</p>").replace(/<span class="ptcg-symbol">[\s\S]*?<\/span>/g, ""));
    return {
      name: info.replace(/\s*[\d]*[+×x-]?\s*$/, "").trim(),
      text: plain(between(m[1], '<p class="card-text-attack-effect">', "</p>")),
    };
  });
  const abilities = [...block.matchAll(/<div class="card-text-ability[^"]*">([\s\S]*?)<\/div>/g)].map((m) => ({
    name: plain(between(m[1], '<p class="card-text-ability-info">', "</p>")).replace(/^[^:]*:\s*/, ""),
    text: plain(between(m[1], '<p class="card-text-ability-effect">', "</p>")),
  }));
  // A Trainer's or Energy's rules are the card's text itself.
  let text = "";
  if (kind !== "Pokémon") {
    text = plain(
      block
        .replace(/<p class="card-text-title">[\s\S]*?<\/p>/, "")
        .replace(/<p class="card-text-type">[\s\S]*?<\/p>/, "")
        .replace(/<div class="card-set-info">[\s\S]*?<\/div>/, "")
    );
  }
  return { name, set: set[0] ?? "", number: set[1] ?? "", kind, subtype: typeWords.slice(1).join(" - "), abilities, attacks, text };
}

function parsePage(html) {
  const blocks = html.split('<div class="card">').slice(1);
  const cards = blocks.map(parseCard);
  const bad = cards.filter((c) => !c.name || !c.kind || !c.set);
  if (bad.length) throw new Error(`${bad.length} card(s) could not be parsed (first: ${JSON.stringify(bad[0]).slice(0, 200)}); the page layout may have changed`);
  return { cards, max: Number((html.match(/data-max="(\d+)"/) ?? [])[1] ?? 1) };
}

// --- fetching, once ---

function get(url) {
  return new Promise((resolve, reject) => {
    https
      .get(url, { headers: { "User-Agent": "rotomi-rules-audit (card text check)" } }, (res) => {
        if (res.statusCode !== 200) return reject(new Error(`${url} -> HTTP ${res.statusCode}`));
        let body = "";
        res.setEncoding("utf8");
        res.on("data", (d) => (body += d));
        res.on("end", () => resolve(body));
      })
      .on("error", reject);
  });
}

async function fetchAll() {
  const cards = [];
  let max = 1;
  for (let page = 1; page <= max; page++) {
    process.stderr.write(`Fetching page ${page}${max > 1 ? "/" + max : ""}…\n`);
    const parsed = parsePage(await get(`${SOURCE}&page=${page}`));
    if (page === 1) max = parsed.max;
    if (!parsed.cards.length) throw new Error(`page ${page} has no cards`);
    cards.push(...parsed.cards);
  }
  if (cards.length < 1500) throw new Error(`only ${cards.length} cards: refusing to save a partial list`);
  const data = { fetchedAt: new Date().toISOString(), sourceUrl: SOURCE, cards };
  fs.mkdirSync(path.dirname(DATA_FILE), { recursive: true });
  fs.writeFileSync(DATA_FILE, JSON.stringify(data));
  return data;
}

async function loadData(refresh) {
  if (!refresh && fs.existsSync(DATA_FILE)) return JSON.parse(fs.readFileSync(DATA_FILE, "utf8"));
  return fetchAll();
}

// --- main ---

// --apply: write the entries marked "Add rule" into src/CardKnowledge.elm (see rules-audit-apply.js).
function applyMarked(effects) {
  const list = Array.isArray(effects) ? effects : effects.effects;
  const targetNames = Array.isArray(effects) ? [] : effects.targets || [];
  const byKey = new Map(list.map((e) => [e.key, e]));
  const raw = readDecisions();
  const todo = [];
  const incomplete = [];
  for (const [key, v] of Object.entries(raw)) {
    if (!v || typeof v !== "object" || v.decision !== "add-rule") continue;
    const e = byKey.get(key);
    if (!e) incomplete.push(`${key}: no such card effect any more`);
    else if (!v.rule && !v.target) incomplete.push(`${key}: no rule or target picked`);
    else {
      // same default as the page: no target chosen means the one the text suggests (unless the pick is itself a target)
      // a target alone is complete: no rule entry then
      // the rule "Combo" is made of the parts ticked in the page (stored as "also")
      const parts = (v.also || []).filter((r) => r && !targetNames.includes(r));
      if (v.rule === "Combo" && parts.length < 2) { incomplete.push(`${key}: a Combo needs at least two rules`); continue; }
      const rule = v.rule === "Combo" ? `Combo [ ${parts.join(", ")} ]` : v.rule || "";
      const target = targetNames.includes(v.rule || "") ? "" : (v.target ?? (rule ? (e.suggested || []).find((r) => targetNames.includes(r)) : "") ?? "");
      todo.push({ key, e, rule, target, note: v.note || "" });
    }
  }
  const dryRun = process.argv.includes("--dry-run");
  if (todo.length === 0 && incomplete.length === 0) return console.log('Nothing to apply: no card is marked "Add rule".');
  let result;
  try {
    result = require("./rules-audit-apply.js").apply({ file: path.join(ROOT, "src", "CardKnowledge.elm"), todo, dryRun, targetNames });
  } catch (err) {
    console.error(err.message);
    process.exit(1);
  }
  for (const key of result.added) console.log(`${dryRun ? "would add" : "added"}   ${key}`);
  for (const k of result.skipped) console.log(`skipped  ${k.key}: ${k.why}`);
  for (const i of incomplete) console.log(`left     ${i}`);
  if (dryRun) return console.log("Dry run: nothing changed.");
  // an entry now exists (just added, or already there): the card counts as done
  for (const key of [...result.added, ...result.skipped.map((k) => k.key)]) raw[key] = { ...raw[key], decision: "rule-added" };
  const sorted = Object.fromEntries(Object.entries(raw).sort(([a], [b]) => a.localeCompare(b)));
  fs.writeFileSync(DECISIONS_FILE, JSON.stringify(sorted, null, 2) + "\n");
  if (result.added.length) console.log(`${result.added.length} added to src/CardKnowledge.elm (it compiles). Restart the page server and reload: those cards are now Covered.`);
}

function readDecisions() {
  return fs.existsSync(DECISIONS_FILE) ? JSON.parse(fs.readFileSync(DECISIONS_FILE, "utf8")) : {};
}

function pageHtml(effects) {
  const template = fs.readFileSync(PAGE_TEMPLATE, "utf8");
  // Inside a <script> tag: a "</" or "<!--" in a card text must not end it.
  const json = JSON.stringify(effects).replace(/</g, "\\u003c");
  return template.replace("/*DATA*/", () => json);
}

// A card picture on demand: ONE request to pokedata.ovh per click, through the same
// lookup the MCP tools use (mcp/cards.js, which keeps what it learned on disk, so a
// card is never asked for twice). Needs `npm run mcp:build` (the Elm card reader).
let cardLookup = null;
async function pictureFor(set, number, name) {
  if (!cardLookup) {
    const { createBridge } = require("../mcp/elm-bridge.js");
    const { createCards } = require("../mcp/cards.js");
    cardLookup = createCards(createBridge());
  }
  const entry = { id: `printing:${set}:${number}`, line: `1 ${name} ${set} ${number}`, key: `${set.toLowerCase()}|${number}` };
  const { cards, error } = await cardLookup.lookupPrintings([entry]);
  const card = cards[entry.id];
  if (card && card.image) return { url: card.image };
  return { error: error ?? `pokedata.ovh does not know ${set} ${number}` };
}

function serve(effects) {
  const http = require("http");
  http
    .createServer((req, res) => {
      if (req.url === "/decisions" && req.method === "GET") {
        res.writeHead(200, { "Content-Type": "application/json" });
        return res.end(JSON.stringify(readDecisions()));
      }
      if (req.url === "/decisions" && req.method === "POST") {
        let body = "";
        req.on("data", (d) => (body += d));
        req.on("end", () => {
          try {
            const parsed = JSON.parse(body);
            if (typeof parsed !== "object" || parsed === null || Array.isArray(parsed)) throw new Error("not an object");
            const sorted = Object.fromEntries(Object.entries(parsed).sort(([a], [b]) => a.localeCompare(b)));
            fs.writeFileSync(DECISIONS_FILE, JSON.stringify(sorted, null, 2) + "\n");
            res.writeHead(204).end();
          } catch (e) {
            res.writeHead(400).end(String(e.message));
          }
        });
        return;
      }
      if (req.url.startsWith("/image?")) {
        const q = new URL(req.url, "http://localhost").searchParams;
        const [set, number, name] = [q.get("set"), q.get("number"), q.get("name")];
        if (!/^[A-Za-z0-9-]+$/.test(set ?? "") || !/^[A-Za-z0-9-]+$/.test(number ?? "") || !name) return res.writeHead(400).end("set, number and name needed");
        pictureFor(set, number, name)
          .catch((e) => ({ error: e.message }))
          .then((answer) => {
            res.writeHead(200, { "Content-Type": "application/json" });
            res.end(JSON.stringify(answer));
          });
        return;
      }
      if (req.url === "/" || req.url.startsWith("/?")) {
        res.writeHead(200, { "Content-Type": "text/html; charset=utf-8" });
        return res.end(pageHtml(effects));
      }
      res.writeHead(404).end();
    })
    .listen(PORT, "127.0.0.1", () => console.log(`Interactive page: http://localhost:${PORT}  (Ctrl-C to stop; decisions save to ${path.relative(ROOT, DECISIONS_FILE)})`));
}

function option(name) {
  const i = process.argv.indexOf("--" + name);
  return i >= 0 ? process.argv[i + 1] : undefined;
}

async function main() {
  const refresh = process.argv.includes("--refresh");
  const data = await loadData(refresh);
  const ageDays = Math.floor((Date.now() - new Date(data.fetchedAt)) / 86400000);
  console.log(`Card list: ${data.cards.length} cards, fetched ${data.fetchedAt.slice(0, 10)} (${ageDays} days ago), from ${DATA_FILE}`);
  if (ageDays > STALE_AFTER_DAYS) {
    console.log("Standard rotates yearly: run `npm run rules-audit -- --refresh` after the new rotation.");
  }

  // A card marked "add-rule" is work still to do, so it stays in the report.
  const decisionsRaw = readDecisions();
  const decisions = Object.entries(decisionsRaw)
    .filter(([, v]) => (typeof v === "string" ? v : v.decision) !== "add-rule")
    .map(([k]) => k);
  // Fixture positions (where each action group sits, with its log text) are worked out by Elm and kept in
  // card_data/fixture-positions.json per fixture file (keyed by its content hash), so a start only parses
  // the fixtures that are new or changed. `--force` recomputes all of them (use it after changing the parser).
  const fixtureFiles = fs.existsSync(FIXTURES_DIR) ? fs.readdirSync(FIXTURES_DIR).filter((f) => f.endsWith(".txt") && !SYNTHETIC_FIXTURE.test(f)).sort() : [];
  const fixtureTexts = fixtureFiles.map((f) => fs.readFileSync(path.join(FIXTURES_DIR, f), "utf8"));
  const hashes = fixtureTexts.map((t) => require("crypto").createHash("sha1").update(t).digest("hex"));
  const cache = process.argv.includes("--force") ? {} : readPositionCache();
  const stale = fixtureFiles.map((f, i) => i).filter((i) => !(cache[fixtureFiles[i]] && cache[fixtureFiles[i]].hash === hashes[i]));
  const fixtures = stale.map((i) => fixtureTexts[i]);   // only these go to Elm
  console.log(`Fixtures: ${fixtureFiles.length} (${stale.length} to read${process.argv.includes("--force") ? ", --force" : ""}, ${fixtureFiles.length - stale.length} cached)`);

// For effects a fixture contains: the log lines where it happens (a few examples), so a rule can be
// judged against what the log really says. Lines run from the "X used Move." line to the next top-level line.
const LOG_EXAMPLES = 3;
function addLogLines(effects, files, positions) {
  const list = Array.isArray(effects) ? effects : effects.effects;
  const escRe = (t) => t.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
  for (const e of list) {
    e.log = [];
    e.seenIn = 0;   // recount with the card's own name (the Elm count matches "used Tackle" on any card)
    // Attacks and Abilities: "<card> used <move>". Trainers and Energy: played / attached, never "drew" or "discarded".
    // A Stadium's effect is used with an id-less line naming the one already in play ("X played Academy at Night.",
    // or "Risky Ruins was activated." for one that triggers by itself), not when it is placed
    // ("X played (id) Academy at Night to the Stadium spot.").
    const isStadium = e.source === "trainer" && (e.subtype || "").includes("Stadium");
    // Special Energy and Pokémon Tools: their effect shows as "(id) Boomerang Energy was activated."
    const isActivated = e.source === "energy" || (e.source === "trainer" && (e.subtype || "").includes("Tool"));
    const marker = e.source === "attack" || e.source === "ability"
      ? new RegExp(` ${escRe(e.name)} used ${escRe(e.move)}\\.?$`)
      : isActivated
        ? new RegExp(`\\) ${escRe(e.name)} was activated\\.?$`)
      : isStadium
        ? new RegExp(`( played ${escRe(e.name)}\\.?$|^${escRe(e.name)} was activated\\.?$)`)
        : new RegExp(`(played|attached) \\([^)]*\\) ${escRe(e.name)}\\b`);
    for (let i = 0; i < positions.length; i++) {
      const g = positions[i].find((p) => marker.test(p.raw.split(/\r?\n/)[0].trim()));
      if (!g) continue;
      e.seenIn++;
      if (e.log.length >= LOG_EXAMPLES) continue;
      const lines = g.text.split(/\r?\n/).map((l) => l.trimEnd());
      const url = `http://localhost:8000/?replay_url=${encodeURIComponent("http://localhost:8000/replay_fixtures/" + files[i])}&section=${g.section}&group=${g.group}`;
      e.log.push({ file: files[i], section: g.section, group: g.group, url, text: lines.slice(0, 14).join("\n") });
    }
  }
}

const { Elm } = require("./rules-audit-elm.js");
  const input = {
    cards: data.cards,
    decisions,
    fixtures,
    options: {
      category: option("category") ?? null,
      only: option("only") ?? null,
      offset: Number(option("offset") ?? 0),
      limit: Number(option("limit") ?? 0),
    },
  };
  const app = Elm.RuleAuditMain.init({ flags: input });
  app.ports.done.subscribe(({ report, effects, positions }) => {
    stale.forEach((idx, k) => { cache[fixtureFiles[idx]] = { hash: hashes[idx], positions: positions[k] }; });
    if (stale.length) writePositionCache(cache, fixtureFiles);
    addLogLines(effects, fixtureFiles, fixtureFiles.map((f) => cache[f].positions));
    if (process.argv.includes("--apply")) return applyMarked(effects);
    if (process.argv.includes("--serve")) return serve(effects);
    if (process.argv.includes("--html")) {
      fs.mkdirSync(path.dirname(PAGE_FILE), { recursive: true });
      fs.writeFileSync(PAGE_FILE, pageHtml(effects));
      console.log(`Wrote ${path.relative(ROOT, PAGE_FILE)} (open it in a browser; decisions stay in the browser until you export them)`);
      return;
    }
    fs.mkdirSync(path.dirname(REPORT_FILE), { recursive: true });
    fs.writeFileSync(REPORT_FILE, report);
    console.log(report);
    console.log(`(also saved to ${path.relative(ROOT, REPORT_FILE)})`);
  });
}

main().catch((e) => {
  console.error("rules-audit failed:", e.message);
  process.exit(1);
});
