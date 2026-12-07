#!/usr/bin/env node
// Checks the cards of the replay fixtures against the card API (pokedata.ovh), the
// same way the app looks them up (see src/CardSource.elm): every card id has to be
// found, with the name the log gives it, and alternate prints need their own
// picture. Also reports the regulation marks of the cards in each fixture, so
// problems with out-of-rotation cards can be told from the rest.
//
// Needs the network. The checks that do not (every fixture parses) are
// `npm run validate-fixtures`; the card count replay is `npm run card-count-check`.
const fs = require("fs");
const os = require("os");
const path = require("path");
const { Elm } = require("./validate-fixtures-elm.js");

const dir = process.argv[2] ?? "replay_fixtures";

// Regulation marks legal in Standard right now. Anything else is reported as
// "out of Standard": those cards matter less. Change when a rotation happens.
const STANDARD_MARKS = new Set(["H", "I", "J"]);

const ENDPOINT = "https://pokedata.ovh/decklist/";
const BATCH = 120;

let files;
try {
  files = fs.readdirSync(dir).filter((f) => f.endsWith(".txt")).sort();
} catch {
  console.error(`Cannot read directory: ${dir}`);
  process.exit(1);
}

if (files.length === 0) {
  console.error(`No .txt files found in ${dir}`);
  process.exit(1);
}

const fileData = files.map((f) => ({
  name: f,
  content: fs.readFileSync(path.join(dir, f), "utf8"),
}));

// --- The same lookups as src/CardSource.elm ---

// PTCG Live's alternate ids (svalt_113 ...) -> the set code and number the API knows
// them by, and log set ids -> real set codes (sv8-5 -> PRE). Read from the generated
// src/CardIdAliases.elm so there is one table.
function loadTables() {
  const text = fs.readFileSync(path.join(__dirname, "..", "src", "CardIdAliases.elm"), "utf8");
  const aliases = new Map();
  for (const m of text.matchAll(/\( "([^"]+)", \( "([^"]+)", "([^"]+)" \) \)/g)) {
    aliases.set(m[1], [m[2], m[3]]);
  }
  const setCodes = new Map();
  for (const m of text.matchAll(/^\s+[\[,] \( "([^"]+)", "([^"]+)" \)/gm)) {
    setCodes.set(m[1], m[2]);
  }
  return { aliases, setCodes };
}
const { aliases: ALIASES, setCodes: SET_CODES } = loadTables();

// "sv8-5_71_sph" -> ["sv8-5", "71"]
function splitId(id) {
  const parts = id.split("_");
  return parts.length >= 2 && parts[0] && parts[1] ? [parts[0], parts[1]] : null;
}

function lookupFor(id) {
  const parts = splitId(id);
  if (!parts) return null;
  const [setCode, number] = parts;
  const alias = ALIASES.get(`${setCode}_${number}`);
  const [logSet, num] = alias ?? [setCode, number];
  const set = SET_CODES.get(logSet) ?? logSet;
  return { key: `${set.toLowerCase()}|${num}`, line: `1 X ${set} ${num}`, viaTable: Boolean(alias) };
}

// PTCG Live's alternate prints: the image server keeps their picture under the id
// itself (mirrors CardSource.exactImageSets).
const EXACT_IMAGE_SETS = ["svalt", "smalt", "swshalt", "mealt", "bwalt", "xyalt", "ec", "swsh12a"];

async function imageSize(url) {
  const res = await fetch(url, { method: "HEAD" });
  return res.ok ? Number(res.headers.get("content-length") ?? -1) : -1;
}

// The alternate prints whose own picture is missing (the image server answers an
// unknown address with one generic card back, so a size equal to that is a miss).
async function missingExactImages(refs) {
  const placeholder = await imageSize("https://images.pokedata.ovh/en/zz-none/1");
  const alts = refs.filter((r) => EXACT_IMAGE_SETS.includes(r.id.split("_")[0]));
  const out = [];
  for (const r of alts) {
    const [setCode, number] = splitId(r.id);
    const size = await imageSize(`https://images.pokedata.ovh/en/${setCode}/${number}`);
    if (size <= 0 || size === placeholder) out.push(r);
  }
  return { checked: alts.length, missing: out };
}

const ENERGY_NUMBERS = {
  "Grass Energy": 1, "Fire Energy": 2, "Water Energy": 3, "Lightning Energy": 4,
  "Psychic Energy": 5, "Fighting Energy": 6, "Darkness Energy": 7, "Metal Energy": 8,
};

function energyLookup(name) {
  const n = ENERGY_NUMBERS[name.replace(/^Basic\s+/i, "")];
  return n ? { key: `sve|${n}`, line: `1 X SVE ${n}` } : null;
}

const TYPE_WORDS = { G: "Grass", R: "Fire", W: "Water", L: "Lightning", P: "Psychic", F: "Fighting", D: "Darkness", M: "Metal", C: "Colorless", N: "Dragon", Y: "Fairy" };

// "Basic {R} Energy" -> "Basic Fire Energy"
function cleanName(name) {
  return name.replace(/\{([A-Z])\}/g, (_, t) => TYPE_WORDS[t] ?? t).replace(/[{}]/g, "");
}

// --- Name comparison ---

// Two known benign differences that should not be flagged as errors:
//
//  1. Energy cards: replay text has "Basic Grass Energy" but the API may return
//     just "Grass Energy" (no "Basic" prefix).
//
//  2. Some cards have flavor text in parentheses in the API name, e.g.
//     "Boss's Orders (Giovanni)", while the parsed name is "Boss's Orders".
//
function namesMatch(apiName, parsedName) {
  const norm = (s) => s.trim().toLowerCase();

  if (norm(apiName) === norm(parsedName)) return true;

  const parsedWithoutBasic = parsedName.replace(/^Basic\s+/i, "");
  if (norm(apiName) === norm(parsedWithoutBasic)) return true;

  // The name parsed from a log line can run on into the next word ("Makuhita
  // Opponent" for "(me1_72) Makuhita Opponent's …").
  if (norm(parsedName).startsWith(norm(apiName) + " ")) return true;

  const apiWithoutFlavor = apiName.replace(/\s*\([^)]*\)\s*$/, "");
  if (norm(apiWithoutFlavor) === norm(parsedName)) return true;
  if (norm(apiWithoutFlavor) === norm(parsedWithoutBasic)) return true;

  return false;
}

// --- Asking the API ---

async function ask(lines) {
  const body = new URLSearchParams({ decklist: lines.join("\n"), lang: "en" });
  const res = await fetch(ENDPOINT, { method: "POST", body });
  if (!res.ok) throw new Error(`HTTP ${res.status}`);
  const json = await res.json();
  const groups = Array.isArray(json.cards) ? {} : json.cards;
  const cards = [];
  for (const [group, list] of Object.entries(groups)) {
    if (group === "error" || !Array.isArray(list)) continue;
    for (const c of list) cards.push({ ...c, category: group, name: cleanName(c.name), key: `${c.set.toLowerCase()}|${c["#"]}` });
  }
  return cards;
}

async function askAll(lines) {
  const unique = [...new Set(lines)];
  const cards = [];
  for (let i = 0; i < unique.length; i += BATCH) cards.push(...(await ask(unique.slice(i, i + BATCH))));
  return cards;
}

// Resolve every card ref the way the app does: by the (translated) id; then, for
// what is left, a basic Energy by type; then anything else by name alone.
async function resolveAll(refs) {
  const found = new Map(); // id -> { card, how }
  const looked = refs.map((r) => ({ ...r, lookup: lookupFor(r.id) }));

  const first = await askAll(looked.filter((r) => r.lookup).map((r) => r.lookup.line));
  const byKey = new Map(first.map((c) => [c.key, c]));
  for (const r of looked) {
    const card = r.lookup && byKey.get(r.lookup.key);
    if (card) found.set(r.id, { card, how: r.lookup.viaTable ? "table" : "direct" });
  }

  const left = looked.filter((r) => !found.has(r.id));
  const fallbackLine = (r) => (energyLookup(r.name) ?? { line: `1 ${r.name}` }).line;
  const second = await askAll(left.map(fallbackLine));
  const secondByKey = new Map(second.map((c) => [c.key, c]));
  const nameKey = (n) => n.toLowerCase().replace(/[^a-z0-9]/g, "");
  const secondByName = new Map(second.map((c) => [nameKey(c.name), c]));
  for (const r of left) {
    const e = energyLookup(r.name);
    const card = e ? secondByKey.get(e.key) : secondByName.get(nameKey(r.name));
    if (card) found.set(r.id, { card, how: e ? "energy by type" : "by name only" });
  }
  return found;
}

// --- Which trainers/Energy are still in Standard ---

// A Pokémon's regulation mark is that of the printing in the log. A Trainer or
// Special Energy is the same card in every printing, and is legal as long as ANY
// printing is, so its mark is looked up by NAME among the cards of the sets still
// in Standard (name -> latest mark). The API cannot search by name for "the most
// recent printing" (it answers with some printing, often an old one), so we list
// every card of the Standard sets once and keep the result for a week.

const STANDARD_INDEX_CACHE = path.join(os.tmpdir(), "rotomi-standard-index.json");
const MARK_ORDER = ["D", "E", "F", "G", "H", "I", "J"]; // later in the list = newer

async function buildStandardIndex() {
  // Every set code we know of; keep those with a card in a Standard mark.
  const codes = [...new Set(SET_CODES.values())];
  const probe = await askAll([1, 2, 3].flatMap((n) => codes.map((c) => `1 X ${c} ${n}`)));
  const standardSets = [...new Set(probe.filter((c) => STANDARD_MARKS.has(c.regulation)).map((c) => c.set))];
  const index = {};
  const lists = await Promise.all(
    standardSets.map((set) => ask(Array.from({ length: 400 }, (_, i) => `1 X ${set} ${i + 1}`)))
  );
  for (const card of lists.flat()) {
    if (!STANDARD_MARKS.has(card.regulation)) continue;
    const key = card.name.toLowerCase();
    const best = index[key];
    if (!best || MARK_ORDER.indexOf(card.regulation) > MARK_ORDER.indexOf(best)) index[key] = card.regulation;
  }
  return { sets: standardSets, names: index, built: Date.now() };
}

async function standardIndex() {
  const refresh = process.argv.includes("--refresh-standard");
  try {
    const cached = JSON.parse(fs.readFileSync(STANDARD_INDEX_CACHE, "utf8"));
    const fresh = Date.now() - cached.built < 7 * 24 * 3600 * 1000;
    const sameMarks = cached.marks === [...STANDARD_MARKS].join("");
    if (!refresh && fresh && sameMarks) return cached;
  } catch {}
  console.log("Listing the Standard sets (once a week, or with --refresh-standard)…");
  const built = { ...(await buildStandardIndex()), marks: [...STANDARD_MARKS].join("") };
  fs.writeFileSync(STANDARD_INDEX_CACHE, JSON.stringify(built));
  return built;
}

// --- Reports ---

// The mark that counts for a card: exact for a Pokémon; for a Trainer or Special
// Energy the newest mark of any printing in Standard, else the logged printing's.
function effectiveMark(card, index) {
  if (card.category === "Pokémon") return card.regulation ?? "?";
  const latest = index.names[card.name.toLowerCase()];
  return latest ?? card.regulation ?? "?";
}

function regulationReport(fixtures, found, names, index) {
  console.log(
    "\nRegulation marks (distinct cards per fixture; Standard = " + [...STANDARD_MARKS].join(", ") +
      "; Pokémon by their exact printing, Trainers and Special Energy by their newest printing in Standard; basic Energy never counts as out of Standard):"
  );
  const corpus = new Map();
  const corpusOut = new Map();
  for (const { name, ids } of fixtures) {
    const marks = new Map();
    const out = [];
    for (const id of ids) {
      const hit = found.get(id);
      if (!hit) continue;
      const mark = effectiveMark(hit.card, index);
      marks.set(mark, (marks.get(mark) ?? 0) + 1);
      corpus.set(mark, (corpus.get(mark) ?? 0) + 1);
      // Basic Energy never rotates.
      const neverRotates = (hit.card.subtypes ?? []).includes("Basic Energy");
      if (!STANDARD_MARKS.has(mark) && !neverRotates) {
        out.push(`${names.get(id) ?? hit.card.name} [${mark}]`);
        corpusOut.set(id, `${names.get(id) ?? hit.card.name} [${mark}]`);
      }
    }
    const summary = [...marks.entries()].sort().map(([m, n]) => `${m}:${n}`).join(" ");
    console.log(`  ${name}  ${summary}${out.length ? `  | out of Standard: ${out.length}` : ""}`);
    if (out.length) console.log(`      ${out.join(", ")}`);
  }
  const total = [...corpus.entries()].sort().map(([m, n]) => `${m}:${n}`).join(" ");
  console.log(`  ALL FIXTURES (card slots counted per fixture)  ${total}`);
  const distinctNames = [...new Set([...corpusOut.values()])].sort();
  console.log(`  ${distinctNames.length} distinct card(s) out of Standard across the corpus: ${distinctNames.join(", ")}`);
}

// --- Main ---

const app = Elm.ValidateFixtures.init({ flags: fileData });

async function validate({ cardRefs }) {
  if (cardRefs.length === 0) {
    console.log("No card ids found in the fixtures.");
    process.exit(0);
    return;
  }

  console.log(`\nChecking ${cardRefs.length} unique card ID(s) against the card API…`);

  let found;
  try {
    found = await resolveAll(cardRefs);
  } catch (e) {
    console.log(`Card API not reachable: ${e.message}`);
    process.exit(1);
  }

  const names = new Map(cardRefs.map((r) => [r.id, r.name]));
  const unresolved = cardRefs.filter((r) => !found.has(r.id));
  const mismatched = cardRefs.filter((r) => {
    const hit = found.get(r.id);
    return hit && (hit.how === "direct" || hit.how === "table") && !namesMatch(hit.card.name, r.name);
  });
  const viaFallback = cardRefs.filter((r) => ["energy by type", "by name only"].includes(found.get(r.id)?.how));
  const viaTable = cardRefs.filter((r) => found.get(r.id)?.how === "table");

  const direct = cardRefs.length - unresolved.length - viaFallback.length - viaTable.length;
  console.log(`  ${direct} found by id, ${viaTable.length} through the alias table, ${viaFallback.length} by fallback, ${unresolved.length} not found`);

  if (viaFallback.length > 0) {
    console.log(`\n${viaFallback.length} card ID(s) placed by fallback (add to the alias table if the card has a known set):`);
    viaFallback.forEach((r) => console.log(`  ${r.id}  ${r.name}  (${found.get(r.id).how})`));
  }
  if (mismatched.length > 0) {
    console.log(`\n${mismatched.length} card ID(s) whose name differs from the API's:`);
    mismatched.forEach((r) => console.log(`  ${r.id}  parsed "${r.name}" vs API "${found.get(r.id).card.name}"`));
  }
  if (unresolved.length > 0) {
    console.log(`\n${unresolved.length} card ID(s) not found at all:`);
    unresolved.forEach((r) => console.log(`  ${r.id}  ${r.name}`));
  }

  const exact = await missingExactImages(cardRefs);
  console.log(`  ${exact.checked} alternate print(s) shown by their own picture, ${exact.missing.length} without one`);
  if (exact.missing.length > 0) {
    console.log(`\n${exact.missing.length} alternate print(s) with no picture under their own id:`);
    exact.missing.forEach((r) => console.log(`  ${r.id}  ${r.name}`));
  }

  // Which cards each fixture contains, for the regulation report.
  const fixtures = fileData.map(({ name, content }) => ({
    name,
    ids: [...new Set([...content.matchAll(/\(([A-Za-z0-9-]+_\d+(?:_[a-z]+)?)\)/g)].map((m) => m[1]))],
  }));
  const index = await standardIndex();
  regulationReport(fixtures, found, names, index);

  const bad = unresolved.length + mismatched.length + exact.missing.length;
  if (bad === 0) console.log(`\nAll ${cardRefs.length} card ID(s) verified ✓`);
  process.exit(bad === 0 ? 0 : 1);
}

app.ports.done.subscribe((result) => {
  validate(result).catch((e) => {
    console.log(`Card API not reachable: ${e.message}`);
    process.exit(1);
  });
});
