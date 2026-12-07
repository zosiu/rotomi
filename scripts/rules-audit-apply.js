// Puts the entries marked "Add rule" in the rules audit into src/CardKnowledge.elm: a rule goes into
// `entries`, a target (CountersOnActive, ...: a convenience, see CardKnowledge.Target) into `targetEntries`.
//
//   npm run rules-audit -- --apply            add them, check the file still compiles, mark them "rule-added"
//   npm run rules-audit -- --apply --dry-run  show what would be added, change nothing
//
// Only text work happens here (no card logic): it builds the same entry text as the page's "Copy entry"
// (keep `entryText` in step with `stubOf` in rules-audit-page.html), inserts it alphabetically by name,
// and restores the file if `elm make` rejects the result.

const fs = require("fs");
const path = require("path");
const { execFileSync } = require("child_process");

const quote = (s) => '"' + s.replace(/\\/g, "\\\\").replace(/"/g, '\\"') + '"';

function appearsAs(e) {
  if (e.source === "trainer") return (e.subtype.includes("Tool") ? "Activated " : "PlayedTrainer ") + quote(e.name);
  if (e.source === "energy") return "Activated " + quote(e.name);
  return `UsedMove { pokemon = ${quote(e.name)}, move = ${quote(e.move)} }`;
}

function entryText(e, rule, note, first, isTarget = false) {
  return [
    `    ${first ? "[" : ","} { name = ${quote(e.name)}`,
    `      , appearsAs = ${appearsAs(e)}`,
    `      , ${isTarget ? "target" : "rule"} = ${rule}`,
    `      , note = ${quote(note || e.text)}`,
    `      }`,
  ].join("\n");
}

// The line range [start, end) of the entries inside the list that begins after `header`.
function listBounds(lines, header) {
  const start = lines.findIndex((l) => l.startsWith(header)) + 1;
  if (start === 0) throw new Error(`could not find \`${header}\` in CardKnowledge.elm`);
  let end = start;
  while (end < lines.length && lines[end] !== "    ]") end++;
  if (end === lines.length) throw new Error(`could not find the end of the ${header.replace(" =", "")} list`);
  return { start, end };
}

// Returns { added: [keys], skipped: [{ key, why }], source: new file text }.
// `targetNames`: the rule names that are targets (they go into `targetEntries`).
function applyToSource(source, todo, targetNames = []) {
  const lines = source.split("\n");
  const added = [];
  const skipped = [];
  // a decision may carry a rule and a nice-to-have target: each becomes its own entry
  const items = todo.flatMap((t) => [t.rule, t.target].filter(Boolean).map((rule) => ({ ...t, rule })));
  for (const { key, e, rule, note } of items) {
    const isTarget = targetNames.includes(rule);
    const { start, end: end0 } = listBounds(lines, isTarget ? "targetEntries =" : "entries =");
    let end = end0;
    const body = lines.slice(start, end).join("\n");
    if (body.includes(`appearsAs = ${appearsAs(e)}`) && body.includes(`${isTarget ? "target" : "rule"} = ${rule}`)) {
      skipped.push({ key, why: "an entry with this rule already exists" });
      continue;
    }
    // first entry whose name sorts after this one (the list is kept in Elm's own String order, which the CardKnowledge test checks: plain code-unit comparison, so "N's PP Up" comes before "N's Plan")
    let at = end;
    for (let i = start; i < end; i++) {
      const m = lines[i].match(/^    [\[,] \{ name = "((?:[^"\\]|\\.)*)"$/);
      if (m && m[1] > e.name) { at = i; break; }
    }
    const first = at === start;
    const block = entryText(e, rule, note, first, isTarget).split("\n");
    if (first) lines[start] = lines[start].replace(/^    \[/, "    ,");   // the old first entry is no longer first
    lines.splice(at, 0, ...block);
    added.push(key);
  }
  return { added, skipped, source: lines.join("\n") };
}

// todo: [{ key, e (the effect), rule, note }]. Returns what happened; writes the file unless dryRun.
function apply({ file, todo, dryRun, targetNames = [] }) {
  const original = fs.readFileSync(file, "utf8");
  const result = applyToSource(original, todo, targetNames);
  if (dryRun || result.added.length === 0) return { ...result, written: false };
  fs.writeFileSync(file, result.source);
  try {
    const root = path.resolve(path.dirname(file), "..");
    // plain `elm`, the same one the npm scripts use (`npx elm` can fetch another version)
    execFileSync("elm", ["make", "src/CardKnowledge.elm", "--output=/dev/null"], { cwd: root, stdio: "pipe" });
  } catch (err) {
    fs.writeFileSync(file, original);
    const out = (err.stderr || err.stdout || "").toString();
    throw new Error("CardKnowledge.elm does not compile with these entries; the file was restored.\n" + out);
  }
  return { ...result, written: true };
}

module.exports = { apply, applyToSource, entryText };
