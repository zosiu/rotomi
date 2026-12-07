#!/usr/bin/env node
"use strict";
// Infer same-name choices for fixtures from card-count evidence.
//   node scripts/solve-choices.js <fixture.txt>...      report only
//   node scripts/solve-choices.js --all [dir]           every fixture
//   add --write to save evidence-backed choices into <name>.choices
// Choices only get written when they strictly improve the replay (further, or fewer
// warnings). Ties stay open and are listed.

const fs = require("fs");
const path = require("path");
const { solve, attackUsesOf, attackCorpus } = require("./solve-choices-lib.js");
const { Elm } = require("./card-count-check-elm.js");

const args = process.argv.slice(2);
const write = args.includes("--write");
let files = args.filter((a) => !a.startsWith("--"));
if (args.includes("--all")) {
  const dir = files[0] ?? "replay_fixtures";
  files = fs.readdirSync(dir).filter((f) => f.endsWith(".txt")).sort().map((f) => path.join(dir, f));
}
if (files.length === 0) {
  console.error("Usage: node scripts/solve-choices.js <fixture.txt>... | --all [dir] [--write]");
  process.exit(1);
}

// Attack uses of every fixture as they stand (saved choices applied): the corpus the
// Energy check compares against. Always built from the whole directory, not only the
// files asked for.
function runOnce(file) {
  const sidecar = file.replace(/\.txt$/, ".choices");
  const choices = fs.existsSync(sidecar) ? fs.readFileSync(sidecar, "utf8").trim().replace(/^choices=/, "") : "";
  return new Promise((resolve) => {
    const app = Elm.CardCountCheck.init({ flags: { name: path.basename(file), content: fs.readFileSync(file, "utf8"), replayUrl: "", choices } });
    app.ports.done.subscribe(resolve);
  });
}

(async () => {
  const corpusDir = "replay_fixtures";
  const games = new Map();
  if (!args.includes("--no-energy") && fs.existsSync(corpusDir)) {
    for (const f of fs.readdirSync(corpusDir).filter((x) => x.endsWith(".txt"))) {
      games.set(f, attackUsesOf((await runOnce(path.join(corpusDir, f))).warnings));
    }
  }
  const corpus = attackCorpus(games);
  let totalDetermined = 0;
  let totalOpen = 0;
  for (const file of files) {
    const sidecar = file.replace(/\.txt$/, ".choices");
    const choices = fs.existsSync(sidecar) ? fs.readFileSync(sidecar, "utf8").trim() : "";
    const r = await solve({ name: path.basename(file), content: fs.readFileSync(file, "utf8"), choices, extra: corpus(path.basename(file)) });
    if (r.determined.length === 0 && r.undecided.length === 0) continue;
    totalDetermined += r.determined.length;
    totalOpen += r.undecided.length;
    console.log(`${path.basename(file)}: reached ${r.reachedBefore}→${r.reachedAfter}/${r.groups}, problems ${r.problemsBefore}→${r.problemsAfter}`);
    for (const d of r.determined) console.log(`  ✓ ${d.key} = #${d.instance} (evidence)`);
    for (const u of r.undecided) console.log(`  ? ${u.text}`);
    if (write && r.determined.length) fs.writeFileSync(sidecar, "choices=" + r.choices + "\n");
  }
  console.log(`\n${totalDetermined} determined by evidence${write ? " (written)" : ""}, ${totalOpen} still open (evidence cannot tell)`);
})();
