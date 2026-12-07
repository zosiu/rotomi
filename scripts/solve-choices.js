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
const { runCheck, savedChoices, writeChoices, parseChoices, fixtureFiles } = require("./fixtures-lib.js");

const args = process.argv.slice(2);
const write = args.includes("--write");
let files = args.filter((a) => !a.startsWith("--"));
if (args.includes("--all")) {
  files = fixtureFiles(files[0]);
}
if (files.length === 0) {
  console.error("Usage: node scripts/solve-choices.js <fixture.txt>... | --all [dir] [--write]");
  process.exit(1);
}

(async () => {
  // Attack uses of every fixture as it stands (saved choices applied): what the Energy
  // check compares against. Always the whole directory, not only the files asked for.
  const games = new Map();
  if (!args.includes("--no-energy")) {
    for (const f of fixtureFiles()) {
      const result = await runCheck({ name: path.basename(f), content: fs.readFileSync(f, "utf8"), choices: savedChoices(f) });
      games.set(path.basename(f), attackUsesOf(result));
    }
  }
  const corpus = attackCorpus(games);
  let totalDetermined = 0;
  let totalOpen = 0;
  for (const file of files) {
    const choices = savedChoices(file);
    const r = await solve({ name: path.basename(file), content: fs.readFileSync(file, "utf8"), choices, extra: corpus(path.basename(file)) });
    if (r.determined.length === 0 && r.undecided.length === 0) continue;
    totalDetermined += r.determined.length;
    totalOpen += r.undecided.length;
    console.log(`${path.basename(file)}: reached ${r.reachedBefore}→${r.reachedAfter}/${r.groups}, problems ${r.problemsBefore}→${r.problemsAfter}`);
    for (const d of r.determined) console.log(`  ✓ ${d.key} = #${d.instance} (evidence)`);
    for (const u of r.undecided) console.log(`  ? ${u.text}`);
    if (write && r.determined.length) writeChoices(file, parseChoices(r.choices));
  }
  console.log(`\n${totalDetermined} determined by evidence${write ? " (written)" : ""}, ${totalOpen} still open (evidence cannot tell)`);
})();
