#!/usr/bin/env node
"use strict";
// Save the same-name Pokémon choices you made in the app next to a fixture, so
// the app and the card-count check use them from then on.
//
//   node scripts/save-choices.js <fixture.txt> <app-url | choices-string>
//
// Examples:
//   node scripts/save-choices.js replay_fixtures/seasac_lc_001.txt \
//     "http://localhost:8000/?replay_url=...&choices=5.10.1.0%3A7"
//   node scripts/save-choices.js replay_fixtures/seasac_lc_001.txt 5.10.1.0:7
//
// Writes replay_fixtures/<name>.choices (a single "choices=..." line). Entries are
// "section.group.line.role:instance". Pass --merge to add to what is already saved
// (new entries win); by default the file is replaced.

const { parseChoices, writeChoices, savedChoices, sidecarOf } = require("./fixtures-lib.js");

const args = process.argv.slice(2);
const merge = args.includes("--merge");
const [fixture, source] = args.filter((a) => a !== "--merge");

if (!fixture || !source || !fixture.endsWith(".txt")) {
  console.error("Usage: node scripts/save-choices.js <fixture.txt> <app-url | choices-string> [--merge]");
  process.exit(1);
}

let raw = source;
if (/^https?:\/\//.test(source) || source.includes("?")) {
  const query = source.slice(source.indexOf("?"));
  raw = new URLSearchParams(query).get("choices") ?? "";
}
raw = raw.replace(/^choices=/, "");

const next = parseChoices(raw);
if (merge) {
  for (const [k, v] of parseChoices(savedChoices(fixture))) {
    if (!next.has(k)) next.set(k, v);
  }
}

if (next.size === 0) {
  console.error("No choices found in: " + source);
  process.exit(1);
}

writeChoices(fixture, next);
console.log(`Saved ${next.size} choice(s) to ${sidecarOf(fixture)}`);
