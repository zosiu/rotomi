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

const fs = require("fs");

const args = process.argv.slice(2);
const merge = args.includes("--merge");
const [fixture, source] = args.filter((a) => a !== "--merge");

if (!fixture || !source || !fixture.endsWith(".txt")) {
  console.error("Usage: node scripts/save-choices.js <fixture.txt> <app-url | choices-string> [--merge]");
  process.exit(1);
}

function parse(text) {
  const entries = new Map();
  for (const part of text.split(",")) {
    const m = part.trim().match(/^(\d+\.\d+\.\d+\.\d+):(\d+)$/);
    if (m) entries.set(m[1], Number(m[2]));
  }
  return entries;
}

let raw = source;
if (/^https?:\/\//.test(source) || source.includes("?")) {
  const query = source.slice(source.indexOf("?"));
  raw = new URLSearchParams(query).get("choices") ?? "";
}
raw = raw.replace(/^choices=/, "");

const sidecar = fixture.replace(/\.txt$/, ".choices");
const next = parse(raw);
if (merge && fs.existsSync(sidecar)) {
  for (const [k, v] of parse(fs.readFileSync(sidecar, "utf8").trim().replace(/^choices=/, ""))) {
    if (!next.has(k)) next.set(k, v);
  }
}

if (next.size === 0) {
  console.error("No choices found in: " + source);
  process.exit(1);
}

const sorted = [...next.entries()].sort(([a], [b]) => a.localeCompare(b, undefined, { numeric: true }));
fs.writeFileSync(sidecar, "choices=" + sorted.map(([k, v]) => `${k}:${v}`).join(",") + "\n");
console.log(`Saved ${sorted.length} choice(s) to ${sidecar}`);
