"use strict";
// Shared by the fixture scripts: run the card-count worker on a log, read and write the
// saved same-name choices (replay_fixtures/<name>.choices).

const fs = require("fs");
const path = require("path");
const { Elm } = require("./card-count-check-elm.js");

// Resolves the worker's answer: { output, ok, reached, groups, warnings, choices, attacks }.
function runCheck({ name, content, choices = "", replayUrl = "" }) {
  return new Promise((resolve) => {
    const app = Elm.CardCountCheck.init({ flags: { name, content, replayUrl, choices } });
    app.ports.done.subscribe(resolve);
  });
}

const sidecarOf = (file) => file.replace(/\.txt$/, ".choices");

// The saved choices as the bare "section.group.line.role:instance,..." string ("" if none).
function savedChoices(file) {
  const sidecar = sidecarOf(file);
  return sidecar !== file && fs.existsSync(sidecar) ? fs.readFileSync(sidecar, "utf8").trim().replace(/^choices=/, "") : "";
}

function parseChoices(text) {
  const map = new Map();
  for (const part of (text || "").replace(/^choices=/, "").split(",")) {
    const m = part.trim().match(/^(\d+\.\d+\.\d+\.\d+):(\d+)$/);
    if (m) map.set(m[1], Number(m[2]));
  }
  return map;
}

const encodeChoices = (map) =>
  [...map.entries()]
    .sort(([a], [b]) => a.localeCompare(b, undefined, { numeric: true }))
    .map(([k, v]) => `${k}:${v}`)
    .join(",");

function writeChoices(file, map) {
  fs.writeFileSync(sidecarOf(file), "choices=" + encodeChoices(map) + "\n");
}

function fixtureFiles(dir = "replay_fixtures") {
  return fs.existsSync(dir) ? fs.readdirSync(dir).filter((f) => f.endsWith(".txt")).sort().map((f) => path.join(dir, f)) : [];
}

module.exports = { runCheck, sidecarOf, savedChoices, parseChoices, encodeChoices, writeChoices, fixtureFiles };
