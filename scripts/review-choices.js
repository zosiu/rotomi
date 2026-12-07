#!/usr/bin/env node
"use strict";
// Go through the open same-name questions one at a time, and save each answer as you go.
//
//   node scripts/review-choices.js [fixture.txt ...] [--kind attachment,evolution,...]
//
// Order: attachment first, then Energy moves, evolution, position, damage (--kind picks
// and orders). For each question it shows the log step, the candidates (slot, number of
// cards attached) and the viewer link for that step. Answer with
//   1, 2, ...  choose that candidate     k  keep the current guess (and save it)
//   Enter / s  skip for now              u  undo the last save
//   q          quit
// Saved to replay_fixtures/<name>.choices after every answer. Start the viewer
// (elm-live, port 8000) to follow the links.

const fs = require("fs");
const path = require("path");
const readline = require("readline");
const { run, openPoints, parseChoices, encode } = require("./solve-choices-lib.js");
const { createBridge } = require("../mcp/elm-bridge.js");

const args = process.argv.slice(2);
const kindIdx = args.indexOf("--kind");
const kinds = kindIdx >= 0 ? args[kindIdx + 1].split(",") : ["attachment", "energy", "evolution", "position", "damage"];
let files = args.filter((a, i) => !a.startsWith("--") && (kindIdx < 0 || i !== kindIdx + 1));
if (files.length === 0) {
  files = fs.readdirSync("replay_fixtures").filter((f) => f.endsWith(".txt")).sort().map((f) => path.join("replay_fixtures", f));
}

const bridge = createBridge();
const rl = readline.createInterface({ input: process.stdin });
const lines = rl[Symbol.asyncIterator]();
// One line per answer; closed input (piped, Ctrl-D) counts as quit.
async function ask(q) {
  process.stdout.write(q);
  const { value, done } = await lines.next();
  if (done) return "q";
  return value;
}

const sidecarOf = (file) => file.replace(/\.txt$/, ".choices");
const readChoices = (file) => (fs.existsSync(sidecarOf(file)) ? fs.readFileSync(sidecarOf(file), "utf8").trim().replace(/^choices=/, "") : "");
function saveChoices(file, map) {
  const sorted = [...map.entries()].sort(([a], [b]) => a.localeCompare(b, undefined, { numeric: true }));
  fs.writeFileSync(sidecarOf(file), "choices=" + sorted.map(([k, v]) => `${k}:${v}`).join(",") + "\n");
}

const kindOf = (p) => (/Energy/.test(p.text) && /Moved|moved/.test(p.text) ? "energy" : p.kind);

async function stepLines(content, choices, key) {
  const [section, group] = key.split(".");
  try {
    const { text } = await bridge.ask("getLog", { log: content, choices, fromSection: Number(section), toSection: Number(section), maxLines: 200 });
    const lines = text.split("\n");
    const out = [];
    let inGroup = false;
    for (const l of lines) {
      const m = l.match(/^(\d+)\.(\d+)\s/);
      if (m) inGroup = m[1] === section && m[2] === group;
      if (inGroup) out.push(l);
    }
    return out;
  } catch {
    return [];
  }
}

(async () => {
  const skipped = new Set(); // "file|key"
  let saved = 0;
  const history = []; // { file, before }
  outer: for (const kind of kinds) {
    for (const file of files) {
      const content = fs.readFileSync(file, "utf8");
      for (;;) {
        const choices = readChoices(file);
        const result = await run(path.basename(file), content, choices);
        const point = openPoints(result.warnings).find((p) => kindOf(p) === kind && !skipped.has(file + "|" + p.key));
        if (!point) break;
        const [section, group] = point.key.split(".");
        console.log(`\n── ${path.basename(file)}  step ${section}.${group}  [${kind}]`);
        for (const l of await stepLines(content, choices, point.key)) console.log("   " + l);
        console.log(`\n   ${point.text.replace(/^guessed which /, "which ").replace(/ \(section.*?\): .*$/, "")}`);
        const slots = point.text.replace(/^.*?\): /, "").replace(/, assumed.*$/, "").split(" / ");
        point.candidates.forEach((c, i) => console.log(`     ${i + 1}) ${slots[i] ?? "#" + c}${c === point.guess ? "   ← current guess" : ""}`));
        const url = `http://localhost:8000/?replay_url=${encodeURIComponent("http://localhost:8000/" + file.replace(/\\/g, "/"))}&section=${section}&group=${group}${choices ? "&choices=" + encodeURIComponent(choices) : ""}`;
        console.log(`   ${url}`);
        const answer = (await ask("   choose [1-" + point.candidates.length + " / k keep guess / s skip / u undo / q quit]: ")).trim().toLowerCase();
        if (answer === "q") break outer;
        if (answer === "u") {
          const last = history.pop();
          if (last) {
            fs.writeFileSync(sidecarOf(last.file), last.before);
            saved -= 1;
            console.log("   undone");
          }
          continue;
        }
        let pick;
        if (answer === "k") pick = point.guess;
        else if (/^\d+$/.test(answer) && Number(answer) >= 1 && Number(answer) <= point.candidates.length) pick = point.candidates[Number(answer) - 1];
        else {
          skipped.add(file + "|" + point.key);
          continue;
        }
        history.push({ file, before: fs.existsSync(sidecarOf(file)) ? fs.readFileSync(sidecarOf(file), "utf8") : "" });
        const map = parseChoices(choices);
        map.set(point.key, pick);
        saveChoices(file, map);
        saved += 1;
        console.log("   saved");
      }
    }
  }
  rl.close();
  console.log(`\n${saved} answer(s) saved this session.`);
})();
