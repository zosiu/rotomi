#!/usr/bin/env node
"use strict";

const fs = require("fs");
const path = require("path");
const { Elm } = require("./card-count-check-elm.js");

// --- CLI parsing ---

const args = process.argv.slice(2);

if (args.length === 0 || args[0] === "--help" || args[0] === "-h") {
  console.log(
    [
      "Usage: node scripts/card-count-check.js <fixture-file> [--url <replay-url>]",
      "       node scripts/card-count-check.js --all [fixtures-dir]",
      "",
      "  <fixture-file>   Path to a .txt replay fixture (e.g. replay_fixtures/match_022.txt)",
      "  --url <url>      Replay URL to embed in the visual verification link.",
      "                   Defaults to http://localhost:8000/<relative-path> so it works",
      "                   when elm-live is running in the project root.",
      "  --all [dir]      Check every .txt fixture in the directory (default replay_fixtures),",
      "                   print only the failures and a summary. No network needed.",
      "",
      "Examples:",
      "  node scripts/card-count-check.js replay_fixtures/match_022.txt",
      "  node scripts/card-count-check.js replay_fixtures/brickfest.txt --url https://gist.../raw/brickfest.txt",
      "  node scripts/card-count-check.js --all",
    ].join("\n")
  );
  process.exit(0);
}

// Choices saved next to the fixture (which same-name Pokémon each ambiguous line
// means): replay_fixtures/<name>.choices, one "choices=..." line or the bare value.
function savedChoices(filePath) {
  const sidecar = filePath.replace(/\.txt$/, ".choices");
  if (sidecar !== filePath && fs.existsSync(sidecar)) {
    return fs.readFileSync(sidecar, "utf8").trim().replace(/^choices=/, "");
  }
  return "";
}

// Relative to project root → served by elm-live at http://localhost:8000/
function defaultReplayUrl(filePath) {
  const relativePath = path.relative(process.cwd(), path.resolve(filePath)).replace(/\\/g, "/");
  return "http://localhost:8000/" + relativePath;
}

// Run the Elm worker on one fixture: resolves { output, ok }.
function check(filePath, replayUrl) {
  return new Promise((resolve) => {
    let content;
    try {
      content = fs.readFileSync(filePath, "utf8");
    } catch {
      resolve({ output: "Cannot read file: " + filePath + "\n", ok: false });
      return;
    }
    const app = Elm.CardCountCheck.init({
      flags: { name: path.basename(filePath), content, replayUrl, choices: savedChoices(filePath) },
    });
    app.ports.done.subscribe(resolve);
  });
}

async function main() {
  if (args[0] === "--all") {
    const dir = args[1] ?? "replay_fixtures";
    let files;
    try {
      files = fs.readdirSync(dir).filter((f) => f.endsWith(".txt")).sort();
    } catch {
      console.error("Cannot read directory: " + dir);
      process.exit(1);
    }
    let failed = 0;
    for (const f of files) {
      const filePath = path.join(dir, f);
      const { output, ok } = await check(filePath, defaultReplayUrl(filePath));
      if (!ok) {
        failed += 1;
        process.stdout.write(output + "\n");
      }
    }
    console.log(`${files.length - failed} of ${files.length} fixtures keep the card count` + (failed ? `, ${failed} failed` : " ✓"));
    process.exit(failed ? 1 : 0);
  }

  const filePath = args[0];
  const urlFlagIdx = args.indexOf("--url");
  const replayUrl = urlFlagIdx !== -1 && args[urlFlagIdx + 1] ? args[urlFlagIdx + 1] : defaultReplayUrl(filePath);
  const { output, ok } = await check(filePath, replayUrl);
  process.stdout.write(output);
  process.exit(ok ? 0 : 1);
}

main();
