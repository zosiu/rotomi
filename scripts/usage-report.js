#!/usr/bin/env node
// Reads the MCP usage log (mcp/usage-log.js) and prints what happened in a run: every call in order with its time, outcome and
// size drivers, the engine's real working time against waiting time, failures with their inputs, warnings, repeated mistakes.
//
//   npm run usage                 the last run
//   npm run usage -- --last 3     the last 3 runs
//   npm run usage -- --run <id>   one run (ids are printed in the header)
//   npm run usage -- --full       also print the full input of every failed call
//   npm run usage -- --calls 5    print the full input of the call with number 5 (of the shown run)
//   npm run usage -- --file path  another log file

const fs = require("fs");
const path = require("path");

const args = process.argv.slice(2);
const opt = (name, fallback) => {
  const i = args.indexOf(`--${name}`);
  return i === -1 ? fallback : args[i + 1] && !args[i + 1].startsWith("--") ? args[i + 1] : true;
};
const file = opt("file", path.join(process.env.ROTOMI_OUT_DIR || path.join(__dirname, "..", "mcp", "out"), "usage-log.jsonl"));
if (!fs.existsSync(file)) {
  console.log(`No usage log yet (${file}). The MCP server writes it on the first tool call (restart it if it was started before the log existed).`);
  process.exit(0);
}

const entries = fs
  .readFileSync(file, "utf8")
  .split("\n")
  .filter(Boolean)
  .flatMap((line) => {
    try {
      return [JSON.parse(line)];
    } catch {
      return [];
    }
  });

const runIds = [...new Set(entries.filter((e) => e.event === "call").map((e) => e.run))];
const wanted = opt("run") && opt("run") !== true ? [opt("run")] : runIds.slice(-Number(opt("last", 1)));
const time = (e) => new Date(e.t).getTime();
const mmss = (ms) => `${Math.floor(ms / 60000)}:${String(Math.floor((ms % 60000) / 1000)).padStart(2, "0")}`;
const pct = (x) => (typeof x === "number" ? `${(x * 100).toFixed(1)}%` : "?");
const clip = (s, n) => (String(s).length > n ? `${String(s).slice(0, n)}…` : String(s));

for (const run of wanted) {
  const mine = entries.filter((e) => e.run === run);
  const calls = mine.filter((e) => e.event === "call");
  const jobs = new Map(mine.filter((e) => e.event === "job").map((e) => [e.job, e]));
  if (calls.length === 0) continue;
  const start = time(calls[0]);
  const last = calls[calls.length - 1];
  const end = Math.max(time(last) + (last.ms || 0), ...[...jobs.values()].map(time));
  const client = entries.find((e) => e.event === "client" && e.session === calls[0].session);

  console.log(`\n===== run ${run}`);
  console.log(`started ${calls[0].t}  wall ${mmss(end - start)}  ${calls.length} calls${client?.client ? `  client ${client.client.name} ${client.client.version}` : ""}`);

  const byTool = {};
  for (const c of calls) byTool[c.tool] = (byTool[c.tool] || 0) + 1;
  console.log(`calls: ${Object.entries(byTool).map(([k, v]) => `${k} ${v}`).join(", ")}`);

  // Time: tool time (calls), engine time (jobs, may overlap), gaps between calls (the model thinking or waiting).
  const toolMs = calls.reduce((n, c) => n + (c.ms || 0), 0);
  let gapMs = 0;
  for (let i = 1; i < calls.length; i++) gapMs += Math.max(0, time(calls[i]) - (time(calls[i - 1]) + (calls[i - 1].ms || 0)));
  const engineS = [...jobs.values()].reduce((n, j) => n + (j.engineSeconds || 0), 0);
  console.log(`time: inside tool calls ${mmss(toolMs)}, between calls (model thinking) ${mmss(gapMs)}, engine jobs ${mmss(engineS * 1000)} (jobs can overlap)`);

  // How the draw_chain answers were got: followed exactly, with the least likely states left out (bounded), those sampled (refined),
  // the whole chain sampled (simulated), or refused as too big.
  {
    const hows = {};
    const add = (k) => (hows[k] = (hows[k] || 0) + 1);
    for (const c of calls.filter((x) => x.tool === "draw_chain")) {
      const j = c.job ? jobs.get(c.job) : undefined;
      const src = j || c;
      if (c.outcome !== "ok" || src.status === "error") add("refused");
      else if (src.alternatives) src.alternatives.forEach((x) => add(x.how || "exact?"));
      else if (src.how) add(src.how);
    }
    if (Object.keys(hows).length) console.log(`chain answers: ${Object.entries(hows).map(([k, v]) => `${k} ${v}`).join(", ")}`);
  }

  console.log("\n  #  at     tool          ms     result");
  for (const c of calls) {
    const j = c.job ? jobs.get(c.job) : undefined;
    const sh = c.shape;
    const shape = sh ? ` [ev ${sh.events ?? "-"} ord ${sh.choose_order ?? "-"} alt ${sh.alternatives ?? "-"} cases ${sh.cases ?? "-"} act ${sh.actions} reset ${sh.handResets}${sh.piles ? ` piles ${sh.piles}` : ""}${sh.cardNames !== undefined ? ` names ${sh.cardNames}` : ""}${sh.simulate ? ` simulate ${sh.simulate}` : ""}]` : "";
    const out = c.outcome !== "ok" ? `${c.outcome.toUpperCase()}: ${clip(c.error || "", 110)}` : summary(c, j);
    console.log(`${String(c.n).padStart(3)}  ${mmss(time(c) - start).padEnd(6)} ${c.tool.padEnd(13)} ${String(c.ms).padStart(6)} ${out}${shape}${j ? `  job ${j.engineSeconds}s ${j.status}${j.size ? ` ${(j.size.states / 1000).toFixed(0)}k states ${(j.size.transitions / 1000).toFixed(0)}k trans` : ""}${j.error ? `: ${clip(j.error, 90)}` : ""}` : c.job ? "  job (unfinished)" : ""}`);
  }

  function summary(c, j) {
    const src = j || c;
    if (src.weighted !== undefined) return `weighted ${pct(src.weighted)}${src.cases ? ` cases ${src.cases.map((x) => pct(x.p)).join("/")}` : ""}`;
    if (src.cases) return `cases ${src.cases.map((x) => `${clip(x.label, 18)} ${pct(x.p)}`).join(" | ")}`;
    const q = (x) => (x.how && x.how !== "exact" ? ` <${x.how}${x.range ? ` ${pct(x.range[0])}-${pct(x.range[1])}` : ""}${x.lostMass ? ` left out ${pct(x.lostMass)}` : ""}${x.standardError ? ` ±${pct(x.standardError)}` : ""}>` : "");
    if (src.alternatives) return `alts ${src.alternatives.map((x) => `${clip(x.label, 18)} ${pct(x.goals?.[0])}${q(x)}`).join(" | ")}`;
    if (src.goals) return `goals ${src.goals.map(pct).join(" / ")}${q(src)}${src.playbookActions ? ` playbook ${src.playbookActions} actions` : ""}`;
    if (c.status === "running") return "running (job started)";
    return `${c.resultChars ?? 0} chars`;
  }

  // Habits the checklist asks for: read the patterns/examples, dry-run big chains, compare with the closest verified example.
  {
    const isChain = (c) => c.tool === "draw_chain" && c.outcome === "ok";
    const readPatterns = calls.some((c) => c.tool === "get_patterns" || /^resource:(patterns|examples|example-)/.test(c.tool));
    const chains = calls.filter((c) => c.tool === "draw_chain");
    const big = (c) => c.shape && !c.args?.check_only && (c.shape.actions > 4 || (c.shape.cardNames || []).length > 6);
    const firstBig = chains.findIndex(big);
    const dryBefore = firstBig >= 0 ? chains.slice(0, firstBig).some((c) => c.args?.check_only) : undefined;
    const checked = calls.filter((c) => isChain(c) && c.closestExample);
    const baselines = checked.map((c) => c.baseline).filter(Boolean);
    console.log("\n  HABITS");
    console.log(`  read patterns/examples: ${readPatterns ? "yes" : "NO"}`);
    console.log(`  dry run (check_only) before the first big chain: ${dryBefore === undefined ? "no big chain" : dryBefore ? "yes" : "NO"}   (${chains.filter((c) => c.args?.check_only).length} dry runs)`);
    console.log(`  closest verified example: ${[...new Set(checked.map((c) => `${c.closestExample} (${c.exampleDifferences} differences)`))].join(", ") || "none"}${baselines.length ? `; baseline ${baselines.join("/")}` : ""}`);
  }

  // Failures, with what was asked.
  const failures = calls.filter((c) => c.outcome !== "ok").concat([...jobs.values()].filter((j) => j.status === "error").map((j) => ({ ...j, n: "job", tool: j.tool, args: calls.find((c) => c.job === j.job)?.args, shape: calls.find((c) => c.job === j.job)?.shape })));
  if (failures.length) {
    console.log(`\n  FAILURES (${failures.length})`);
    for (const f of failures) {
      console.log(`  - #${f.n} ${f.tool}${f.job ? ` ${f.job}` : ""}: ${clip(f.error || "", 420)}`);
      if (f.shape) console.log(`    shape ${JSON.stringify(f.shape)}`);
      if (opt("full") && f.args) console.log(`    input ${JSON.stringify(f.args)}`);
    }
  }

  // Warnings: which ones, how often.
  const warnCount = {};
  for (const e of [...calls, ...jobs.values()]) for (const w of e.warnings || []) warnCount[w] = (warnCount[w] || 0) + 1;
  const ws = Object.entries(warnCount).sort((a, b) => b[1] - a[1]);
  if (ws.length) {
    console.log("\n  WARNINGS (count, text)");
    for (const [w, n] of ws) console.log(`  ${String(n).padStart(3)}  ${clip(w, 200)}`);
  }

  // Which action kinds Claude uses in draw_chain requests (shows whether the generic vocabulary is picked up, and which parts are unused).
  const kindCount = {};
  for (const c of calls) for (const [k, n] of Object.entries(c.shape?.actionKinds || {})) kindCount[k] = (kindCount[k] || 0) + n;
  if (Object.keys(kindCount).length) console.log(`\n  ACTION KINDS: ${Object.entries(kindCount).sort((a, b) => b[1] - a[1]).map(([k, n]) => `${k} ${n}`).join(", ")}`);

  // Repeats: the same error again, or the same call shape tried several times.
  const errs = {};
  for (const f of failures) {
    const key = clip(String(f.error || "").replace(/[0-9]+/g, "#"), 80);
    errs[key] = (errs[key] || 0) + 1;
  }
  const repeats = Object.entries(errs).filter(([, n]) => n > 1);
  if (repeats.length) console.log(`\n  REPEATED ERRORS: ${repeats.map(([k, n]) => `${n}× "${k}"`).join("; ")}`);

  const slow = [...jobs.values()].sort((a, b) => (b.engineSeconds || 0) - (a.engineSeconds || 0)).slice(0, 3).filter((j) => j.engineSeconds >= 5);
  if (slow.length) console.log(`\n  SLOWEST JOBS: ${slow.map((j) => `${j.job} ${j.engineSeconds}s`).join(", ")}`);

  const one = opt("calls");
  if (one && one !== true) {
    const c = calls.find((x) => String(x.n) === String(one));
    if (c) console.log(`\n  INPUT of call #${one} (${c.tool}):\n${JSON.stringify(c.args, null, 2)}`);
  }
}
if (wanted.length === 0) console.log("No calls in the log yet.");
