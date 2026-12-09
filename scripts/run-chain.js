#!/usr/bin/env node
// Runs a draw_chain question from a JSON file through the real engine, without Claude:
//   node scripts/run-chain.js mcp/docs/examples/hand-disruption.json [--detail] [--raw]
// The file is the arguments of the draw_chain tool (see mcp/docs/chain-by-hand.md). Needs `npm run mcp:build` first.
const fs = require("fs");
const path = require("path");
const { Client } = require("@modelcontextprotocol/sdk/client/index.js");
const { StdioClientTransport } = require("@modelcontextprotocol/sdk/client/stdio.js");

async function main() {
  const [file, ...flags] = process.argv.slice(2);
  if (!file) {
    console.error("usage: node scripts/run-chain.js <question.json> [--detail] [--raw]");
    process.exit(2);
  }
  const args = JSON.parse(fs.readFileSync(file, "utf8"));
  if (flags.includes("--detail")) args.detail = true;
  const client = new Client({ name: "run-chain", version: "1" });
  await client.connect(
    new StdioClientTransport({
      command: "node",
      args: [path.join(__dirname, "..", "mcp", "server.js")],
      cwd: path.join(__dirname, ".."),
      env: { ...process.env, ROTOMI_USAGE_LOG: "0" },
    })
  );
  try {
    let r = await client.callTool({ name: "draw_chain", arguments: args }, undefined, { timeout: 300000 });
    let text = r.content.map((c) => c.text).join("\n");
    for (;;) {
      let m;
      try { m = JSON.parse(text); } catch { break; }
      if (!(m.job && m.status === "running")) break;
      r = await client.callTool({ name: "chain_job", arguments: { job: m.job, wait_seconds: 50 } }, undefined, { timeout: 300000 });
      text = r.content.map((c) => c.text).join("\n");
    }
    if (r.isError) { console.error(text); process.exitCode = 1; return; }
    const result = JSON.parse(text);
    if (flags.includes("--raw")) { console.log(JSON.stringify(result, null, 2)); return; }
    summarise(result);
  } finally {
    await client.close();
  }
}

const pct = (x) => (x * 100).toFixed(2) + "%";

function summarise(result) {
  const alternatives = result.alternatives || [{ label: "", ...result }];
  for (const a of alternatives) {
    console.log(a.label ? `== ${a.label}` : "== result");
    console.log(`method: ${(a.method || "").split(":")[0]}`);
    for (const g of a.goals || []) console.log(`goal ${g.card} >= ${g.atLeast} in ${g.zone}: ${pct(g.probability)}${g.atMost !== undefined && g.atMost !== g.probability ? ` (at most ${pct(g.atMost)})` : ""}`);
    console.log("events (chance each happens):");
    for (const e of a.events || []) console.log(`  ${String(e.n).padStart(2)}. ${e.label.padEnd(24)} ${pct(e.probabilityItHappens)}`);
    for (const d of a.decisions || []) {
      console.log(`decision at "${d.label}" (${d.situations.length} situations):`);
      for (const s of d.situations.slice(0, 8)) console.log(`  ${pct(s.probability).padStart(7)}  play=${s.bestToPlay}  if played ${pct(s.chanceIfPlayed)}  if skipped ${pct(s.chanceIfSkipped)}`);
    }
    for (const w of a.warnings || []) console.log(`warning: ${w}`);
  }
  if (result.best !== undefined) console.log(`best: ${JSON.stringify(result.best)}`);
}

main().catch((e) => { console.error(e); process.exit(1); });
