// Shared by the draw_chain regression tests: one MCP client on the real server, and a call that waits for a job.
const fs = require("fs");
const { modern } = require("./legacy-chain.js");
const os = require("os");
const path = require("path");
const { Client } = require("@modelcontextprotocol/sdk/client/index.js");
const { StdioClientTransport } = require("@modelcontextprotocol/sdk/client/stdio.js");

async function connect() {
  const outDir = fs.mkdtempSync(path.join(os.tmpdir(), "rotomi-chain-"));
  const client = new Client({ name: "chain-test", version: "1" });
  await client.connect(
    new StdioClientTransport({
      command: "node",
      args: [path.join(__dirname, "server.js")],
      cwd: path.join(__dirname, ".."),
      env: { ...process.env, ROTOMI_OUT_DIR: outDir, ROTOMI_USAGE_LOG: "0" },
    })
  );
  return client;
}

// draw_chain, following the job to its end. Returns { error, json?, text }.
async function chain(client, args) {
  let r = await client.callTool({ name: "draw_chain", arguments: modern(args) });
  let text = r.content.map((c) => c.text).join("\n");
  for (;;) {
    let m;
    try { m = JSON.parse(text); } catch { break; }
    if (m.job && m.status === "running") {
      r = await client.callTool({ name: "chain_job", arguments: { job: m.job, wait_seconds: 30 } });
      text = r.content.map((c) => c.text).join("\n");
      continue;
    }
    break;
  }
  let json;
  try { json = JSON.parse(text); } catch { json = undefined; }
  return { error: r.isError === true, json, text };
}

module.exports = { connect, chain };
