// A worker thread that runs the Elm worker, so a long chain does not freeze the MCP server.
// Spawned by jobs.js; talks to it with { id, kind, request } in and { id, ok, result | error } out.

const { parentPort } = require("worker_threads");
const { createBridge } = require("./elm-bridge.js");

const bridge = createBridge();

parentPort.on("message", async ({ id, kind, request }) => {
  try {
    parentPort.postMessage({ id, ok: true, result: await bridge.ask(kind, request) });
  } catch (e) {
    parentPort.postMessage({ id, ok: false, error: e.message });
  }
});
