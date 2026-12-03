// Talks to the compiled Elm worker (src/StateExport.elm) over its ports.
// Build it first: npm run mcp:build

const path = require("path");

function load() {
  try {
    return require(path.join(__dirname, "state-export-elm.js")).Elm.StateExport;
  } catch (e) {
    throw new Error("mcp/state-export-elm.js is missing or broken. Run: npm run mcp:build\n" + e.message);
  }
}

function createBridge() {
  const app = load().init();
  const waiting = new Map();
  let nextId = 1;

  app.ports.response.subscribe((message) => {
    const entry = waiting.get(message.id);
    if (!entry) return;
    waiting.delete(message.id);
    if (message.ok) entry.resolve(message.result);
    else entry.reject(new Error(message.error));
  });

  // The Elm worker answers synchronously, so a request resolves right away.
  function ask(kind, params) {
    return new Promise((resolve, reject) => {
      const id = nextId++;
      waiting.set(id, { resolve, reject });
      app.ports.request.send({ id, kind, ...params });
    });
  }

  return { ask };
}

module.exports = { createBridge };
