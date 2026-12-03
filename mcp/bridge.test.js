const test = require("node:test");
const assert = require("node:assert");
const { createBridge } = require("./elm-bridge.js");
const { resolveLink } = require("./replay-source.js");

const FIXTURE = "replay_fixtures/match_875c8c29.txt";

test("snapshot of a fixture position has both boards and the step's log lines", { skip: !require("fs").existsSync(FIXTURE) && "replay_fixtures/ is missing (git-ignored)" }, async () => {
  const bridge = createBridge();
  const source = await resolveLink(FIXTURE);
  const snap = await bridge.ask("snapshot", { log: source.log, choices: source.choices, section: 3, group: 0 });
  assert.ok(snap.players.red && snap.players.blue);
  assert.ok(snap.step.lines.length > 0);
  assert.ok(snap.board.red.active || snap.board.red.bench.length > 0);
  assert.strictEqual(snap.position.section, 3);
});

test("a missing step is an error that names the valid range", { skip: !require("fs").existsSync(FIXTURE) && "replay_fixtures/ is missing (git-ignored)" }, async () => {
  const bridge = createBridge();
  const source = await resolveLink(FIXTURE);
  await assert.rejects(bridge.ask("snapshot", { log: source.log, choices: "", section: 999, group: 0 }), /no step at section 999/);
});

test("an unreadable log is an error, not a crash", async () => {
  const bridge = createBridge();
  await assert.rejects(bridge.ask("snapshot", { log: "nonsense", choices: "", section: 0, group: 0 }), /Could not read/);
});
