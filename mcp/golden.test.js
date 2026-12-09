// Regression corpus: real draw_chain questions (from sessions with the Supporter / Energy / Stamp problems) with the
// results the engine gave when they were checked by hand. A change to the engine (speed, memory, state keys) must keep
// every goal chance, every event chance and every decision's total probability. Wording of the decision situations
// is NOT compared: it names one example state per group and may legitimately change.

const test = require("node:test");
const assert = require("node:assert");
const cases = require("./golden/cases.json");
const { connect, chain } = require("./chain-helper.js");

let client;
test.before(async () => { client = await connect(); });
test.after(async () => { await client.close(); });

const near = (a, b, what) => assert.ok(Math.abs(a - b) <= 1e-4 + 1e-9, `${what}: ${a} vs ${b}`);

function check(actual, expected, what) {
  assert.strictEqual(actual.goals.length, expected.goals.length, `${what}: goals`);
  actual.goals.forEach((g, i) => near(g.probability, expected.goals[i], `${what} goal ${i}`));
  const events = (actual.events || []).map((e) => e.probabilityItHappens);
  assert.strictEqual(events.length, expected.events.length, `${what}: events`);
  events.forEach((p, i) => near(p, expected.events[i], `${what} event ${i}`));
  const mass = (actual.decisions || []).map((d) => d.situations.reduce((s, t) => s + t.probability, 0));
  assert.strictEqual(mass.length, expected.decisionMass.length, `${what}: decisions`);
  mass.forEach((m, i) => near(m, expected.decisionMass[i], `${what} decision ${i} mass`));
}

for (const c of cases) {
  test(`golden chain #${c.n}`, async () => {
    const r = await chain(client, { ...c.args, detail: true, max_rows: 500 });
    assert.ok(!r.error && r.json, r.text.slice(0, 300));
    if (c.expected.alternatives) {
      assert.strictEqual(r.json.alternatives.length, c.expected.alternatives.length);
      c.expected.alternatives.forEach((e, i) => check(r.json.alternatives[i], e, `#${c.n} ${e.label}`));
    } else {
      check(r.json, c.expected, `#${c.n}`);
    }
  });
}

// Leaving the least likely states out (a small budget) must never lose the exact answer: it stays between `probability` and `atMost`.
for (const [n, budget] of [[55, 70], [41, 18]]) {
  test(`golden chain #${n}: with budget ${budget} the bounds contain the exact answer and say what was left out`, async () => {
    const c = cases.find((x) => x.n === n);
    const exact = (c.expected.alternatives ? c.expected.alternatives[0] : c.expected).goals[0];
    const r = await chain(client, { ...c.args, simulate: "bounds", exact_transitions: budget });
    assert.ok(!r.error && r.json, r.text.slice(0, 300));
    const a = r.json.alternatives ? r.json.alternatives[0] : r.json;
    assert.strictEqual(a.bounded, true);
    assert.ok(a.lostMass > 0 && a.lostMass < 0.5, String(a.lostMass));
    const g = a.goals[0];
    assert.ok(g.probability <= exact + 1e-4 && exact <= g.atMost + 1e-4, `${g.probability} <= ${exact} <= ${g.atMost}`);
    assert.match(a.method, /BOUNDED/);
  });
}

test("simulate: never ignores the budget (exact), bounds with a budget that fits is exact too", async () => {
  const c = cases.find((x) => x.n === 55);
  const exact = (c.expected.alternatives ? c.expected.alternatives[0] : c.expected).goals[0];
  const never = await chain(client, { ...c.args, simulate: "never", exact_transitions: 100 });
  const a = never.json.alternatives ? never.json.alternatives[0] : never.json;
  assert.ok(!a.bounded && !a.simulated);
  assert.ok(Math.abs(a.goals[0].probability - exact) <= 1e-4);
  const fits = await chain(client, { ...c.args, simulate: "bounds", exact_transitions: 3000000 });
  const b = fits.json.alternatives ? fits.json.alternatives[0] : fits.json;
  assert.ok(!b.bounded);
  assert.ok(Math.abs(b.goals[0].probability - exact) <= 1e-4);
});

test("refined: with the left-out states sampled the answer stays between its floor and ceiling and lands near the exact one", async () => {
  for (const [n, budget] of [[38, 8000], [40, 350]]) {
    const c = cases.find((x) => x.n === n);
    const exact = (c.expected.alternatives ? c.expected.alternatives[0] : c.expected).goals[0];
    const r = await chain(client, { ...c.args, exact_transitions: budget, max_bounds_width: 0 });
    assert.ok(!r.error && r.json, r.text.slice(0, 300));
    const a = r.json.alternatives ? r.json.alternatives[0] : r.json;
    assert.strictEqual(a.refined, true, `#${n}`);
    assert.match(a.method, /REFINED/);
    const g = a.goals[0];
    assert.ok(g.floor - 1e-4 <= g.probability && g.probability <= g.atMost + 1e-4, `#${n} ${g.floor} <= ${g.probability} <= ${g.atMost}`);
    // A real strategy can only be as good as the best one (plus sampling error), and with decisions mostly covered it is close to it.
    assert.ok(g.probability <= exact + 4 * a.standardError + 2e-3, `#${n} ${g.probability} vs ${exact}`);
    assert.ok(exact - g.probability < 0.02, `#${n} ${g.probability} vs ${exact}`);
    assert.ok(a.standardError > 0 && a.standardError < 0.005, String(a.standardError));
  }
});
