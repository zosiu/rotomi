// A log of how the tools are used, for debugging and tuning: one JSON line per tool call (full input, outcome, time, warnings) and
// per finished chain job (how long the engine really worked, how it ended). Read it with `npm run usage`.
// File: $ROTOMI_OUT_DIR/usage-log.jsonl (default mcp/out/, git-ignored). Switch off with ROTOMI_USAGE_LOG=0. It never throws and never
// writes to stdout (that is the MCP channel).

const fs = require("fs");
const path = require("path");
const { AsyncLocalStorage } = require("async_hooks");

const MAX_BYTES = 50 * 1024 * 1024;
const MAX_FIELD = 40000;

function createUsageLog({ file = path.join(process.env.ROTOMI_OUT_DIR || path.join(__dirname, "out"), "usage-log.jsonl"), enabled = process.env.ROTOMI_USAGE_LOG !== "0" } = {}) {
  // session: this server process. run: a stretch of calls with no gap longer than RUN_GAP_MIN (one Claude run of a question, in
  // practice); n: the call's number in its run. The report groups by run.
  const session = `${new Date().toISOString().slice(0, 19)}-pid${process.pid}`;
  const RUN_GAP_MS = (Number(process.env.ROTOMI_RUN_GAP_MIN) || 10) * 60 * 1000;
  let ready = false;
  let runNo = 0;
  let callNo = 0;
  let lastCallAt = 0;
  const notes = new AsyncLocalStorage();

  // At the START of a tool call: which run it belongs to and its number there (so a job that finishes first is still in the run).
  const begin = () => {
    const now = Date.now();
    if (runNo === 0 || now - lastCallAt > RUN_GAP_MS) {
      runNo += 1;
      callNo = 0;
    }
    callNo += 1;
    lastCallAt = now;
    return { run: `${session}#${runNo}`, n: callNo };
  };

  // Called inside a tool handler: adds fields (a job id, say) to the call's own log line.
  const annotate = (fields) => {
    const store = notes.getStore();
    if (store) Object.assign(store, fields);
  };
  const withNotes = (fn) => notes.run({}, async () => ({ result: await fn(), notes: notes.getStore() }));

  function write(entry) {
    if (!enabled) return;
    try {
      entry = { run: `${session}#${Math.max(1, runNo)}`, ...entry };
      if (!ready) {
        fs.mkdirSync(path.dirname(file), { recursive: true });
        try {
          if (fs.statSync(file).size > MAX_BYTES) fs.renameSync(file, `${file}.1`);
        } catch {}
        ready = true;
      }
      fs.appendFileSync(file, JSON.stringify({ t: new Date().toISOString(), session, ...entry }, (k, v) => (typeof v === "string" && v.length > MAX_FIELD ? `${v.slice(0, MAX_FIELD)}…(+${v.length - MAX_FIELD} chars)` : v)) + "\n");
    } catch {}
  }

  return { write, begin, annotate, withNotes, file, session, enabled };
}

// The part of a result worth keeping: goal chances, per alternative / case chances, warnings (unique, short), sizes.
function summariseResult(value) {
  const out = {};
  const warnings = new Set();
  const collect = (x) => {
    if (x && Array.isArray(x.warnings)) for (const w of x.warnings) warnings.add(String(w).slice(0, 240));
  };
  const goals = (x) => (Array.isArray(x?.goals) ? x.goals.map((g) => g.probability) : undefined);
  // How the numbers were got: exact, bounded (least likely states left out), refined (those sampled) or simulated (whole chain sampled).
  const how = (x) => (x?.simulated === true ? "simulated" : x?.refined ? "refined" : x?.bounded ? "bounded" : x?.simulated === false ? "exact" : undefined);
  const range = (x) => (Array.isArray(x?.goals) && x.goals[0] && x.goals[0].atMost !== undefined ? [x.goals[0].floor ?? x.goals[0].probability, x.goals[0].atMost] : undefined);
  const quality = (x) => ({ ...(how(x) ? { how: how(x) } : {}), ...(x?.lostMass ? { lostMass: x.lostMass } : {}), ...(x?.standardError ? { standardError: x.standardError } : {}), ...(range(x) ? { range: range(x) } : {}), ...(x?.exactFailure ? { exactFailure: String(x.exactFailure).slice(0, 160) } : {}) });
  try {
    collect(value);
    if (goals(value)) out.goals = goals(value);
    Object.assign(out, quality(value));
    if (Array.isArray(value?.alternatives)) {
      out.alternatives = value.alternatives.map((a) => ({ label: a.label, goals: goals(a), ...quality(a) }));
      value.alternatives.forEach(collect);
      if (value.best) out.best = value.best.label;
    }
    if (Array.isArray(value?.cases)) {
      out.cases = value.cases.map((c) => ({ label: c.label, p: c.probability, opening: c.opening }));
      value.cases.forEach(collect);
      if (value.summary?.weightedProbability !== undefined) out.weighted = value.summary.weightedProbability;
    }
    if (value?.size?.states !== undefined) out.size = { states: value.size.states, transitions: value.size.transitions };
    if (Array.isArray(value?.alternatives)) {
      const sizes = value.alternatives.map((a) => a.size).filter((x) => x && x.states !== undefined);
      if (sizes.length) out.size = { states: Math.max(...sizes.map((x) => x.states)), transitions: Math.max(...sizes.map((x) => x.transitions)) };
    }
    if (Array.isArray(value?.playbookSummary)) out.playbookActions = value.playbookSummary.length;
    if (Array.isArray(value?.events)) out.eventChances = value.events.map((e) => e.probabilityItHappens);
  } catch {}
  if (warnings.size) out.warnings = [...warnings];
  return out;
}

// What a draw_chain request looks like (the size drivers), without reading the whole input.
function chainShape(a = {}) {
  const countActions = (events) => (events || []).reduce((n, e) => n + (e.actions ? e.actions.length : 0), 0);
  const resets = (events) => (events || []).filter((e) => (e.actions || []).some((x) => x.do === "shuffle_hand")).length;
  const lines = [a.events, a.choose_order, ...(a.alternatives || []).map((x) => x.events)].filter(Boolean);
  // Which action kinds the request uses (generic vocabulary: reveal, put, move, ...) and how many distinct card names it mentions
  // (an upper bound for the engine's 6 tracked names: it keeps only names the events, goals and facts read).
  const kinds = {};
  const names = new Set();
  const walk = (x, key) => {
    if (Array.isArray(x)) return x.forEach((y) => walk(y, key));
    if (x && typeof x === "object") {
      if (typeof x.do === "string") kinds[x.do] = (kinds[x.do] || 0) + 1;
      return Object.entries(x).forEach(([k, v]) => walk(v, k));
    }
    if (typeof x === "string" && key === "card") x.split("|").forEach((n) => names.add(n.trim().toLowerCase()));
  };
  [a.events, a.choose_order, a.alternatives, a.cases, a.goals, a.piles].forEach((x) => walk(x, ""));
  const facts = [...Object.keys(a), ...Object.keys(a.facts && typeof a.facts === "object" ? a.facts : {})].filter((k) => ["prized", "in_deck", "not_in_deck", "not_prized", "in_top", "in_bottom", "not_in_top", "not_in_bottom", "known_top", "known_bottom", "copies", "prizes"].includes(k));
  return {
    link: a.link ? true : false,
    events: a.events?.length,
    choose_order: a.choose_order?.length,
    alternatives: a.alternatives?.length,
    cases: a.cases?.length,
    goals: a.goals?.length,
    actions: Math.max(0, ...lines.map(countActions)),
    handResets: Math.max(0, ...lines.map(resets)),
    facts,
    piles: a.piles?.length,
    actionKinds: kinds,
    cardNames: names.size,
    simulate: a.simulate,
    samples: a.samples,
    exactTransitions: a.exact_transitions,
    maxBoundsWidth: a.max_bounds_width,
    limits: lines.reduce((n, l) => n + l.filter((e) => e.limits && e.limits.length).length, 0),
    decklistLines: a.decklist ? String(a.decklist).split("\n").filter((l) => l.trim()).length : 0,
  };
}

module.exports = { createUsageLog, summariseResult, chainShape };
