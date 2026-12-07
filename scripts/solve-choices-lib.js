"use strict";
// Infers which same-name Pokémon a log line means, from card-count evidence.
//
// The log often names a card ("Drakloak") when several copies are in play. Enrich
// guesses one. A wrong guess usually leaves a trace later: the card count breaks,
// or a KO / discard mismatch warning appears. So for every open question, in replay
// order, we replay with each candidate and keep the one that gets further and has
// fewer problems. A tie means the evidence cannot tell; those are reported, never saved.

const { runCheck, parseChoices, encodeChoices: encode } = require("./fixtures-lib.js");

const run = (name, content, choices) => runCheck({ name, content, choices });

// The open (guessed, undecided) questions of a result, in replay order.
const openPoints = (result) => result.choices;

// Higher is better.
const score = (r) => [r.reached, -r.warnings.filter((w) => /^\s*⚠/.test(w)).length];
function better(a, b) {
  const [x, y] = [score(a), score(b)];
  return x[0] !== y[0] ? x[0] > y[0] : x[1] > y[1];
}

// `extra(result)` (optional) returns a number, lower is better: a second opinion used
// only when the counts cannot tell two candidates apart (see attackCorpus below).
async function solve({ name, content, choices, extra }) {
  const fixed = parseChoices(choices);
  const evidence = new Map(); // key -> instance chosen because it scored better
  const tied = new Map(); // key -> candidates that scored the same as the guess
  const evals = { n: 0 };
  const ev = async (map) => {
    evals.n += 1;
    return run(name, content, encode(map));
  };

  const extraOf = (r) => (extra ? extra(r) : 0);
  // -1: a is better, 0: equal, 1: b is better
  const compare = (a, b) => {
    if (better(a, b)) return -1;
    if (better(b, a)) return 1;
    const [x, y] = [extraOf(a), extraOf(b)];
    return x < y ? -1 : x > y ? 1 : 0;
  };

  let current = await ev(fixed);
  const start = current;
  for (let pass = 0; pass < 4; pass++) {
    let changed = false;
    const skip = new Set();
    for (;;) {
      const point = openPoints(current).find((p) => !fixed.has(p.key) && !skip.has(p.key));
      if (!point) break;
      let best = { instance: point.guess, result: current };
      let bestCount = 1;
      for (const c of point.candidates) {
        if (c === point.guess) continue;
        const trial = new Map(fixed).set(point.key, c);
        const r = await ev(trial);
        const cmp = compare(r, best.result);
        if (cmp < 0) {
          best = { instance: c, result: r };
          bestCount = 1;
        } else if (cmp === 0) bestCount += 1;
      }
      if (best.instance !== point.guess) {
        fixed.set(point.key, best.instance);
        evidence.set(point.key, best.instance);
        tied.delete(point.key);
        current = best.result;
        changed = true;
      } else {
        if (bestCount > 1) tied.set(point.key, { candidates: point.candidates, text: point.text });
        skip.add(point.key);
      }
    }
    if (!changed) break;
  }

  const stillOpen = openPoints(current).filter((p) => !fixed.has(p.key));
  return {
    name,
    groups: current.groups,
    reachedBefore: start.reached,
    reachedAfter: current.reached,
    problemsBefore: start.warnings.filter((w) => /^\s*⚠/.test(w)).length,
    problemsAfter: current.warnings.filter((w) => /^\s*⚠/.test(w)).length,
    determined: [...evidence.entries()].map(([key, instance]) => ({ key, instance })),
    undecided: stillOpen.map((p) => ({ key: p.key, candidates: p.candidates, kind: p.kind, text: p.text })),
    choices: encode(fixed),
    evaluations: evals.n,
  };
}

// Second signal, no card data needed. Every attack use in the log comes with how many
// Energy the attacker held. The same attack in OTHER games shows the least it was ever
// used with; a candidate that makes this game's attacker hold fewer is suspect (it
// paid less than the cost anyone else paid). Conservative: the minimum over other
// games, so cost reducers and free attacks only make it weaker, never wrong.
const attackUsesOf = (result) => result.attacks.map((a) => ({ at: a.at, key: `${a.pokemon}|${a.move}`, energy: a.energy }));

// games: Map name -> uses (attackUsesOf a result)
function attackCorpus(games) {
  return (name) => {
    const least = new Map();
    for (const [other, uses] of games) {
      if (other === name) continue;
      for (const u of uses) least.set(u.key, Math.min(least.get(u.key) ?? Infinity, u.energy));
    }
    return (result) => attackUsesOf(result).filter((u) => least.has(u.key) && u.energy < least.get(u.key)).length;
  };
}

module.exports = { run, openPoints, solve, attackUsesOf, attackCorpus };
