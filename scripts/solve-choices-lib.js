"use strict";
// Infers which same-name Pokémon a log line means, from card-count evidence.
//
// The log often names a card ("Drakloak") when several copies are in play. Enrich
// guesses one. A wrong guess usually leaves a trace later: the card count breaks,
// or a KO / discard mismatch warning appears. So for every open question, in replay
// order, we replay with each candidate and keep the one that gets further and has
// fewer problems. A tie means the evidence cannot tell; those are reported, never saved.

const { Elm } = require("./card-count-check-elm.js");

function run(name, content, choicesString) {
  return new Promise((resolve) => {
    const app = Elm.CardCountCheck.init({ flags: { name, content, replayUrl: "", choices: choicesString } });
    app.ports.done.subscribe(resolve);
  });
}

const CHOICE = /\[choice (\d+\.\d+\.\d+\.\d+) candidates=([\d,]+) guess=(\d+) kind=(\w+)\]/;

function openPoints(warnings) {
  const points = [];
  for (const w of warnings) {
    const m = w.match(CHOICE);
    if (m) points.push({ key: m[1], candidates: m[2].split(",").map(Number), guess: Number(m[3]), kind: m[4], text: w.replace(/ \[choice.*$/, "").replace(/^\s*ℹ\s*/, "") });
  }
  return points;
}

const encode = (map) => [...map.entries()].map(([k, v]) => `${k}:${v}`).join(",");

function parseChoices(text) {
  const map = new Map();
  for (const part of (text || "").replace(/^choices=/, "").split(",")) {
    const m = part.trim().match(/^(\d+\.\d+\.\d+\.\d+):(\d+)$/);
    if (m) map.set(m[1], Number(m[2]));
  }
  return map;
}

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
      const point = openPoints(current.warnings).find((p) => !fixed.has(p.key) && !skip.has(p.key));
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

  const stillOpen = openPoints(current.warnings).filter((p) => !fixed.has(p.key));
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
const ATTACK = /\[attack (\d+\.\d+) pokemon=(.+?) move=(.+?) energy=(\d+)\]/;

function attackUsesOf(warnings) {
  const uses = [];
  for (const w of warnings) {
    const m = w.match(ATTACK);
    if (m) uses.push({ at: m[1], key: `${m[2]}|${m[3]}`, energy: Number(m[4]) });
  }
  return uses;
}

// games: Map name -> uses (from a result's warnings)
function attackCorpus(games) {
  return (name) => {
    const least = new Map();
    for (const [other, uses] of games) {
      if (other === name) continue;
      for (const u of uses) least.set(u.key, Math.min(least.get(u.key) ?? Infinity, u.energy));
    }
    return (result) => attackUsesOf(result.warnings).filter((u) => least.has(u.key) && u.energy < least.get(u.key)).length;
  };
}

module.exports = { run, openPoints, solve, parseChoices, encode, attackUsesOf, attackCorpus };
