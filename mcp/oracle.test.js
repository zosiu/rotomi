// An independent check of the draw_chain engine: random small chains are simulated card by card (a real shuffled
// deck, a real hand) with a fixed seed, and the engine's exact answer has to agree within sampling error.
// It shares no code with the engine, so a bug in how the engine merges or counts states (cards lost after a hand reset,
// a changed state key, ...) shows up here even when the engine's own tests were written from the same reading of the rules.
//
// Covered: draw, look at the top n and take some (move from revealed, rest to hand / top / bottom), shuffle, a search that
// ends in a shuffle, a hand reset (shuffle_hand then draw), a hand with cards the chain never names, goals on the hand,
// the board and both together.

const test = require("node:test");
const assert = require("node:assert");
const { connect, chain } = require("./chain-helper.js");

let client;
test.before(async () => { client = await connect(); });
test.after(async () => { await client.close(); });

// Small seeded generator (mulberry32).
function rng(seed) {
  let a = seed >>> 0;
  return () => {
    a = (a + 0x6d2b79f5) >>> 0;
    let t = a;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

function randomCase(seed) {
  const r = rng(seed);
  const int = (lo, hi) => lo + Math.floor(r() * (hi - lo + 1));
  const pick = (list) => list[Math.floor(r() * list.length)];
  const copiesE = int(1, 3);
  const copiesF = int(0, 2);
  const deckSize = int(Math.max(4, copiesE + copiesF + 1), 9);
  // The hand: cards the chain may or may not name. H is never named anywhere in the chain.
  const hand = [];
  for (let i = int(0, 3); i > 0; i--) hand.push(pick(["E", "F", "H", "H"]));
  const events = [];
  const nEvents = int(3, 5);
  let resets = 0;
  for (let i = 0; i < nEvents; i++) {
    const kind = pick(["draw", "draw", "look", "look", "look", "shuffle", "shuffle", "search", "reset"]);
    if (kind === "reset") { if (resets >= 1) { i--; continue; } resets++; }
    if (kind === "draw") events.push({ kind, n: int(1, 3) });
    else if (kind === "look") events.push({ kind, n: int(2, 4), take: int(1, 2), to: pick(["board", "hand"]), rest: pick(["bottom", "bottom", "top", "hand"]) });
    else if (kind === "search") events.push({ kind, card: pick(["E", "F"]) });
    else if (kind === "reset") events.push({ kind, n: int(2, 5) });
    else events.push({ kind });
  }
  const goal = { card: "E", atLeast: int(1, 2), zone: pick(["total", "hand", "board"]) };
  return { seed, copiesE, copiesF, deckSize, hand, events, goal };
}

function engineInput(c) {
  const count = (name) => c.hand.filter((x) => x === name).length;
  const hand = c.hand.map((card) => ({ card }));
  const events = c.events.map((e, i) => {
    const label = `${e.kind}${i}`;
    if (e.kind === "draw") return { label, draw: e.n };
    if (e.kind === "look") return { label, actions: [{ do: "reveal", count: e.n }, { do: "move", card: "E", from: "revealed", to: e.to, count: e.take }, { do: "rest", to: e.rest }] };
    if (e.kind === "shuffle") return { label, actions: [{ do: "shuffle" }] };
    if (e.kind === "search") return { label, actions: [{ do: "move", card: e.card, from: "deck", to: "hand" }, { do: "shuffle" }] };
    return { label, actions: [{ do: "shuffle_hand" }, { do: "reveal", count: e.n }, { do: "rest", to: "hand" }] };
  });
  return {
    deck_size: c.deckSize,
    hand,
    copies: [{ card: "E", count: c.copiesE }, ...(c.copiesF ? [{ card: "F", count: c.copiesF }] : [])],
    events,
    goals: [c.goal],
  };
}

// The same chain played on real cards.
function simulate(c, samples, seed) {
  const r = rng(seed * 7919 + 13);
  const shuffle = (a) => { for (let i = a.length - 1; i > 0; i--) { const j = Math.floor(r() * (i + 1)); [a[i], a[j]] = [a[j], a[i]]; } };
  let hits = 0;
  for (let s = 0; s < samples; s++) {
    let deck = [];
    for (let i = 0; i < c.copiesE; i++) deck.push("E");
    for (let i = 0; i < c.copiesF; i++) deck.push("F");
    while (deck.length < c.deckSize) deck.push("O");
    shuffle(deck);
    let hand = c.hand.slice();
    let moved = 0; // copies of E the chain put on the board
    for (const e of c.events) {
      if (e.kind === "draw") {
        hand = hand.concat(deck.splice(0, e.n));
      } else if (e.kind === "look") {
        const seen = deck.splice(0, e.n);
        let take = e.take;
        const left = [];
        for (const card of seen) {
          if (card === "E" && take > 0) { take--; if (e.to === "board") moved++; else hand.push("E"); } else left.push(card);
        }
        if (e.rest === "top") deck = left.concat(deck);
        else if (e.rest === "bottom") deck = deck.concat(left);
        else hand = hand.concat(left);
      } else if (e.kind === "shuffle") {
        shuffle(deck);
      } else if (e.kind === "search") {
        const at = deck.indexOf(e.card);
        if (at >= 0) hand.push(deck.splice(at, 1)[0]);
        shuffle(deck);
      } else {
        deck = deck.concat(hand);
        hand = [];
        shuffle(deck);
        hand = deck.splice(0, e.n);
      }
    }
    const inHand = hand.filter((x) => x === "E").length;
    const amount = c.goal.zone === "hand" ? inHand : c.goal.zone === "board" ? moved : inHand + moved;
    if (amount >= c.goal.atLeast) hits++;
  }
  return hits / samples;
}

const CASES = 150;
const SAMPLES = 120000;
for (let seed = 1; seed <= CASES; seed++) {
  const c = randomCase(seed);
  test(`engine agrees with a card-by-card simulation (case ${seed})`, async () => {
    const r = await chain(client, engineInput(c));
    assert.ok(!r.error && r.json, `${JSON.stringify(engineInput(c))}\n${r.text.slice(0, 300)}`);
    const exact = r.json.goals[0].probability;
    const sampled = simulate(c, SAMPLES, seed);
    // 5 standard errors of a probability estimate from SAMPLES draws, plus the 4 decimals the engine rounds to.
    const tolerance = 5 * Math.sqrt(0.25 / SAMPLES) + 0.0001;
    assert.ok(Math.abs(exact - sampled) <= tolerance, `engine ${exact} vs simulation ${sampled} (±${tolerance.toFixed(4)})\n${JSON.stringify(engineInput(c))}`);
  });
}
