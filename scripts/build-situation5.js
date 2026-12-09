// Builds mcp/docs/examples/situation5-lantern.json: situation 5 of the turn-7 question (Flip the Script showed Lillie's,
// Adventure Lantern and Energy Switch). Run: node scripts/build-situation5.js
const fs = require("fs");
const mv = (card, from, to) => ({ do: "move", card, from, to });
const draw = (n) => [{ do: "reveal", count: n }, { do: "put", to: "hand" }];
const sup = { name: "supporter", max: 1 };
const free = (k) => [
  { label: `GF${k}`, when: [{ card: "Basic Fire Energy", zone: "hand" }], actions: [mv("Basic Fire Energy", "hand", "board")], optional: true, once: true },
  { label: `ES${k}`, when: [{ card: "Energy Switch", zone: "hand" }, { card: "Basic Fire Energy", zone: "board" }, { card: "need", atLeast: 1, zone: "limit_left" }], actions: [mv("Energy Switch", "hand", "discard"), { do: "change_limit", name: "need", by: -1 }], once: true },
  { label: `SRC${k}`, when: [{ card: "Special Red Card", zone: "hand" }], actions: [mv("Special Red Card", "hand", "discard"), { do: "change_limit", name: "disrupted", by: -1 }], optional: true, once: true },
];
const stamp = (k) => ({ label: `Stamp${k}`, when: [{ card: "Unfair Stamp", zone: "hand" }], actions: [mv("Unfair Stamp", "hand", "discard"), { do: "change_limit", name: "disrupted", by: -1 }, { do: "shuffle_into_stack", pile: "hand" }, ...draw(5)], optional: true, once: true });
const shuffleAway = (label, card, drawn, disrupts, optional) => ({
  label, when: [{ card, zone: "hand" }], optional, limits: [sup],
  actions: [mv(card, "hand", "discard"), ...(disrupts ? [{ do: "change_limit", name: "disrupted", by: -1 }] : []), { do: "shuffle_into_stack", pile: "hand" }, ...draw(drawn)],
});
// Flip showed Lillie's, Lantern, Energy Switch (Lantern is a known unnamed card: deck_size already excludes it); Lantern is played at once.
const prefix = [
  { label: "Flip showed Lillie's + Energy Switch + Lantern; Lantern fetches Fire + Lightning", actions: [mv("Lillie's Determination", "stack", "hand"), mv("Energy Switch", "stack", "hand"), mv("Basic Fire Energy", "stack", "hand"), mv("Basic Lightning Energy", "stack", "hand"), { do: "shuffle_stack" }] },
];
const check = { label: "check", when: [{ card: "need", atMost: 0, zone: "limit_left" }, { card: "disrupted", atMost: 0, zone: "limit_left" }], actions: [{ do: "change_limit", name: "win", by: -1 }] };
const now = [...prefix, ...free(1), shuffleAway("Lillie's now", "Lillie's Determination", 6, false, false), ...free(2), stamp("a"),
  { label: "Errand", actions: draw(2) }, ...free(3), stamp("b"), ...free(4), check];
const hold = [...prefix, ...free(1), stamp("a"), { label: "Errand", actions: draw(2) }, ...free(2),
  shuffleAway("Judge", "Judge", 4, true, true), shuffleAway("Lillie's", "Lillie's Determination", 6, false, true), ...free(3), stamp("b"), ...free(4), check];
const names = ["Basic Fire Energy", "Energy Switch", "Judge", "Lillie's Determination", "Unfair Stamp", "Special Red Card", "Basic Lightning Energy"];
const input = {
  deck_size: 31, hand: [{ card: "Crispin" }], prizes: 3,
  limits: [{ name: "need", max: 1 }, { name: "disrupted", max: 1 }, { name: "win", max: 1 }],
  copies: [["Basic Fire Energy", 4], ["Energy Switch", 3], ["Judge", 2], ["Lillie's Determination", 2], ["Unfair Stamp", 1], ["Special Red Card", 1], ["Basic Lightning Energy", 3]].map(([card, count]) => ({ card, count })),
  in_deck: [{ card: "Basic Fire Energy", count: 1 }, { card: "Unfair Stamp", count: 1 }],
  not_in_bottom: names.map((card) => ({ card, depth: 4 })),
  alternatives: [{ label: "NOW: Lillie's before Errand", events: now }, { label: "HOLD: Errand first, then choose", events: hold }],
  goals: [{ card: "win", atMost: 0, zone: "limit_left" }],
};
fs.writeFileSync(`${__dirname}/../mcp/docs/examples/situation5-lantern.json`, JSON.stringify(input, null, 1));
