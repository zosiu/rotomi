const test = require("node:test");
const assert = require("node:assert/strict");
const { applyToSource } = require("./rules-audit-apply.js");

const source = `module X exposing (entries)

entries : List Entry
entries =
    [ { name = "Beta"
      , appearsAs = PlayedTrainer "Beta"
      , rule = DiscardsFromDeck
      , note = "b"
      }
    , { name = "Delta"
      , appearsAs = PlayedTrainer "Delta"
      , rule = DiscardsFromDeck
      , note = "d"
      }
    ]

rulesOf = 1
`;
const trainer = (name, text = "Text.") => ({ key: name, e: { name, source: "trainer", subtype: "Item", move: "", text }, rule: "ShufflesFromDiscard", note: "" });
const names = (src) => [...src.matchAll(/\{ name = "([^"]*)"/g)].map((m) => m[1]);

test("adds an entry in alphabetical place", () => {
  const r = applyToSource(source, [trainer("Charlie")]);
  assert.deepEqual(names(r.source), ["Beta", "Charlie", "Delta"]);
  assert.deepEqual(r.added, ["Charlie"]);
  assert.match(r.source, /appearsAs = PlayedTrainer "Charlie"\n      , rule = ShufflesFromDiscard\n      , note = "Text\."/);
});

test("a new first entry takes the list opening and the old one becomes a normal entry", () => {
  const r = applyToSource(source, [trainer("Alpha")]);
  assert.deepEqual(names(r.source), ["Alpha", "Beta", "Delta"]);
  assert.match(r.source, /entries =\n    \[ \{ name = "Alpha"/);
  assert.match(r.source, /    , \{ name = "Beta"/);
});

test("a new last entry goes before the closing bracket", () => {
  const r = applyToSource(source, [trainer("Zeta")]);
  assert.deepEqual(names(r.source), ["Beta", "Delta", "Zeta"]);
  assert.match(r.source, /      }\n    \]\n\nrulesOf/);
});

test("an entry that already exists is skipped; several are added in order", () => {
  const dup = { ...trainer("Beta"), rule: "DiscardsFromDeck" };
  const r = applyToSource(source, [dup, trainer("Zed"), trainer("Cee")]);
  assert.equal(r.skipped.length, 1);
  assert.deepEqual(names(r.source), ["Beta", "Cee", "Delta", "Zed"]);
});

test("quotes in a note are escaped; a move becomes UsedMove", () => {
  const move = { key: "Mon|Hit", e: { name: "Mon", source: "attack", subtype: "Basic", move: "Hit", text: 'Say "hi".' }, rule: "CountersOnBench", note: "" };
  const r = applyToSource(source, [move]);
  assert.match(r.source, /UsedMove \{ pokemon = "Mon", move = "Hit" \}/);
  assert.match(r.source, /note = "Say \\"hi\\"\."/);
});

const withTargets = source.replace("rulesOf = 1", `targetEntries : List TargetEntry
targetEntries =
    [ { name = "Beta"
      , appearsAs = PlayedTrainer "Beta"
      , target = CountersOnBench
      , note = "b"
      }
    ]

rulesOf = 1`);

test("a target goes into targetEntries with `target =`, a rule into entries", () => {
  const target = { ...trainer("Alpha"), rule: "CountersOnActive" };
  const r = applyToSource(withTargets, [target, trainer("Gamma")], ["CountersOnActive", "CountersOnBench"]);
  assert.deepEqual(r.added, ["Alpha", "Gamma"]);
  const [entriesPart, targetsPart] = r.source.split("targetEntries : List TargetEntry");
  assert.deepEqual(names(entriesPart), ["Beta", "Delta", "Gamma"]);
  assert.deepEqual(names(targetsPart), ["Alpha", "Beta"]);
  assert.match(targetsPart, /\[ \{ name = "Alpha"\n      , appearsAs = PlayedTrainer "Alpha"\n      , target = CountersOnActive/);
  assert.doesNotMatch(entriesPart, /target =/);
});

test("a decision with a rule and a target writes one entry in each list", () => {
  const withTargets = source + `
targetEntries : List TargetEntry
targetEntries =
    [ { name = "Zeta"
      , appearsAs = PlayedTrainer "Zeta"
      , target = OnePokemon
      , note = "z"
      }
    ]
`;
  const t = { ...trainer("Charlie"), rule: "AttachesFromBoard", target: "FromActive" };
  const r = applyToSource(withTargets, [t], ["FromActive", "OnePokemon"]);
  assert.match(r.source, /name = "Charlie"\n      , appearsAs = PlayedTrainer "Charlie"\n      , rule = AttachesFromBoard/);
  assert.match(r.source, /name = "Charlie"\n      , appearsAs = PlayedTrainer "Charlie"\n      , target = FromActive/);
  assert.equal(r.added.length, 2);
});

test("a combo rule is written as one entry", () => {
  const t = { ...trainer("Charlie"), rule: "Combo [ DiscardsFromDeck, DiscardsFromBoard ]" };
  const r = applyToSource(source, [t], ["FromActive"]);
  assert.match(r.source, /appearsAs = PlayedTrainer "Charlie"\n      , rule = Combo \[ DiscardsFromDeck, DiscardsFromBoard \]/);
});
