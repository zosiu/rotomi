const test = require("node:test");
const assert = require("node:assert");
const fs = require("fs");
const os = require("os");
const path = require("path");
const { createBridge } = require("./elm-bridge.js");
const { createCards } = require("./cards.js");

function tmpCache() {
  return path.join(fs.mkdtempSync(path.join(os.tmpdir(), "rotomi-test-")), "cards.json");
}

const switchCard = {
  set: "SVI", "#": "173", name: "Energy Switch", image: "x", subtypes: ["Item"], rule: "Move a basic Energy.",
};
const energy = { set: "SVE", "#": "2", name: "Fire Energy", image: "x", subtypes: ["Basic"] };

// Stands in for pokedata: answers every line it knows, in the API's grouped shape.
function fakeApi(known, calls) {
  return async (lines) => {
    calls.push(lines);
    const trainer = [];
    const en = [];
    for (const line of lines) {
      const [, , set, number] = line.split(" ");
      const card = known.find((c) => c.set.toLowerCase() === (set || "").toLowerCase() && c["#"] === number);
      if (card) (card.set === "SVE" ? en : trainer).push(card);
    }
    return JSON.stringify({ cards: { Trainer: trainer, Energy: en } });
  };
}

test("looks cards up by id, falls back for an unknown energy id, caches the result", async () => {
  const calls = [];
  const cards = createCards(createBridge(), { cacheFile: tmpCache(), fetchLines: fakeApi([switchCard, energy], calls) });
  const refs = [
    { id: "sv1_173", name: "Energy Switch" },
    { id: "sve_2_weird", name: "Basic Fire Energy" },
  ];
  const first = await cards.lookup(refs, "en");
  assert.deepStrictEqual(first.missing, []);
  assert.strictEqual(first.cards["sv1_173"].name, "Energy Switch");
  assert.strictEqual(first.cards["sve_2_weird"].key, "sve|2");

  const before = calls.length;
  await cards.lookup(refs, "en");
  assert.strictEqual(calls.length, before, "second lookup is served from the cache");
});

test("a card the API does not know is reported missing, not dropped silently", async () => {
  const cards = createCards(createBridge(), { cacheFile: tmpCache(), fetchLines: fakeApi([], []) });
  const result = await cards.lookup([{ id: "zz9_1", name: "Nothing" }], "en");
  assert.deepStrictEqual(result.missing, ["zz9_1"]);
});

test("a network failure is returned as an error, with whatever was cached", async () => {
  const cards = createCards(createBridge(), {
    cacheFile: tmpCache(),
    fetchLines: async () => {
      throw new Error("offline");
    },
  });
  const result = await cards.lookup([{ id: "sv1_173", name: "Energy Switch" }], "en");
  assert.strictEqual(result.error, "offline");
  assert.deepStrictEqual(result.missing, ["sv1_173"]);
});

test("a looked-up card carries its brief, made in Elm", async () => {
  const cards = createCards(createBridge(), { cacheFile: tmpCache(), fetchLines: fakeApi([switchCard], []) });
  const { cards: found } = await cards.lookup([{ id: "sv1_173", name: "Energy Switch" }], "en");
  assert.deepStrictEqual(found["sv1_173"].brief, { name: "Energy Switch", category: "trainer", subtypes: ["Item"], rule: "Move a basic Energy." });
});

test("an exact printing (Name SET number) is found by its set and number, cached, and a miss is left out", async () => {
  const calls = [];
  const cards = createCards(createBridge(), { cacheFile: tmpCache(), fetchLines: fakeApi([switchCard], calls) });
  const list = [
    { id: "printing:SVI|173", line: "1 Switch SVI 173", key: "svi|173" },
    { id: "printing:XXX|1", line: "1 Nothing XXX 1", key: "xxx|1" },
  ];
  const first = await cards.lookupPrintings(list, "en");
  assert.strictEqual(first.cards["printing:SVI|173"].name, "Energy Switch");
  assert.strictEqual(first.cards["printing:XXX|1"], undefined);
  const before = calls.length;
  await cards.lookupPrintings([list[0]], "en");
  assert.strictEqual(calls.length, before, "served from the cache");
});
