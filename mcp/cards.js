// Card text for the MCP tools: ask pokedata.ovh (the same source the viewer uses),
// read the answer through the Elm CardSource decoder, cache on disk.
//
// What to ask for and how to read the answer lives in Elm (src/CardSource.elm),
// reached through the bridge's `cardLines` and `parseCards` requests.

const fs = require("fs");
const os = require("os");
const path = require("path");
const https = require("https");

const ENDPOINT = "https://pokedata.ovh/decklist/";
const CACHE_FILE = path.join(os.tmpdir(), "rotomi-mcp", "cards.json");

function nameKey(name) {
  return name.toLowerCase().replace(/[^\p{L}\p{N}]/gu, "");
}

// pokedata.ovh is sometimes slow (a few seconds, now and then much longer): wait longer, and ask once more when a
// request times out or the connection drops, before giving up.
async function post(lines, lang) {
  try {
    return await postOnce(lines, lang);
  } catch (e) {
    if (/timed out|ECONNRESET|socket hang up/.test(e.message)) return postOnce(lines, lang);
    throw e;
  }
}

function postOnce(lines, lang) {
  const body = new URLSearchParams({ decklist: lines.join("\n"), lang }).toString();
  return new Promise((resolve, reject) => {
    const req = https.request(
      ENDPOINT,
      { method: "POST", headers: { "Content-Type": "application/x-www-form-urlencoded", "Content-Length": Buffer.byteLength(body) } },
      (res) => {
        let data = "";
        res.on("data", (c) => (data += c));
        res.on("end", () => (res.statusCode === 200 ? resolve(data) : reject(new Error(`pokedata answered HTTP ${res.statusCode}`))));
      }
    );
    req.setTimeout(30000, () => req.destroy(new Error("pokedata timed out")));
    req.on("error", reject);
    req.end(body);
  });
}

function createCards(bridge, { cacheFile = CACHE_FILE, fetchLines = post } = {}) {
  let disk = null;

  function loadDisk() {
    if (disk) return disk;
    try {
      disk = JSON.parse(fs.readFileSync(cacheFile, "utf8"));
    } catch (e) {
      disk = {};
    }
    return disk;
  }

  function saveDisk() {
    try {
      fs.mkdirSync(path.dirname(cacheFile), { recursive: true });
      fs.writeFileSync(cacheFile, JSON.stringify(disk));
    } catch (e) {
      // A cache that cannot be written only costs a refetch.
    }
  }

  async function ask(lines, lang) {
    if (!lines.length) return [];
    const body = await fetchLines(lines, lang);
    return (await bridge.ask("parseCards", { body })).cards;
  }

  // refs: [{id, name}]. Returns { cards: {id: card}, missing: [id], error?: string }.
  async function lookup(refs, lang = "en") {
    const cache = loadDisk();
    const unique = [...new Map(refs.map((r) => [r.id, r])).values()];
    const cards = {};
    const todo = [];
    for (const ref of unique) {
      const hit = cache[`${lang}:${ref.id}`];
      // Entries cached before the card's picture address and its brief were kept are fetched again.
      if (hit && hit.brief !== undefined) cards[ref.id] = hit;
      else todo.push(ref);
    }
    if (!todo.length) return { cards, missing: [] };

    let error;
    try {
      const { cards: plans } = await bridge.ask("cardLines", { cards: todo, lang });

      // Round 1: each card by its own id.
      const byKey = new Map();
      for (const card of await ask([...new Set(plans.filter((p) => p.primary).map((p) => p.primary.line))], lang)) byKey.set(card.key, card);
      const retry = [];
      for (const plan of plans) {
        const found = plan.primary && byKey.get(plan.primary.key);
        if (found) cards[plan.id] = found;
        else retry.push(plan);
      }

      // Round 2: what the id could not give: basic Energy by type, anything else by name.
      const second = await ask([...new Set(retry.map((p) => p.fallback.line))], lang);
      for (const plan of retry) {
        const found = plan.fallback.byName
          ? second.find((c) => nameKey(c.name) === plan.fallback.key)
          : second.find((c) => c.key === plan.fallback.key);
        if (found) cards[plan.id] = found;
      }

      for (const ref of todo) if (cards[ref.id]) cache[`${lang}:${ref.id}`] = cards[ref.id];
      saveDisk();
    } catch (e) {
      error = e.message;
    }

    const missing = unique.filter((r) => !cards[r.id]).map((r) => r.id);
    return error ? { cards, missing, error } : { cards, missing };
  }

  // One exact printing per entry: [{ id, line, key }] where `line` is a decklist line with set and number ("1 Metang TEF 114")
  // and `key` is "set|number" in lower case. Returns { cards: {id: card}, error? }.
  async function lookupPrintings(list, lang = "en") {
    const cache = loadDisk();
    const cards = {};
    const todo = [];
    for (const p of list) {
      const hit = cache[`${lang}:${p.id}`];
      if (hit && hit.brief !== undefined) cards[p.id] = hit;
      else todo.push(p);
    }
    if (!todo.length) return { cards };
    try {
      const found = await ask([...new Set(todo.map((p) => p.line))], lang);
      for (const p of todo) {
        const card = found.find((c) => c.key === p.key);
        if (card) {
          cards[p.id] = card;
          cache[`${lang}:${p.id}`] = card;
        }
      }
      saveDisk();
    } catch (e) {
      return { cards, error: e.message };
    }
    return { cards };
  }

  return { lookup, lookupPrintings };
}

module.exports = { createCards, nameKey };
