// A picture of a position: the SVG comes from Elm (src/BoardImage.elm), the card art is
// downloaded here and embedded as data: URIs, so the saved SVG is one standalone file.

const crypto = require("crypto");
const fs = require("fs");
const https = require("https");
const os = require("os");
const path = require("path");

const CACHE_DIR = path.join(os.tmpdir(), "rotomi-mcp", "pictures");
const DEFAULT_OUT_DIR = path.join(__dirname, "out");

function download(url, redirects = 3) {
  return new Promise((resolve, reject) => {
    https
      .get(url, (res) => {
        if (res.statusCode >= 300 && res.statusCode < 400 && res.headers.location && redirects > 0) {
          res.resume();
          return resolve(download(new URL(res.headers.location, url).toString(), redirects - 1));
        }
        if (res.statusCode !== 200) {
          res.resume();
          return reject(new Error(`HTTP ${res.statusCode}`));
        }
        const chunks = [];
        res.on("data", (c) => chunks.push(c));
        res.on("end", () => resolve({ body: Buffer.concat(chunks), type: res.headers["content-type"] || "" }));
      })
      .on("error", reject)
      .setTimeout(15000, function () {
        this.destroy(new Error("timed out"));
      });
  });
}

function mimeOf(type, url) {
  if (/webp/.test(type) || /\.webp$/.test(url)) return "image/webp";
  if (/png/.test(type)) return "image/png";
  return "image/jpeg";
}

// The card server answers an unknown card with a placeholder of exactly this size.
const PLACEHOLDER_BYTES = 20526;

// url -> data: URI, cached on disk. Null when the picture cannot be had.
async function pictureData(url, cacheDir = CACHE_DIR) {
  const file = path.join(cacheDir, crypto.createHash("sha1").update(url).digest("hex"));
  try {
    const hit = JSON.parse(fs.readFileSync(file, "utf8"));
    return hit.data;
  } catch (e) {
    // not cached
  }
  try {
    const { body, type } = await download(url);
    if (body.length === PLACEHOLDER_BYTES) return null;
    const data = `data:${mimeOf(type, url)};base64,${body.toString("base64")}`;
    try {
      fs.mkdirSync(cacheDir, { recursive: true });
      fs.writeFileSync(file, JSON.stringify({ data }));
    } catch (e) {
      // an unwritable cache only costs a download
    }
    return data;
  } catch (e) {
    return null;
  }
}

async function inBatches(items, size, fn) {
  const out = [];
  for (let i = 0; i < items.length; i += size) out.push(...(await Promise.all(items.slice(i, i + size).map(fn))));
  return out;
}

// cards: { id: ApiCard } from cards.lookup. Returns { id: data URI } for the cards whose picture could be had.
async function cardPictures(bridge, cards, options = {}) {
  const ids = Object.keys(cards);
  const urls = await bridge.ask("pictureUrls", { cards: ids.map((id) => ({ id, name: cards[id].name, image: cards[id].image || "" })) });
  const data = await inBatches(ids, 8, async (id) => {
    const { small, full } = urls[ids.indexOf(id)];
    if (!small) return null;
    return (await pictureData(small, options.cacheDir)) || (full && full !== small ? pictureData(full, options.cacheDir) : null);
  });
  const out = {};
  ids.forEach((id, i) => {
    if (data[i]) out[id] = data[i];
  });
  return out;
}

// The Energy type icons the picture draws on attached Energy: { "icon:fire": data URI }.
async function energyIcons(bridge, options = {}) {
  const urls = await bridge.ask("energyIcons", {});
  const keys = Object.keys(urls);
  const data = await inBatches(keys, 8, (key) => pictureData(urls[key], options.cacheDir));
  const out = {};
  keys.forEach((key, i) => {
    if (data[i]) out[key] = data[i];
  });
  return out;
}

function save(buffer, name, outDir = process.env.ROTOMI_OUT_DIR || DEFAULT_OUT_DIR) {
  fs.mkdirSync(outDir, { recursive: true });
  const file = path.join(outDir, name);
  fs.writeFileSync(file, buffer);
  return file;
}

module.exports = { cardPictures, energyIcons, pictureData, save, PLACEHOLDER_BYTES };
