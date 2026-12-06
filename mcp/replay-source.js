// Turns what the user gives us into { log, choices, section, group }.
// Accepted: a rotomi viewer link (?replay_url=...&section=..&group=..&choices=..),
// a TrainingCourt log link, or a path to a fixture file.

const fs = require("fs");
const path = require("path");
const https = require("https");

const TC_SUPABASE_URL = "https://yuruvpbgsukqiaeduaay.supabase.co";
const TC_ANON_KEY =
  "eyJhbGciOiJIUzI1NiIsInR5cCI6IkpXVCJ9.eyJpc3MiOiJzdXBhYmFzZSIsInJlZiI6Inl1cnV2cGJnc3VrcWlhZWR1YWF5Iiwicm9sZSI6ImFub24iLCJpYXQiOjE3MjM2NDA2MDcsImV4cCI6MjAzOTIxNjYwN30.GtRRwMpiMMmbcpUci9xXqthWhgL5daKvsUZUaRgFPkI";

const TC_LOG = /trainingcourt\.app\/ptcg\/logs\/([0-9a-f-]{36})/;
const cache = new Map();

function get(url, headers) {
  return new Promise((resolve, reject) => {
    https
      .get(url, { headers }, (res) => {
        if (res.statusCode >= 300 && res.statusCode < 400 && res.headers.location) {
          return resolve(get(new URL(res.headers.location, url).toString(), headers));
        }
        let body = "";
        res.on("data", (c) => (body += c));
        res.on("end", () => (res.statusCode === 200 ? resolve(body) : reject(new Error(`HTTP ${res.statusCode} for ${url}`))));
      })
      .on("error", reject);
  });
}

async function fetchTrainingCourt(uuid) {
  const url = `${TC_SUPABASE_URL}/rest/v1/logs?select=log&id=eq.${uuid}`;
  const rows = JSON.parse(await get(url, { apikey: TC_ANON_KEY, Authorization: `Bearer ${TC_ANON_KEY}` }));
  if (!rows.length) throw new Error(`No TrainingCourt log with id ${uuid}`);
  return rows[0].log;
}

async function logFrom(replayUrl) {
  if (cache.has(replayUrl)) return cache.get(replayUrl);
  const tc = replayUrl.match(TC_LOG);
  const log = tc ? await fetchTrainingCourt(tc[1]) : await get(replayUrl, {});
  cache.set(replayUrl, log);
  return log;
}

function int(value) {
  const n = parseInt(value, 10);
  return Number.isFinite(n) && n >= 0 ? n : undefined;
}

async function resolveLink(link) {
  link = link.trim();

  if (!/^https?:\/\//.test(link)) {
    const file = path.resolve(link);
    if (!fs.existsSync(file)) throw new Error(`Not a link and no such file: ${link}`);
    const choicesFile = file.replace(/\.txt$/, ".choices");
    let choices = "";
    if (fs.existsSync(choicesFile)) choices = fs.readFileSync(choicesFile, "utf8").trim().replace(/^choices=/, "");
    // The dev server serves the repository, so a file inside it has an address the viewer can load: its path from the repo root.
    // A file elsewhere has none, so no links can be made for it.
    const relative = path.relative(path.join(__dirname, ".."), file);
    const inRepo = relative !== "" && !relative.startsWith("..") && !path.isAbsolute(relative);
    return { log: fs.readFileSync(file, "utf8"), choices, section: undefined, group: undefined, replayUrl: inRepo ? relative.split(path.sep).join("/") : undefined, viewerBase: viewerBase(), language: "en" };
  }

  if (TC_LOG.test(link) && !/replay_url=/.test(link)) {
    return { log: await logFrom(link), choices: "", section: undefined, group: undefined, replayUrl: link, viewerBase: viewerBase(), language: "en" };
  }

  const url = new URL(link);
  const params = url.searchParams;
  const replayUrl = params.get("replay_url");
  if (!replayUrl) throw new Error("This link has no replay_url parameter, so there is no log to read.");
  return {
    log: await logFrom(replayUrl),
    choices: params.get("choices") || "",
    section: int(params.get("section")),
    group: int(params.get("group")),
    replayUrl,
    // Links back go to the same viewer the link came from.
    viewerBase: url.origin + url.pathname,
    language: params.get("lang") || "en",
  };
}

// Where the viewer lives when the input did not say: ROTOMI_VIEWER_URL, else the local dev server.
function viewerBase() {
  return process.env.ROTOMI_VIEWER_URL || "http://localhost:8000/";
}

module.exports = { resolveLink };
