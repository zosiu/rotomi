const test = require("node:test");
const assert = require("node:assert");
const { createLinker, linkHeader } = require("./links.js");
const { resolveLink } = require("./replay-source.js");

const source = {
  replayUrl: "https://trainingcourt.app/ptcg/logs/ff16c833-0000-0000-0000-000000000000",
  viewerBase: "http://localhost:8000/",
  choices: "3.7.0.0:0,7.4.1.1:10",
  language: "en",
};

test("a link goes to the step, with the replay and the saved choices", () => {
  const url = new URL(createLinker(source).to(7, 4));
  assert.strictEqual(url.origin + url.pathname, "http://localhost:8000/");
  assert.strictEqual(url.searchParams.get("replay_url"), source.replayUrl);
  assert.strictEqual(url.searchParams.get("section"), "7");
  assert.strictEqual(url.searchParams.get("group"), "4");
  assert.strictEqual(url.searchParams.get("choices"), source.choices);
  assert.strictEqual(url.searchParams.has("lang"), false, "English is the default and not in the link");
});

test("the first step has no section or group, as the viewer's own links", () => {
  const url = new URL(createLinker(source).to(0, 0));
  assert.strictEqual(url.searchParams.has("section"), false);
  assert.strictEqual(url.searchParams.has("group"), false);
});

test("another language is part of the link", () => {
  assert.strictEqual(new URL(createLinker({ ...source, language: "de" }).to(1, 1)).searchParams.get("lang"), "de");
});

test("the template has slots that fill into a working link", () => {
  const { template, to } = createLinker(source);
  assert.match(template, /section=\{section\}&group=\{group\}/);
  assert.strictEqual(template.replace("{section}", "7").replace("{group}", "4"), to(7, 4));
});

test("a file in the repo links by its path, for the dev server that serves the repo", { skip: !require("fs").existsSync("replay_fixtures/match_875c8c29.txt") && "replay_fixtures/ is missing (git-ignored)" }, async () => {
  const fromFile = await resolveLink("replay_fixtures/match_875c8c29.txt");
  const url = new URL(createLinker(fromFile).to(7, 4));
  assert.strictEqual(url.searchParams.get("replay_url"), "replay_fixtures/match_875c8c29.txt");
  assert.strictEqual(url.searchParams.get("section"), "7");
});

test("a file outside the repo has no links, and the header says so", async () => {
  const outside = require("path").join(require("os").tmpdir(), "rotomi-outside.txt");
  require("fs").writeFileSync(outside, "Setup\n");
  assert.strictEqual(createLinker(await resolveLink(outside)), null);
  assert.match(linkHeader(null), /No viewer links/);
  assert.match(linkHeader(createLinker(source)), /Viewer link template: http/);
});
