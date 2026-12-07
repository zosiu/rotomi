# Rotomi

An Elm 0.19.1 web application.

## Prerequisites

- [Elm 0.19.1](https://guide.elm-lang.org/install/elm.html)
- Node.js ≥ 18 (for dev tooling)

## Getting started

```sh
npm install
```

## Development

```sh
npm run dev
```

Starts a live-reloading dev server and opens the app in your browser. The page
reloads automatically whenever you save an Elm file.

## Tests

```sh
npm test           # run once
npm run test:watch # re-run on every file change
```

## Fixture validation

Replay fixture files live in `replay_fixtures/`. The checks are split by whether
they need the network:

| Command | Needs the network | What it checks |
|---|---|---|
| `npm run validate-fixtures` | no | every fixture parses (sections, turns, players, result) |
| `npm run card-count-check:all` | no | every fixture keeps both players at 60 cards after every action group (see below) |
| `npm run solve-choices -- --all [--write]` | no | infers same-name choices ("which Drakloak?") from card-count evidence and saves the provable ones |
| `npm run review-choices` | no | asks the remaining same-name questions one at a time (attachment ones first), saving each answer to `<fixture>.choices` |
| `npm run check-fixtures` | no | the two above together |
| `npm run validate-cards` | yes (card API) | every card id resolves, names match, alternate prints have a picture; regulation-mark report |

Other fixture tools: `npm run fetch-fixture -- <TrainingCourt link>` saves a log into
`replay_fixtures/`; `npm run save-choices -- <fixture.txt> <viewer link | choices>`
saves the same-name choices you made in the viewer (`--merge` keeps earlier ones).

`validate-fixtures` and `validate-cards` accept an optional directory argument
(`node scripts/validate-fixtures.js path/to/other/fixtures`). All of them exit
non-zero on failure, so they can be added to CI; the offline ones can run anywhere.

## Card count check

Verifies that the action-state implementation keeps the card count consistent
throughout a single replay. Both players must always have exactly 60 cards
across deck + prizes + hand + active + bench + attachments + discard + stadium.
The script steps through every action group and stops at the first violation,
printing a per-category breakdown and a link to open that exact moment in the app.

```sh
npm run card-count-check -- replay_fixtures/match_022.txt
```

Every fixture at once (prints only the failures and a summary):

```sh
npm run card-count-check:all
```

Build once, then run repeatedly without recompiling:

```sh
npm run card-count-check:build
node scripts/card-count-check.js replay_fixtures/match_004.txt
node scripts/card-count-check.js replay_fixtures/match_009.txt
```

Pass `--url <replay-url>` to embed a specific hosted URL in the visual link
(defaults to `http://localhost:8000/<path>`, which works when `npm run dev` is
running):

```sh
npm run card-count-check -- replay_fixtures/brickfest.txt \
  --url https://gist.githubusercontent.com/.../brickfest.txt
```

Example output on failure:

```
✗  match_004.txt
  Failed at section 4, group 3
  Action: zosiu played Academy at Night.
  red (zosiu):  deck=45  prizes=6  hand=5  active=1  bench=0  attach=0  discard=3  stadium=1  = 61  ← WRONG (off by 1)
  blue (NoxFoxEX):  deck=30  prizes=6  hand=7  active=1  bench=5  attach=3  discard=8  = 60
  Visual: http://localhost:8000/?replay_url=http%3A%2F%2F...&section=4&group=3
```

## Rules audit (which cards need a `CardKnowledge` entry)

The replay log hides where a card came from when an effect takes it from the discard pile, the deck or another Pokémon (Eelektrik's Dynamotor, Brilliant Blender, Solar Transfer...). Those effects need an entry in `src/CardKnowledge.elm`. The audit reads the text of every Standard card and flags the ones that probably need one, before a replay breaks.

```sh
npm run rules-audit:page     # interactive page at http://localhost:8765 (recommended)
npm run rules-audit          # text report (also saved to scratch/rules-audit.md)
```

The card list (all Standard cards, unique by text, from limitlesstcg.com) is fetched once and saved in `card_data/limitless-standard.json` (gitignored). Later runs reuse it. Standard rotates once a year: after a rotation, run `npm run rules-audit -- --refresh`. The tool prints the file's age and hints when it is older than about 11 months.

**The page** has a **Help** tab (press `?`) that explains the statuses, the buttons, the suggested rules and a way to work through the list. It lists every effect with its status: Candidates (the text looks like it needs a rule, no entry yet), Unclassified (moves cards, no rule matched), Handled structurally (no entry needed: the engine reads the log's own lines for it, e.g. "from your discard pile into your hand"), Covered (an entry exists: once a rule is added it counts as verified, whatever the text suggests), Plain. Each row shows the rule suggested from the text, whether a fixture contains the move, and buttons:

- **Add rule**: a rule picker, a note and a ready-to-paste `CardKnowledge` entry. Marked rows collect in the **Rules to add** category, which is what `rules-audit:apply` writes.
- **Handled**: no entry needed; the card drops out of later runs.
- **Image**: the card picture. This asks pokedata.ovh for that one card on click (nothing is loaded otherwise, and a card is asked for once: the answer is cached on disk). It needs `npm run mcp:build` once (the Elm card reader).
- Keys: `↑`/`↓` move, `a` add a rule, `h` handled, `c` clear, `p` picture, `f` fixture log, `r` open the rule dropdown, `/` search.

**Applying the rules:** stop the page server, then `npm run rules-audit:apply` (`-- --dry-run` previews). It writes every card marked *Add rule* (with a rule picked) into `src/CardKnowledge.elm`, alphabetically by name, checks that the file compiles (restoring it if not) and marks those cards `rule-added`; the next run shows them as Covered. Review the diff and run `npm run card-count-check` on a replay that uses the card.

Decisions save to `scripts/rules-audit-decisions.json` (local working state, gitignored: the lasting result of a decision is the entry in `CardKnowledge.elm`). Without the server, `npm run rules-audit -- --html` writes `scratch/rules-audit.html`; decisions then stay in the browser, so use its Export button. The pictures need the server.

Fixtures (`replay_fixtures/`) are read by Elm once per file and kept in `card_data/fixture-positions.json` (by content hash), so a start only reads new or changed fixtures. Hand-made test replays (`dummy_*`, `cond_*`, `test_*`) are skipped: only real games count. After changing the replay parser, run `npm run rules-audit -- --force` to re-read all of them. Rows for cards that appear in a fixture show the log lines (collapsed; click the heading or press `f`), linked to that moment in the viewer (dev server on port 8000).

Options: `--only unverified|stale|unclassified|plain` (`plain` = nothing to add), `--category <Rule>`, `--offset N --limit N` for batches. Suggestions come from phrases in the card text (`src/RuleAudit.elm`), so they are hints to check against the card, never automatic edits.

## Fetching fixtures

To save a TrainingCourt replay as a fixture file:

```sh
npm run fetch-fixture -- https://trainingcourt.app/ptcg/logs/<uuid>
```

An optional second argument overrides the output filename (default: `match_<first-8-chars-of-uuid>.txt`):

```sh
npm run fetch-fixture -- https://trainingcourt.app/ptcg/logs/<uuid> match_my_game.txt
```

The script fetches the log from Supabase, parses it with `Replay.parse`, prints a
summary (players, turn count, any warnings), and saves it to `replay_fixtures/`.

Build once, then run repeatedly without recompiling:

```sh
npm run fetch-fixture:build
node scripts/fetch-fixture.js https://trainingcourt.app/ptcg/logs/<uuid>
node scripts/fetch-fixture.js https://trainingcourt.app/ptcg/logs/<uuid> match_other.txt
```

## Build

```sh
npm run build
```

Produces an optimised `elm.js` alongside `index.html`.

## Deployment

The app is automatically built and deployed to **GitHub Pages** on every push
to `main` via the [deploy workflow](.github/workflows/deploy.yml).

Live URL: `https://zosiu.github.io/rotomi/`

## MCP server

`mcp/` holds a local MCP server so Claude can read a replay (positions, review, draw odds, legal actions). Setup and tools: [mcp/README.md](mcp/README.md).
