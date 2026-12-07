# How Rotomi reads a replay log

The game log says **what** happened ("zosiu attached Basic Fire Energy to Mega
Rayquaza ex on the Bench") but rarely **where a card came from**, **which of two
same-name Pokémon** is meant, or sometimes even **which player** did it. Rotomi
rebuilds the board by filling those gaps with rules. This document lists what is
inferred, the default for each gap, and what overrides the default.

Everything that needs the *name of a card* lives in one file,
`src/CardKnowledge.elm`. Everything generic lives in `src/Enrich.elm`. The
trackers in `src/Main.elm` (hand, deck, discard, attachments, …) only apply the
moves `Enrich` emits; they know no card names.

## 1. Pipeline

```
Replay.parse                 split into sections (setup / turns / checkups)
  → Enrich.groupSection      group top-level lines with their detail lines,
                             then stitch back lines the log scatters (§4)
  → Enrich.enrichGroup       per group, in this order:
        normalise*           fix who did what (§3)
        resolveTargets       which Pokémon instance each line means (§5)
        movesForGroup        where each card moved (§2)
        effects, problems    cards leaving Pokémon, warnings
  → trackers                 hand / deck / discard / prizes / attachments /
                             stadium / damage / conditions
```

`enrichStep` carries the state forward one group at a time (the "known" state:
instances on the board, hand, discard, attachments, stadium, …), so every
inference sees the board *as it was before the group*.

**Lookahead.** A few effects are only worded in the group *after* the one they
change, so `enrichStepAhead` (and the card-count check) also pass the following
group (`Context.nextGroup`). Today's one use: a knocked-out Pokémon's attached
cards that the log does not list in the knock-out but moves to the hand in the next
group (Huntail's Energy, "into your hand instead of the discard pile") are kept
off the discard pile (`keptAfterKnockOut`). Card counts are checked after every
group, so those cards must exist somewhere between the knock-out and the later
line. Use the lookahead before adding a card rule when the log already shows the
destination.

## 2. Where did the card come from? (moves)

Each group yields a list of **moves**: `player, cards, count, from zone → to
zone, inferred`. A move is flagged `inferred` when the log did not state the
zone. Zones: hand, deck, discard, prizes, active, bench, buried (a
pre-evolution under a Pokémon), stadium, unknown.

| Log says | Default assumption | Overridden when |
|---|---|---|
| "drew N cards" | deck → hand (cards named only for the recorder) | – |
| "played <trainer>" | hand → discard | the trainer is the Stadium in play being *used* (id-less line) → no move |
| "played <Pokémon>" | hand → bench/active | setup: first Active play also takes 6 prizes from the deck |
| "attached <energy/tool>" | hand → Pokémon | `AttachesFromDiscard` / `AttachesFromBoard` (card knowledge). **From the deck, structurally, when the same player's group also logs "shuffled their deck" or "shuffled their cards"**: a search or look-at-the-top effect ends with that shuffle, so no card entry is needed (Joltik *Jolting Charge*, Crispin, Metang *Metal Maker*, Mega Rayquaza ex *Ruler's Roar*). Whatever the source: Trainer, attack or Ability. Not claimed: an attach with no shuffle in the group |
| "evolved A to B" | B from hand, A buried under it | **B from the deck, structurally, when the same player's group also logs "shuffled their deck"** (a search ends with it: Grand Tree, Technical Machine: Evolution) |
| "discarded <card>" (named) | checked in this order: **top line** → hand; `DiscardsFromDeck` → deck; the card is the Stadium in play (or the group is a stadium play) → stadium → discard; the card is the known **top of the deck** → deck; the card is in the tracked hand → hand; the player's hand has **cards the log never showed** (an opponent's hand, an unseen draw, a mulligan) → **hand**; otherwise (the whole hand is known and the card is not in it) → **deck, flagged inferred** | – (the order above *is* the override chain). A discard is far more often from the hand than off the deck, so the hand is the default and the cards that discard from the deck are the flagged exceptions |
| "discarded N cards" | hand → discard | `DiscardsFromDeck`; `DiscardsFromOpponentHand` |
| "shuffled N cards into deck" | hand → deck | checked in this order: `ShufflesOpponentBench` (detail line) → the opponent's benched Pokémon plus everything attached/under them; Pokémon **ability** group (a benched Pokémon shuffling itself, plus its buried pre-evolutions) → board → deck; `ShufflesFromDiscard` → discard → deck; cards the player doesn't hold but has **attached** to a Pokémon → off that Pokémon → deck; otherwise hand → deck |
| "moved X to <slot>" followed by "moved Y to their deck/discard" (Ditto's Surprisingly Transform, Transformation Tome) | `pairSwaps` joins the two lines into one `Transformed`: **the same Pokémon instance** takes the new card (slot, attached cards and damage stay; the old card's pre-evolutions go away). The old card goes to a pile and the new one comes out of that same pile: the deck for Ditto, the discard pile for Tome | – |
| "moved X to hand" | discard → hand when the card is in the discard, else a Pokémon bounced off the board | `ReturnsFromBoardToHand`: the Pokémon **and its attached cards** (or just attached Energy, Wally's Compassion) come off the board |
| "moved X to the discard pile" (named) | read as a discard (see above) | – |
| "took N Prize cards" + "A card was added to hand" | prizes → hand | late/early lines regrouped, see §4 |
| Stadium play | hand → stadium | Legendary Stadium halves, §6 |
| "took a mulligan" | whole current hand → unknown, then 7 unknown cards back into the hand | – (unnamed redraw: see "Hidden hands") |
| lone "A card was added to X's hand" (no prize group) | unknown → hand, flagged inferred | merged into the prize group when one is nearby, §4 |
| "drew N and played them to the Bench" | deck → bench | – |
| "put a card on top of the deck" | hand → deck | the card is remembered as the deck top (used by the discard rule above) |
| a card named without an id ("played Academy at Night.") leaving the hand | the id is taken from the matching card the player is known to hold | – |

### Hidden hands
The recorder's hand is always known. The opponent's is mostly *unknown slots*.
Removing a card from a hand takes: the card with that id → a known card with the
**same name** (energies and trainers are interchangeable whatever their id) → one
unknown slot. Adding unnamed cards adds unknown slots.

**A card entering the recorder's hand without a name is flagged** as a problem
("a line is probably credited to the wrong player"), except in Setup: a
mulligan redraw is logged without its cards, and that clears up as the game goes on.

## 3. Who did it? (attribution fixes)

The log sometimes credits lines to the wrong player. Rules, applied before moves:

- **Using the Stadium in play** (id-less "played Artazon."): everything it causes
  is reattributed to the player who used it.
- **Discards/knock-outs naming the wrong owner** (`correctDiscardOwners`): if the
  named Pokémon isn't on that player's field but is on the other player's, the
  line is moved to the other player.
- **Multi-player draws and shuffles** (e.g. Judge, Unfair Stamp, `correctGroupPlayers`):
  when both players draw/shuffle, the log puts both under the card player's name;
  the lines are reassigned by evidence (revealed cards ⇒ the recorder; the
  attached/discarded Pokémon owner; the other player otherwise). A group with a
  *single* draw or shuffle is trusted as logged (e.g. Energy Recycler, Dudunsparce).
- **Devolve owners** (`correctDevolutionOwners`: the owner is taken from the Pokémon the card devolved from) and **turn-header players** ("[playerName]'s Turn" with an
  unfilled template: taken from who acts first, else alternating).
- **Iono-style "each player shuffles their hand"** (Iono, Judge, Unfair Stamp,
  Team Rocket's Archer): both players' shuffles and draws are credited to the card
  player. Recognised structurally from the log (two "shuffled their hand" lines in
  one group, `Enrich.isBothHandsShuffleGroup`), then fixed by the rule above: a draw
  that *shows its cards* is the recorder's; one that doesn't is the opponent's.
- **Angelite (`ShufflesOpponentBench`)**: "shuffled 2 cards into their deck" is
  credited to the attacker but the cards are the *opponent's*.
- **Legendary Stadium halves**, §6.

## 4. Regrouping scattered lines

Done in `Enrich.groupSection`, so group numbers agree everywhere:

- a prize taken is followed by one "added to hand" line per card (only lines of the player who took it join the group: the opponent's draw in between stays where it is); a first such
  line may come **before** "took N Prize cards", and the rest may come **later**
  after other events (e.g. a knock-out): they are gathered into the prize group
  until the count is met
- a knock-out is followed by top-level discard lines for its attached/underneath cards
- an attack that also hits another of the opponent's Pokémon (Shadow Bullet, Cruel
  Arrow, Night Joker) is followed by a separate top-level "took N damage" line on
  the *opponent's* side: it joins the attack's group (`Enrich.absorb`), whichever
  card it is. The defender's own damage and weakness are on the attack line, and
  recoil is on the attacker's side, so neither is mistaken for it. A saved choice
  for such a line is keyed by its new position (`section.group.line.role`), inside
  the attack's group
- the two halves of a Legendary Stadium (§6)

## 5. Which Pokémon? (same-name targets)

"X took 60 damage" names a card, not a Pokémon. With two copies in play the log
doesn't say which. Rotomi picks a **guess** (usually the first copy in
Active-then-bench order) and, when it can't rule a copy out, records an
**ambiguity** (a *choice point*) the user can decide.

Which lines are examined (`roleInfos`), and the board they look at:

| Line | Candidates restricted to | Board used |
|---|---|---|
| attach "on the Bench" / "in the Active Spot" | bench copies / the Active copy | after the group |
| evolve, devolve | by the stated position; a devolve must have the target card right under it | at that line |
| attack's named defender | the Active copy | after the group |
| "took N damage" | anywhere, but **bench only** when it follows an attack whose defender is that player (the defender's own damage is already in the attack line) | after the group |
| poison checkup damage | the Active copy | after the group |
| heal | anywhere | after the group |
| placed damage counters | anywhere, **Active only** (target `CountersOnActive`) or **bench only** (target `CountersOnBench`) | after the group |
| moved damage counters | source must carry ≥ count×10 damage; the destination can't be the same Pokémon | after the group |
| switch / promote to Active | bench copies | at that line |
| "X was discarded from Pokémon" | copies that hold that card | at that line |
| N cards discarded from a Pokémon (and knock-outs) | copies that hold the listed cards; for a knock-out, copies whose attached cards are all among the listed ones and whose listed cards are all attached or underneath (else just "all attached are listed") | at that line |

Narrowing steps run in order (position → held cards → damage → devolve target →
exclusion); **each step is skipped if it would leave no candidate**, so a
narrowing can never make a line unresolvable. For held cards, "every listed card
is on the copy" is tried before "any listed card is".

A choice is offered only if **two or more distinct candidates remain**. Copies are
*indistinguishable* (one option) when they share: Active-vs-bench, the same
pre-evolutions **by name**, the same attached cards **by name** (including cards
earlier lines of the same group just attached), and the same damage.

Which copy a line means can often be settled from later evidence, without asking:
`npm run solve-choices -- --all [--write]` replays every open question with each
candidate and keeps one only if it makes the replay strictly better (it gets
further, or has fewer warnings; ties are decided by the Energy check: an attacker
holding fewer Energy than the same attack was ever used with in other fixtures is
suspect). Ties stay open: the card count cannot see them (for example which of two
copies holds an attachment that never matters). `npm run review-choices` asks those
one at a time, attachment questions first, and saves each answer. The MCP tool
`solve_choices` does the first part for one replay.

Decisions:
- Stored in the URL (`choices=section.group.line.role:instance`, line 0 = the top
  line, details 1-based; role 0/1 for two-target lines) and, for fixtures, in
  `replay_fixtures/<name>.choices` (`npm run save-choices`).
- A saved choice whose instance **did not exist before the group** (e.g. it was
  shuffled away in an earlier turn, the log being read differently when the choice
  was made) is ignored and the guess stands.
- A moved **energy's source** ("attached … " by Energy Switch, Handheld Fan, Volt
  Cyclone…) is a separate choice (`attachSourceChoices`) asked before where it
  went; the receiving Pokémon can't be the only holder of that energy.

Card-specific overrides that remove the question, from `CardKnowledge.targetEntries`
(*targets*: a separate table and type from the rules in §7): `NewestCopy` (Ruler's
Roar → the copy played last), `OnePokemon` (Delightful Kiss: only the first attach
is asked; later ones follow it, also when you decided the first), `CountersOnActive`
/ `CountersOnBench` (where placed damage counters can land). These only spare the
user a question: without them the replay still works, it just asks.

Matching rules: Pokémon are matched by **id** (to tell copies apart); energies,
tools and trainers are matched by **name**.

## 6. Legendary Stadiums (two halves)

Log: `attached (half 2) to (half 1)` with no position, then `played (half 1) to
the Stadium spot`; leaving: `discarded (half 1)` and `(half 2) was discarded from
<player>'s (half 1)`. Rotomi treats the halves as **one stadium of two cards**:
the attach is read as the half being played, both are merged into one group,
the "discarded from" line is read as leaving the stadium zone, the stadium counts
as 2 cards, they are drawn side by side (card-number order, shared border) and
either half opens both in the overlay. The paired names are in
`CardKnowledge.isPairedStadium`.

## 7. Card knowledge table (`CardKnowledge.entries`)

One entry per card (name, how the log shows it, one rule, a note quoting the
card). The entries themselves are the list of which cards have which rule: read
`CardKnowledge.entries` (alphabetical), not this document, so the two cannot drift
apart. The rules and what they mean (also documented on the `Rule` type):

| Rule | Meaning |
|---|---|
| `AttachesFromDiscard` | … from the discard pile |
| `AttachesFromBoard` | … moved from another Pokémon |
| `ShufflesFromDiscard` | shuffled cards come from the discard |
| `ReturnsFromBoardToHand` | Pokémon + attachments, or just attached Energy, leave the board |
| `DiscardsFromDeck` | discards come off the deck |
| `DiscardsFromOpponentHand` | discards are the opponent's hand |
| `PlaysTwoCopies` | Playing the card also takes a second copy (matched by name) from the hand into the discard pile: "You must play 2 Transformation Tome cards at once", though the log shows one played card |
| `PlaysFromDiscard` | Pokémon put into play (Bench or Active Spot) come from the discard pile, though the log words it as a draw ("drew X and played it to the Bench") |
| `DiscardsFromHand` | discards are from the player's own hand (the default, written out for combos; never suggested) |
| `DiscardsFromBoard` | a discarded Pokémon in play leaves the board, not the hand (never suggested) |
| `PutsOnDeckFromDiscard` | a card put on top of the deck comes from the discard pile |
| `Combo [..]` | several of the above at once |
| `ShufflesOpponentBench` | opponent's bench Pokémon + everything under/on them go to their deck |

**Rules are the priority: without one the replay gets a card's source or destination
wrong.** Targets are a different, nice-to-have kind of knowledge with their own type and
table (`Target` in `CardKnowledge.targetEntries`): `NewestCopy` (goes to the last
copy played), `OnePokemon` (all attaches go to one Pokémon), `FromActive` (the moved
Energy leaves the Active attacker; goes with `AttachesFromBoard`), `CountersOnActive` /
`CountersOnBench` (where placed damage counters land). They say *which Pokémon* an
effect lands on, not where cards come from, and are a convenience: without them the
replay still works and just asks the user which copy was meant. The audit lists them
after the rules (the "Targets (nice to have)" category, and a separate group in the rule
picker), and `rules-audit:apply` writes them into `targetEntries`. `NewestCopy` and
`OnePokemon` are never suggested from text: add those by hand.

**Combos**: a card that does several of these at once gets `Combo [ ... ]` as its rule, and everything reads the
parts as if each had its own entry. Misty's Psyduck's Flustered Leap is
`Combo [ DiscardsFromDeck, DiscardsFromBoard, PutsOnDeckFromDiscard ]`: it discards the bottom card of the deck
(deck → discard), discards itself and what is on it (board → discard, so it leaves play) and puts itself on top of
the deck (discard → deck). A combo is read in order: the n-th discard bullet of the group follows the n-th discarding rule of the combo
(`DiscardsFromHand`, `DiscardsFromOpponentHand`, `DiscardsFromDeck`, `DiscardsFromBoard`; the last one covers any
further bullets). Mega Scrafty ex's Outlaw Leg is `Combo [ DiscardsFromOpponentHand, DiscardsFromDeck ]`: the first
discard is the opponent's hand, the second the top of their deck. Rules of other kinds still apply to the whole group.
In the audit an existing combo shows as one "has Combo [..]" tag, and a new one is made by picking Combo as the rule and choosing its parts in order (`rules-audit:apply` writes the `Combo`); combos are never suggested.

Not in the table, because the engine reads them from the log itself: attaching
from the deck and evolving from the deck (see §2: the group's own shuffle line), discarding from the hand
(the default, §2), "each player shuffles their hand" (§3), shuffling your own hand into your deck (the default of "shuffled N cards into their deck", §2), putting cards from your hand into your deck and then searching for as many (Perrin: the shuffle line is hand to deck, the draw line deck to hand), "moved to hand" from
the discard pile, and an Ability that shuffles its own Pokémon away. `npm run
rules-audit:page` lists the Standard cards whose text suggests an entry is still
missing, and says which of these structural readings it counts on.

How an entry is found: each entry's `appearsAs` is matched against a group's
**top line** only: `PlayedTrainer name`; `UsedMove {pokemon, move}` (both must
match, since different Pokémon share move names); `UsedMoveByAny move` (a move
granted by a Tool, e.g. "Evolution"); `Activated name` ("X was activated"). One
card can have several entries: a Pokémon whose two moves both need a rule (Landorus, Lycanroc), or an effect that needs a rule and a target (two tables). Every rule in the table is read in `Enrich`; `AttachesFromBoard` means
the energy leaves another Pokémon holding it (with the `FromActive` target: the Active attacker).

To support a new card: add an `Entry` (never guess the card text — quote it),
reuse a rule if one fits, otherwise add a rule and handle it in `Enrich`
(search for the constructor), then add a test in `tests/EnrichTest.elm`.

## 8. What the logs lack (summary)

- the **source zone** of almost every card (hand vs deck vs discard vs board)
- **which same-name copy** a line means
- **card names for the opponent's** hidden cards (draws, hand discards)
- correct **player attribution** in multi-player effects (Iono, Angelite, stadium use)
- **ordering**: prize lines scattered around other events
- **what moves along with a Pokémon** (its attachments and pre-evolutions) when it is shuffled/bounced
- the **mulligan redraw** contents (unknowable; clears up as the game goes on)
- the **id** of the same card: different printings of one energy have different ids

## 9. Card data and images

Card data, pictures and regulation marks come from the card API at
`pokedata.ovh` (`src/CardSource.elm`). The app asks for **every card in the
replay in one POST** when it loads (one line per card, `1 X <set> <number>`; the
name is ignored when the set and number are known), so the cache is complete
from the start. Each log id is turned into a request line like this:

1. **Alias table first** (`src/CardIdAliases.elm`, generated by
   `node scripts/build-card-aliases.js`): PTCG Live stores alternate prints under
   ids of its own (`svalt_113`, `mealt_1`), which the API echoes back but does not
   accept as a set code. An id with an entry is translated (`svalt_113` = `SVE 2`)
   and the original id is never sent. Hand-placed entries go in the script's
   `MANUAL` list.
2. Otherwise the **log set id is sent as it is** (`sv8-5`, `me2-5`, `mebsp` are all
   accepted), the special-print suffix (`_ph`, `_sph`, `_mph`) dropped.
3. Anything the API could not place is asked for again: a **basic Energy by type**
   (`SVE 1`–`8` are the eight basics) or **anything else by name alone** (the same
   card, possibly another printing). Until the answer arrives, or if it never
   does, a basic Energy shows the picture of its type.

Card text arrives with markup and placeholders (`<i>`, `{ex}`, `v_atk`, `{R}`);
`CardSource.sanitiseText` cleans them. The card's **regulation mark** is kept in
the card data (not shown yet). `npm run validate-cards` reports the marks of
the cards in each fixture so problems with cards out of rotation can be told from
the rest: a **Pokémon's mark is that of its exact printing**; a **Trainer or
Special Energy** is legal while any printing is, so its mark is its **newest
printing in the Standard sets**, found by name in an index of those sets' cards
(built once a week into the temp folder, or with `--refresh-standard`; the API
cannot be asked for "the newest printing" by name). Basic Energy never counts as
out of Standard.

## 10. Checking your work

- `npm test` — Elm unit tests + URL-param tests
- Offline (no network): `npm run check-fixtures` runs both of these.
  - `npm run validate-fixtures` — every fixture parses (sections, turns, players, result)
  - `npm run solve-choices -- --all` / `npm run review-choices` — settle the
    same-name guesses (§5) so that every fixture carries correct choices
  - `npm run card-count-check:all` — replays every fixture and requires both players'
    cards to total 60 after **every** group, printing only the failures.
    For one fixture: `node scripts/card-count-check.js replay_fixtures/<name>.txt` (or
    `npm run card-count-check -- …`), which also lists problems and guessed
    ambiguities. A failure points at the exact group; usually either a missing card
    rule (§7) or a wrong same-name guess (§5).
- Needs the card API: `npm run validate-cards` — every card id in every fixture resolves
  (by id, through the alias table, or by fallback), alternate prints have their own
  picture, plus the regulation report

## 11. The MCP server

`mcp/` is a local MCP server that exposes this pipeline (positions, move ledger, log views, card text) to Claude, plus draw odds and a rules-based legal-action list. Its logic lives in Elm (`src/StateExport.elm` and friends) and reads the same enriched replay as the viewer, so a fix to anything above shows up there after `npm run mcp:build`. See `mcp/README.md`.
