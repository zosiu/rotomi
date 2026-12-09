# Writing a chain by hand: a worked example

This page is for a person, not a model. It shows how to turn a game situation and a question ("which order gives me the better
chance?") into the JSON that `draw_chain` runs, without Claude. The example is a real one: **turn 7 of a replay**, where the
question is whether to play a hand-shuffling Supporter (Judge) *between* two draw effects or to hold it until both draws are done.

For the theory (state, layers, budgets, assumptions) see [chain-engine.md](chain-engine.md). The finished input is
[examples/judge-between-draws.json](examples/judge-between-draws.json). Run it with

```bash
node scripts/run-chain.js mcp/docs/examples/judge-between-draws.json
```

(`--detail` adds the decisions the engine takes, `--raw` prints the full JSON answer. The runner starts the MCP server as a child
process: the same code Claude talks to.)

## 1. The situation

Replay turn 7, you are playing Mega Kangaskhan ex. The goal this turn:

- Kangaskhan has **3 Energy attached**, and
- **hand disruption was played** (Unfair Stamp, Special Red Card or Judge) as insurance.

What you have:

- Hand: Crispin, Ultra Ball, Latias ex, Switch.
- Two draw effects still to use: **Run Errand** (draw 2) and **Fezandipiti's Flip the Script** (draw 3).
- **One Supporter** for the turn: Crispin, Judge or Lillie's Determination.
- Judge and Lillie's Determination shuffle your hand into the deck and draw, so whatever the first draw gave you is lost.
  The *later* draw is the one that keeps its cards.
- Golden Flame (Fire Energy from hand to a benched Pokémon) and Energy Switch (move that Energy to Kangaskhan) are free and do not
  touch the deck: they only have to happen **before** a shuffle.
- Fact: Ruler's Roar showed 4 cards (none Energy). Assume those 4 buried cards are none of the cards you need.

The question for each possible result of the first draw: **play the Supporter now, or hold it until both draws are done, and in
which order do the draws go?** This guide models situation 1: *Run Errand has just shown Judge*.

## 2. The model in one page

Everything you write is one of three kinds of thing.

1. **Piles**: named places for known cards: `hand`, `board`, `discard`, or any name you invent.
2. **One stack**: the unseen cards in random order (your deck plus Prize cards plus anything you cannot see). Drawing is `reveal`
   N cards off the top, then `put` them somewhere. A search or "this card was shown" is a `move` of a *named* card from `stack`
   to a pile. `shuffle_into_stack` of `hand` puts the hand back into the stack and randomises it, which is what Judge does.
3. **Counters** (limits): named numbers for yes/no questions that are not about a card. A counter starts at its `max`, an event
   lowers it with `change_limit`, and a condition or goal reads it with zone `limit_left`.

A chain is a list of **events** in order. An event has optional `when` conditions (if they do not hold at that moment, the event
does not happen) and `actions`. An `optional` event is a **choice**: the engine tries both ways and keeps whichever gives the first
goal the better chance, using only what the player could know at that point. A `once` event fires at most once.

You then give **goals** and get the exact probability. Competing routes go in `alternatives` and are compared on the first goal.

## 3. Translating the situation, step by step

### 3.1 The state before the chain

```json
"deck_size": 32,
"hand": [{"card":"Crispin"},{"card":"Ultra Ball"},{"card":"Latias ex"},{"card":"Switch"}]
```

`deck_size` is the size of the stack, the cards you cannot see (32 here: the deck was 33, and Ultra Ball took the second Mega Rayquaza ex; Judge, shown by Errand, is then moved out of those 32). On a replay, `odds_state` tells you the unseen pool and the unseen
copies of each card. Cards in hand that nothing in the chain reads (Ultra Ball, Latias, Switch) could be left out without changing
any answer.

### 3.2 Facts about the unseen cards

```json
"copies":  [{"card":"Crispin","count":1}, {"card":"Basic Fire Energy","count":4}, {"card":"Energy Switch","count":3},
            {"card":"Judge","count":2}, {"card":"Lillie's Determination","count":2}, {"card":"Unfair Stamp","count":1}],
"in_deck": [{"card":"Basic Fire Energy","count":1}, {"card":"Unfair Stamp","count":1}, {"card":"Judge","count":1}],
"prizes": 3,
"not_in_bottom": [ one entry per card above, each with "depth": 4 ]
```

- `copies`: how many of each card are still unseen (not in hand, board or discard).
- `in_deck`: cards known not to be Prized (seen earlier, shuffled back). `odds_state` reports them when you pass the decklist.
- `prizes`: how many of the unseen cards are face-down Prizes; the engine works out where they could be.
- `not_in_bottom`, depth 4: "the 4 buried cards are none of the cards I need".

State only what is true. A missing fact makes the engine assume the most uniform world.

### 3.3 Which cards the engine tells apart

The engine tracks **at most 8 card names**; every other card is just "some other card". This question reads six (the limit leaves room for Special Red Card, used in the second example file, and one more): Basic Fire Energy,
Energy Switch, Judge, Lillie's Determination, Unfair Stamp, Crispin. Counters do **not** count as names, and neither do cards that
nothing reads. If you need a 9th name, the engine refuses and lists the names it counted: merge cards that the chain never tells
apart (write them `A|B` everywhere) or split the question.

### 3.4 Counters for the goal

The goal "Kangaskhan has 3 Energy **and** disruption was played" combines two things that happen in different events. Make each
a counter:

```json
"limits": [
  {"name": "need",      "max": 1},   // Energy Kangaskhan still needs (here: one more)
  {"name": "disrupted", "max": 1},   // disruption still to be played
  {"name": "win",       "max": 1}    // set to 0 by the final check
]
```

- Energy Switch (or Crispin's attach) spends `need` with `change_limit`.
- Judge or Unfair Stamp spends `disrupted`.
- A last event, `check`, fires only when both are spent, and spends `win`.
- The goal is "`win` has at most 0 left": the check happened.

```json
"goals": [{"card": "win", "atMost": 0, "zone": "limit_left"}]
```

This **win flag** pattern (a final check, a goal on the flag) is how you say "A and B and C" across events. The number of Energy
Kangaskhan needs (`need`) comes from the board: confirm it with `describe_position`.

(Goals on `limit_left` work since a fix on 2026-12-10; before it they were silently read as a card zone and always answered 100%.)

### 3.5 The events

Each step of the plan is one event. Condensed (full text in the example file):

| Event | `when` | What it does |
| --- | --- | --- |
| Errand showed Judge | none | `move` Judge from `stack` to `hand` (the situation we assume), then `reveal 1` / `put` to `hand` for the other Errand card |
| GF | Fire Energy in hand; optional, once | `move` Fire Energy from `hand` to `board` |
| ES | Energy Switch in hand, Fire on board, `need` ≥ 1; once | `move` Energy Switch to `discard`, `change_limit need -1` |
| JudgePlay | Judge in hand | `move` Judge to `discard`, `change_limit disrupted -1`, `shuffle_into_stack hand`, `reveal 4`, `put` to `hand` |
| Stamp | Unfair Stamp in hand; optional, once | same, with `reveal 5` |
| Flip | none | `reveal 3`, `put` to `hand` |
| GF, ES, Stamp again | as above | the free actions are repeated after every draw, so new cards can use them |
| check | `need` ≤ 0 and `disrupted` ≤ 0 | `change_limit win -1` |

Things to notice:

- **A situation is an event, not a probability.** "Errand has just shown Judge" is the first event: Judge is *moved* from the
  stack to the hand, and the second Errand card is a random `reveal 1`. The other situations only change the opening events.
- **Free actions sit after every draw.** Golden Flame and Energy Switch cost nothing, so the chain tries them after each draw,
  before the next shuffle. Each is `once` or guarded by the `need` counter, so it cannot repeat forever.
- **The Supporter slot is a limit.** Every Supporter event carries `"limits": [{"name":"supporter","max":1}]`; they share the one
  slot, so at most one fires.
- **Optional means decision.** In the HOLD line, Judge, Lillie's and Crispin are `optional`: the engine decides, with the cards it
  then holds, which one (if any) to play.
- **Crispin is simplified**: it is modelled as "spends `need`, shuffles the stack" (it searches Energy). Read its card text with
  `lookup_card` and adjust if the details matter to your question.

### 3.6 Two alternatives

- **NOW: Judge between draws**: Errand → free actions → Judge → free actions → Stamp → Flip → free actions → Stamp → check.
- **HOLD: Flip first, then choose**: Errand → free actions → Stamp → Flip → free actions → *then* the Supporter (Judge, Lillie's
  or Crispin, whichever is best) → free actions → Stamp → check.

The state, facts, limits and goals are shared; only `events` differ.

## 4. Run it and read the answer

```text
== NOW: Judge between draws
goal win >= 0 in limit_left: 35.87%
== HOLD: Flip first, then choose
goal win >= 0 in limit_left: 42.91%
```

(The runner prints `>= 0` for an `atMost` goal; the percentage is the real one.)

- **42.91% vs 35.87%.** Both lines are **Exact**: the engine followed every state, so there is no sampling noise. A line marked
  Bounded, Refined or Sampled is not exact and says why.
- Note what the lines are: NOW commits to Judge before Flip; HOLD can pick the best Supporter *after* seeing Flip's cards. Part
  of the gap is that choice. `--detail` lists, for each optional event, the situations the engine met and what it did in each:
  use it to see *why* a line wins before you rely on the number.
- **Warnings are part of the answer.** Here: `Event(s) with probability 0: ES`. That is correct: the first ES needs a Fire on the
  board and an Energy Switch in hand, and only one card was drawn since Judge. The tool reports every event that can never fire,
  because that is usually a mistake in a `when`.

## 5. The other situations

Change only the opening events, keep the rest, rerun:

| Situation | What changes |
| --- | --- |
| 2. Errand showed Lillie's | the first event moves `Lillie's Determination` (not Judge) from the stack to the hand |
| 3. Errand showed Lillie's and a Fire Energy | the first event moves both cards (two `move` actions, no `reveal`) |
| 4. Flip showed exactly Lillie's, a Fire and an Energy Switch | Errand becomes a plain `reveal 2`; Flip becomes three `move`s |

Keep each run small: one question per call.

## 6. Cheat sheet

| I want to say | Write |
| --- | --- |
| draw N | `{"do":"reveal","count":N}` then `{"do":"put","to":"hand"}` |
| a card was shown / found | `{"do":"move","card":"X","from":"stack","to":"hand"}` |
| a card is played | `move` it `from` `hand` `to` `discard` (or `board` if it stays in play) |
| shuffle the hand away and draw N (Judge) | `{"do":"shuffle_into_stack","pile":"hand"}`, then `reveal` N, `put` to `hand` |
| shuffle the stack | `{"do":"shuffle_stack"}` |
| "if X is in hand" | `"when":[{"card":"X","zone":"hand"}]` (zone defaults to hand) |
| a choice | `"optional": true` |
| only once | `"once": true` |
| one Supporter per turn | `"limits":[{"name":"supporter","max":1}]` on every Supporter event |
| "A and B and C" across events | counters: top-level `limits`, `change_limit`, a final `check` event, goal in `limit_left` |
| a card known not to be in the bottom N | `not_in_bottom` with `depth` |

## 7. Common mistakes

- **More than 8 card names.** The engine refuses and lists them. Merge with `A|B` or split the question.
- **Reading a card from the wrong place.** `when` defaults to zone `hand`; a card an earlier event put on the board is no longer
  in the hand.
- **Expecting order to survive a shuffle.** After `shuffle_into_stack`, nothing is known about the top of the stack.
- **Too big a chain.** A run that says "Too many states" is not retried: split it (first call: at most 4 actions).
- **Trusting a number without its warnings.** An event with probability 0 is either a real impossibility or a typo.

## 8. Where this is going

The JSON is verbose on purpose: it is the engine's vocabulary with nothing hidden. A later layer could let you write the plan
in a short readable form, for example

```text
Errand shows Judge
free: Fire -> bench, Energy Switch -> Kangaskhan
play Judge (shuffle hand, draw 4)
...
goal: 3 Energy and disruption played
```

and compile it to the JSON above, with the same runner. Until then: copy
[examples/judge-between-draws.json](examples/judge-between-draws.json), change the opening events, run it.

The same input with **Special Red Card** added (an Item: it needs no Supporter slot and only spends `disrupted`; the 7th name) is
[examples/judge-between-draws-src.json](examples/judge-between-draws-src.json): NOW 40.61% (exact; it may play any Supporter between the draws), HOLD 51.45% (bounded, nothing left out). It
takes about 100 seconds and 1.5 GB: a chain this size is near the engine's budget.

A second, smaller example (hand disruption + Energy; 15.14% vs 6.43%) is in
[examples/hand-disruption.json](examples/hand-disruption.json) and
[examples/hand-disruption-compare.json](examples/hand-disruption-compare.json).
