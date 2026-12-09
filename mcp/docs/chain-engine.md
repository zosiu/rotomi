# The chain engine: mental model and workings

`draw_chain` (and `check_plan.odds`, `draw_odds` with facts) all end in one engine, `src/Chain.elm`. This page says what it
models, how a question becomes a computation, how the answer is got, and what it cannot do. The tool-facing vocabulary
(actions, zones, limits) is in the `draw_chain` section of `README.md`; this page is the "why" behind it.

## 1. What the engine answers

> Starting from this position, a list of events happens in order, each changing the state the next one sees. What is the chance
> that the end state satisfies a goal, and, where an event is a choice, which choice is best?

It is exact probability over the cards the question names (not a simulation) as long as the chain fits the budget; when it
does not, it says so and gives bounds or a labelled estimate (section 6).

The engine knows **no card and no game rule**. A model (Claude) reads each card's text and writes it as plain state changes.
Everything card-specific lives in that translation; everything below is generic bookkeeping about cards moving between
containers. This is deliberate: a new card needs no engine change, and the same engine models things that are not Pokémon at
all.

## 2. The mental model

### Containers

The state is made of exactly two kinds of container, plus a staging area.

| Container | What it is | Order | Contents |
| --- | --- | --- | --- |
| **Pile** | A named bag. `hand`, `board`, `discard` always exist; any other name is created on first use or declared in `piles` | none | known cards (counted by name) and a size |
| **Stack** | One ordered deck | yes, partly known | unseen cards in random order, plus **blocks** the chain placed on its top or bottom |
| **Hidden part** | Optional part of the stack: the Prize cards | none | known cards the chain put there, plus unknown ones |
| **`revealed`** | Staging: cards just revealed, not yet placed | none | whatever the last `reveal`s showed |

Nothing is special about `hand`, `board` or `discard` inside the engine: they are piles that happen to exist at the start
because the position has cards there. Declaring `piles` lets a question carry extra zones (a Lost Zone, an attacker's own
Energy, the opponent's hand if the question is only about it).

### The stack

The stack is the part that needs care, because draws are random and order matters only sometimes.

- The **unknown middle** is the unseen pool (deck + Prize cards + hidden opponent hand cards, see `Odds.poolOf`) in uniformly
  random order. A draw from it is hypergeometric over what is left.
- A **block** is a set of cards the chain put on the top or bottom (`put` / `move` to `stack_top`, `stack_bottom`). Cards in a
  block are in random order among themselves; a single card is a block of one. A draw reaches blocks in order: top blocks
  first, then the unknown middle, then bottom blocks. This is what makes "put 3 on the bottom" remembered: later reveals see
  the middle first and only reach those 3 when the middle runs out.
- `shuffle_stack` dissolves every block into the middle. `shuffle_into_stack` first adds a whole pile (the hand, say) to the
  stack, then shuffles.
- **Facts** (`in_top`, `not_in_bottom`, `known_top`, ...) describe stretches of the stack the log or a card effect pinned down.
  They are kept as *regions*: "this stretch holds at least one X among its first 3 cards". Region bookkeeping is the most
  intricate code in the engine (`REGIONS` in `Chain.elm`); it exists so a Roar that showed 4 cards can say "no Energy among
  them" without enumerating decks.
- `sure` cards are known to be in the stack at random places (`in_deck`, cards put back by a shuffle): never Prize cards. Every
  other unseen copy might be Prized.

### The hidden part (Prize cards)

Prize cards are face down: some are known to the chain (put there by an action, or given as `prized`), the rest are unknown.
`reveal` from `hidden` turns over N cards of it, **uniformly at random among all hidden cards, known ones included**. It is not
"known first". The unknown ones are random cards of the unseen pool that are not `sure` to be in the stack.

Assumption: the Prize cards are a uniformly random part of the unseen pool. After a search that found a card the
approximation is slightly off. The engine also *knows* what the hidden cards are, so a choice made after touching them can
peek; the answer warns when that happens.

### Names are what the engine tracks

Counting every card in a 60-card deck would be hopeless, so the engine tracks only **named cards**: names that some event or
goal mentions. Every other card is "other": counted, never distinguished. A chain may mention at most 8 distinct names (enforced); every extra action multiplies the work, so keep chains short (see the budget advice in the tool description). Two refinements keep the count down:

- Names always written together as `A|B` (in every condition, goal and move) are merged into one name automatically.
- A card a `when` only reads from a pile the chain never writes to (Mega Rayquaza ex on the board for Ruler's Roar) is read
  as it was at the start and not tracked.

### Events, conditions, goals

An **event** is `{when, actions, optional?, once?, limits?, repeat?}`. It *fires* when every `when` condition holds and its
limits have uses left; then its actions run in order. If conditions fail, nothing happens (the state is unchanged and the
chain moves on). Two automatic conditions: a `move` out of a pile needs that card in the pile, and `remove_any` needs that
many cards in its pile. A move out of the stack (a search) has no such condition: the stack is searched, and the chance the card
is there is part of the probability.

A **condition** is `{card(s), atLeast, atMost, zone}`: the number of copies of those names in a zone lies in the range.
Zones are `<pile>`, `moved:<pile>` (what the chain put there: pile now minus pile at the start), `size:<pile>` (unnamed total),
`stack_top` / `stack_bottom` (goals only: among the first `depth` cards, which includes chain-placed blocks), `stacked`,
`revealed`, `offer_pending`, `limit_left`. A list of zones sums them.

A **goal** is a condition evaluated on the end state. The first goal is what optional events optimise; the others are
reported under that same policy.

### Limits and once

A **limit** is a number of uses left, stored per name. An event that carries it needs at least one use left and uses one when it
fires. The name has no meaning to the engine ("supporter", 1 for the once-per-turn Supporter rule; "metal-maker", 3 for three
Abilities). `change_limit` adds or takes uses (never below zero); the `limit_left` zone reads the count. `once` is a separate
mark keyed by the event's label.

### Choices: `optional`, `choose`, `choose_order`

- An **optional** event is a decision point: play it or skip it. The engine picks, in every state, whichever gives the first
  goal the higher chance, and reports the decisions (`decisions`: situation, how likely, chance if played, chance if skipped).
  The decision uses only what the state holds (the player sees the same state, with the hidden-part caveat above).
- **`choose`** (last action of an event, with `options`) is for picking among cards just revealed. The server rewrites it as:
  the event plus `offer_revealed` (keep the revealed cards, mark an offer pending), then one optional event per option that
  needs `offer_pending` and starts with `close_offer`, then a default event for "no pick". The engine only knows
  `offer_revealed` / `close_offer`; "choose" is server sugar.
- **`choose_order`** is a set of actions the player may play in any order, each at most once. The server expands it into one
  pass per action (`optional`, `once`) repeated as many times as there are actions, so every order is one path through the
  layers, and `playbookOf` turns the decisions into a playbook. It is always exact unless sampling is forced.

## 3. How a question becomes a computation

```
tool call (JSON)                         mcp/server.js
   zod schema, choose/choose_order expansion, cases, factsRequest
        |
        v
Elm worker (state-export-elm.js)         src/StateExport.elm   decoders -> Odds.RawEvent / Need / Facts / RawPile
        |
        v
Odds.chainOddsWith                       src/Odds.elm
   - position -> pool (deck, prizes, hidden hand), unseen counts by name
   - facts -> sure / prized / top / bottom / regions
   - compileEvent: RawAction -> Chain.Action, + automatic conditions
   - starting piles (hand, board, discard, declared piles)
   - model warnings (reveal never placed, multi-use limit without change_limit, ...)
        |
        v
Chain.runWith                            src/Chain.elm
        |
        v
JSON answer (goals, events, decisions, size, method, warnings)
```

`Odds` is the only module that knows Pokémon (decklists, positions, card names, what "hand" means). `Chain` receives piles,
a stack description and events, and nothing else.

## 4. How the exact answer is computed

### Layers and states

The chain is a list of events. The engine builds **layers**: layer *i* holds every distinct state reachable before event *i*
with its probability. Expanding a state through an event gives the set of outcome states (a reveal of 4 cards from the
middle branches over which names appeared and how many; non-random events give one outcome).

States are **interned by a compact text key** (section 7): two histories that end in the same piles, stack blocks, `gone` counts, prized block and
limit counters are one state with summed probability. This merging is what keeps the chain tractable. The key layout is described in section 7.

### Optional events: backward induction

Reaching the last layer, each state's value is the probability its goals hold (for the first goal, and the others reported
alongside). Going backwards, a state at an optional event takes the better of "fire" and "skip" for the first goal; non-optional
events average over their outcomes. The best choice per state is recorded and aggregated into `decisions`. Because the choice is
made per *state* (not per hidden future), the policy is one a player could follow.

### Key projection (liveness)

The same state differs by things nothing later will read: how many Fire Energy are in the discard after the last event that
looks there, a limit counter no later event carries. Before building layer *i*, the engine computes a **mask**: which names in
which piles are still read by events *≥ i* or the goals, which limit counters are live, whether each pile's size is told.
Everything dead is folded into "other" in the key, so histories that differ only there merge. A pile's size is told only if a
later `size:` condition reads it, it is shuffled into the stack, or `remove_any` removes from it. Masks differ between layers; a state that
passes through an event unchanged is re-interned under the next layer's key. `ROTOMI_PROJECT=0` turns this off to check that
projection never changes an answer (verified on the golden corpus).

### Budgets

`maxStates` 5,000,000 and `maxTransitions` 3,000,000 (`exact_transitions` can lower the latter). A `choose_order` that needs more
is refused ("Too many states"); other chains degrade as in section 6.

## 5. Reading the answer

- `goals[i].probability`: the chance (exact, or the floor / estimate, see `method`). `expectedCopies` for the condition's names.
- `events[i].probabilityItHappens`: the chance the event fired. 0 means its `when` can never hold: usually the wrong zone, a name with no
  copies, or an earlier event that never happens. The server flags it.
- `decisions` / `playbook`: for each optional event, the situations, their probabilities, whether to play, and the chance after.
  A row with `hopeless` is a branch where the goal cannot be reached.
- `size`: states / transitions per layer. Where a chain grows is visible here.
- `warnings`: model-shape warnings (a `reveal` nobody places; several uses of a limit with cards put into play and no
  `change_limit`), fact inconsistencies, names with no copies.

## 6. When the chain is too big

`simulate: auto` (default) tries exact first, then:

1. **Bounded**: follow the most probable states exactly until the transition budget is used; leave the rest out. `probability`
   is a floor (left-out mass counts as failure), `atMost` a ceiling (counts as success), `lostMass` the gap.
2. **Refined**: if the gap exceeds `max_bounds_width` (0.1), sample paths starting from the left-out states (weighted by
   their probability) and play them with the exact run's policy. `probability` is the followed part plus the sampled part;
   `floor` and `atMost` still hold; `standardError` is small because only the left-out share is sampled.
3. **Sampled**: if most of the mass was left out, sample the whole chain. At an optional event both options are played out many
   times from that state and the better average wins. That is a strategy a player could follow, but because the choices come from
   noisy playouts the result sits 1 to 4 points below the true best chance although its standard error is small. Do not rank
   alternatives by less than about 5 points when one is sampled.

`simulate: never` restores exact-or-refuse; `bounds` never samples; `always` samples only (diagnosis).

## 7. Assumptions

Everything the answer relies on, in one place. If an assumption does not hold for your question, the number is exact for a game that
is not the one being played. "Model" assumptions are about the cards and the game; "representation" assumptions are limits the
implementation takes advantage of (and enforces, or checks).

### Model assumptions (probability)

1. **The unseen cards are in uniformly random order.** Deck, unknown Prize cards and the opponent's hidden hand cards form one pool;
   a draw is hypergeometric over it. Information that is not given as a fact (a search the log did not show, a shuffle that was not
   perfect) is ignored.
2. **The Prize cards are a uniformly random part of that pool.** Known prized cards (`prized`, or put there by an action) stay
   where they are. After a search found a card the approximation is slightly off.
   **"None of these is among the last N" (`not_in_top` / `not_in_bottom`) and the draws before it.** The stretch is a random part of
   the pool that must hold none of the listed cards, so a draw from the pool that comes first is not a plain hypergeometric draw:
   it is weighted by how likely the stretch is to come out clean afterwards (`Chain.regionTilt`: Bayes, `choose(allowed, N) /
   choose(pool, N)`). Verified against brute-force enumeration (a Judge that cannot be among the last 4 is in the first 8 with
   14/29, not 46.9%), also with Prize cards and with known-in-deck cards. Exact when every entry has one depth and the region has no
   `in_top`/`in_bottom` requirement; with mixed depths the stretch is told only once the draws reach it (the answer warns), and a
   named search (`move` from `stack`) does not feel the fact. A card the chain names but the fact does not list may be in the stretch.
3. **Facts are believed as given and are never derived from each other.** `in_deck`, `prized`, `in_top` ... each say what they say;
   the engine checks that they can hold together (enough copies, enough places) and refuses if not, and warns when the
   decklist cannot hold them.
4. **Cards are told apart by name only.** Two cards with the same name are the same card; names not mentioned in the chain are one
   undifferentiated "other".
5. **A search finds the card unless every copy left is hidden or Prized.** The player always picks the card they want; a copy in a
   known block is found for certain.
6. **A choice sees the state, not the future.** An optional event, a `choose` pick and a `choose_order` step are decided from the
   state reached (all piles, the known part of the stack, revealed cards), maximising the first goal. The hidden part is the one
   place where the engine knows more than a player (it knows what is face down): a choice made after touching it can peek, and
   the answer warns.
7. **`remove_any` removes cards the goal does not care about.** Pile sizes still count afterwards.
8. **Every shuffle is written.** The engine never shuffles on its own; the known top and bottom blocks stay until a
   `shuffle_stack` / `shuffle_into_stack`.
9. **Revealed cards left at the end of an event go back on top** (as one block: random order among themselves), unless an offer is pending.
10. **The chain is the whole story.** No opponent model, no turn structure, no damage or coin flips, no per-Pokémon structure
    (the board is one pile unless you declare piles for it). Anything outside the chain is computed elsewhere and combined by you.
11. **The translation is right.** The answer is exact for the chain as written. Warnings catch common shape mistakes
    (a reveal nobody places; several uses of a limit with cards put into play and no `change_limit`; events that can never happen;
    names with no copies), not wrong card readings.

### Representation limits (what the implementation exploits)

| Limit | Why it holds | Used for | Enforced |
| --- | --- | --- | --- |
| At most **8 tracked names** (`Counts.maxSlots`) | A chain's goal reads a handful of cards; more makes the state space explode anyway | counts are a fixed vector of 6 Ints (`src/Counts.elm`): read and written by position, no tree, no string compare; one character per name in a state key; a reveal's outcomes are enumerated over at most 6 counts | error before running (`slotted`) |
| A pool, a pile or a number in a key below **30,000** | A deck has 60 cards | every count and size is one character in a state key (`code`: number + 16384) | error before running (`maxKeyNumber`) |
| **Layout fixed per layer** | the mask of a layer says which names and piles are told | a key has no names, separators between numbers or zero entries: only the characters that can differ | by construction |
| **At most 5,000,000 states and 3,000,000 transitions** | memory and time (a transition is a state-key build plus Dict work) | the exact run stops, leaves the least likely states out and reports bounds | `maxStates`, `maxTransitions` |
| **Names are renamed to slots** before the run | the engine reads counts by position | `Chain.slotted` renames every tracked card name (facts, piles, events, goals, regions, labels) to a slot name (`Counts.slotName i`, a character no card name has). Cards the chain does not track have no slot: they are counted as "other", except one a `when` only reads from a pile nothing writes to, which is read from the starting piles | by construction |
| Pile and limit names and labels are short strings | chosen by the author | the only strings kept in a key are once-marks (`once` labels), which are rare | none needed |

### State keys (how states are told apart)

A state's key is one string of characters. Per layer, the mask says which tracked names are live (some later event or goal reads
them, a bit set over the slots) and, per pile, which of those are told and whether the size is. The key is, in order: the mask tag; revealed cards; each
non-empty pile (its character, then (name, count) pairs for live names with a nonzero count, then its size if the size is live);
the `gone` counts; once-marks; the counters of cards taken from the middle and Prize cards turned over; the known `sure` block; the
`prized` block; the top blocks; the bottom blocks. A block is (name, count) pairs, the unnamed count (plus dead names folded in), the
number of hidden cards, and its two region lists. Separators are characters below 256, every number is a character above 16000, so a
key has exactly one reading and two states share a key exactly when they agree on everything a later event or goal can see.

### Counts as fixed-width vectors

Every container that holds copies of tracked names (a pile, a block of the stack, the revealed cards, the `gone` counts, the
unseen pool) holds a `Counts`: a record of eight Ints, one per slot. Compared with a `Dict String Int` per container this removes the
tree walk and string comparison from every read and write, and a copy of a block is a small flat record instead of a tree. The
cost is the eight-name ceiling, which was already the engine's limit (`slotted` refuses a ninth name with the list of names counted).

Measured, on the engine's own heavy chains (same answers to every digit; golden corpus unchanged):

| Step | `r33b` 250k transitions | heavy chain `31`, 3M transitions | peak memory |
| --- | --- | --- | --- |
| digits-and-commas keys, `Dict String Int` counts | 7.5 s | 46.4 s | 826 MB |
| compact character keys | 5.8 s | 37.5 s | 807 MB |
| + counts as fixed vectors | 3.5 s | 26.5 s | 759 MB |

Memory is dominated by the states and their transitions, not by keys or counts, so it moved little.

## 8. What the engine does not do

- **Opponent play, the turn structure, damage, coin flips, per-Pokémon Energy**: outside the chain (see assumption 10).
- **Derive facts**: say each one you know.
- **Judge a card's text**: the model translates; verify with `lookup_card`.
- **Exact answers for any size**: past the budget you get bounds or an estimate and the answer says which.

## 9. Where things live

| Concern | File |
| --- | --- |
| Tool schema, descriptions, `choose` / `choose_order` / `cases` expansion, playbook | `mcp/server.js` |
| JSON decoding | `src/StateExport.elm` (`chain`) |
| Pokémon side: pool, facts, translating raw actions, automatic conditions, warnings, result JSON | `src/Odds.elm` |
| The engine: state, actions, conditions, layers, backward induction, projection, sampling | `src/Chain.elm` |
| Engine tests | `tests/ChainTest.elm` |
| End-to-end tests and regression corpus | `mcp/server.test.js`, `mcp/golden.test.js` + `mcp/golden/cases.json` |
| Hand-written walkthrough for human users, runnable examples, runner | `mcp/docs/chain-by-hand.md`, `mcp/docs/examples/`, `scripts/run-chain.js` |
| Test helper for the old terse vocabulary | `mcp/legacy-chain.js` (tests only) |

### Adding an action

1. Add the constructor to `Action` in `Chain.elm`, handle it in `runAction` (and in the sampler's counterpart), in
   `describe` if it should show in situation text, and in the renaming/merging helpers (`rnList`-style) if it names cards.
2. If it reads or writes a pile or a limit, teach `maskBefore` / `pilesUsed` what it reads, or projection will hide state it needs.
3. Add its raw form to `Odds.compileEvent` and the zod enum in `server.js`; document it in `README.md`.
4. Add an engine test in `tests/ChainTest.elm`. Run `elm-test`, `npm run mcp:build`, `npm run mcp:test`; if a golden value changes,
   check with `ROTOMI_PROJECT=0` that the change is real and not a projection bug.

### Verifying a change

`elm-test` (engine and unit), `npm run mcp:build && npm run mcp:test` (end to end, golden corpus: every goal chance, event
chance and decision mass must hold). The decision mass check compares the full decision lists (`detail: true`); the default
answer cuts each decision to 12 situations.
