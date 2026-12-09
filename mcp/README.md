# rotomi MCP server

A local [MCP](https://modelcontextprotocol.io) server that lets Claude read a rotomi replay. Paste a viewer link and ask: *what is the position, was this move correct, what are my odds of drawing X, walk me through turn 5, what else could I have played*.

What it gives Claude: the board at any step, a step-by-step review of what changed, the log (timeline, search, full text), the card text, draw odds from a decklist you paste, the rules (as a document), a rules-based list of the legal actions before a move, and pictures of positions and "what if" alternatives for you to look at.

What it cannot do: replays are the recorder's view, so the opponent's hand and both deck orders are unknown. Card effects are free text and are not executed: there is no rules engine, and anything that depends on a card's text is labelled `check-card-text`, never silently allowed or dropped. See [Limits](#limits).

## Setup

Needs Node.js ≥ 18 and Elm 0.19.1 (see the root README). From the repo root:

```bash
npm install          # the MCP SDK and zod are in package.json
npm run mcp:build    # builds mcp/state-export-elm.js (generated, git-ignored); rerun after changing src/
```

**Claude Code** picks the server up from `.mcp.json` in the repo root; start `claude` in the repo and approve it. Or register it yourself:

```bash
claude mcp add rotomi -- node /absolute/path/to/rotomi/mcp/server.js
```

**Claude Desktop**: add to its config (`claude_desktop_config.json`):

```json
{ "mcpServers": { "rotomi": { "command": "node", "args": ["/absolute/path/to/rotomi/mcp/server.js"] } } }
```

The server is started by the client and reads the built Elm file when it starts, so **restart it after `npm run mcp:build`** (in Claude Code: `/mcp`, or start a new session), or Claude keeps using the old logic. Check it is the current one by asking for a tool's newer parameters, or run `node --test mcp/*.test.js`.

Environment variables: `ROTOMI_VIEWER_URL` (address used for links back to the viewer), `ROTOMI_OUT_DIR` (where pictures go, default `mcp/out/`).

## Example prompts

- *"Describe the position at <link> and tell me whether the Energy Switch was a good play."*
- *"Summarise this game from <link>: who took the prizes and when did the game turn?"*
- *"Review turn 7 of <link> and compare each move with what else was possible. Show me the board for your best alternative to step 7.4."*
- *"At <link>, here is my list: … What are my chances of drawing a Boss's Orders or Iono within the next 3 cards?"*

## Tools

| Tool | For |
| --- | --- |
| `describe_position` | The board, hands, log lines, card text and the options before one step |
| `timeline`, `search_log`, `get_log` | Navigate the game: one line per step, find a moment, a turn's full text |
| `review_range` | A stretch step by step: what each step changed, optionally with the options before each move |
| `legal_actions` | What the rules allowed right before a step, and whether the move played was among it |
| `check_plan` | A line of several moves in one turn, each checked against what the earlier ones used up |
| `draw_odds` | Draw chances from a pasted decklist |
| `odds_state` | The position as pool, zones, unseen copies and facts for the odds tools |
| `draw_chain` | Odds for a chain of events where each draw changes what comes next |
| `chain_job` | The answer of a `draw_chain` that was still calculating: wait for it, or cancel it |
| `render_position` | A picture of a position, or of an alternative with edits (for you, not Claude) |
| `lookup_card`, `get_rules` | Card text; the rules document |
| `solve_choices` | Which same-name Pokémon a line means, worked out from card-count evidence (for fixture maintenance) |

### `describe_position {link, section?, group?, lang?}`

`link` is one of:

- a rotomi viewer link (`…?replay_url=…&section=7&group=4&choices=…`): the position and your saved choices come from the link;
- a TrainingCourt log link (position 0 unless `section`/`group` are given);
- a path to a fixture file such as `replay_fixtures/match_875c8c29.txt` (its `.choices` file is used if present).

Returns JSON: `position`, `players`, `recorder`, `step` (log lines, card moves, problems, ambiguities), `board` per player (Active, Bench, evolution stacks, attached cards, damage, conditions, hand, deck, discard, prizes) and `stadium`.

For a player's move it also has `optionsBeforeThisStep`: one line of what the rules allowed right before the step (the `legal_actions` options in compact form, `?` = depends on card text) and the move played with `(listed)` / `(NOT listed …)` / `(hand not fully known)`. It is left out for steps that are not a move (setup, result).

**Tutoring.** `tutoring.searches` lists the cards a player took from their deck **by choice** up to this step: a deck-to-hand move whose source card's text says to search the deck (or look at the top cards and take some). Each entry: `position`, `player`, `source`, `kind` (`search` or `look-at-top`), `count`, `cards` (names the log shows, or `null` when only the count is known) and `possiblyDisruptedBy` (later steps that shuffled the hand into the deck or discarded 3+ cards from it). A search is strong information about a hidden hand, so Claude is told to assume the opponent holds what they fetched unless disrupted. It relies on card text, so a draw by a card whose data is missing is not listed.

Card text: the answer also has `cardText`, one entry per card that appears anywhere in the position (HP, type, weakness/resistance, retreat, abilities and attacks with full text, Trainer rules text, regulation mark). `cardTextMissing` lists ids the card database did not know; `cardTextError` appears if the database could not be reached (the board is still returned). `lang` (`en` default, also `de es fr it ptbr`) picks the text language.

### Odds without a replay

`draw_odds` and `draw_chain` do not need a link. For a situation described in words (a hypothetical, or a game that is not in a log) leave `link` out and give `deck_size`, `hand`, `in_play`, `discard` and the facts (`prizes`, `prized`, `in_deck`, `in_top`, `known_top`, `copies`, ...). Example: *"21 cards in my deck, 3 are Metal Energy, I have two Metal Maker Metang to use; which route gives me the better chance?"* becomes one `draw_chain` call with `deck_size: 21`, `copies: [{card: "Metal Energy", count: 3}]` and the two routes as `alternatives`. The server instructions tell Claude to use them for any such question, link or not.

### Plans and legal actions without a replay

`check_plan` and `legal_actions` also work with no link. Leave `link` out and describe your turn: `active` and `bench` (each `{card, attached, damage, evolved_from, conditions, came_this_turn}`), `hand`, `discard`, `stadium`, `turn_number` (the game's turn count, 1 = the first player's first turn), `going_first`, and what the turn already used (`energy_attached`, `supporter_played`, `stadium_played`, `retreated`). The same rules check run on that state, with card text looked up by name. `check_plan.odds` then uses the same board, hand and discard, so one call says whether a line is legal and how likely it is. Card names must be exact; Claude asks which printing you mean when it matters.

Architecture: the replay log (`Replay`, `StateExport`), the game state (`Position`) and the rules (`LegalActions`, `PlanCheck`) are separate. `Situation` builds a `Position` and a `LegalActions.Turn` from a description, exactly as the replay side does from a log, so the rules code never knows where its input came from.

### `odds_state {link, decklist?, player?, section?, group?}`

The position as input for the odds tools. Returns the `pool` (deck size, unknown Prize cards, hidden hand), what is in the `hand` (known cards by name, the unknown count), in `board` (every card in play, including attached cards and evolution stacks), the `stadium` (your own Stadium in play, every half) and in the `discard`, with a decklist the `unseenCopies` of each card, and `facts`: only what the log really shows (the number of Prize cards, a card known to be on top of the deck after a "put on top"). Nothing is guessed. Face-down Prize cards have no identity in the log, so known Prize cards come from you ("I checked my Prizes at the first search and remember X, Y, Z"), which Claude passes as `prized`; effects that reveal Prize cards are not handled yet. Claude is told to call it before any odds question, add what it knows from card effects (a card put on the bottom, "a Pokémon is in the top 6", known Prize cards) to `facts`, and pass the object as `facts` to `draw_odds`, `draw_chain` or `check_plan.odds`. Fields given next to `facts` are added to it.

### `draw_odds {link, decklist?, targets, draws?, facts?, player?, section?, group?}`

Chances of drawing cards from the position in `link`, for a 60-card decklist you paste.

- `decklist`: one `count name [set number]` per line, as exported by PTCG Live (`4 Boss's Orders SVI 172`); section headers (`Pokémon: 12`), `Total Cards:` lines and `#` comments are ignored. The same card on two lines (two printings) is merged.
- `targets`: card names; `Ultra Ball|Nest Ball` means any of those cards.
- `draws`: how many cards from the top of the deck (default 1, 2, 3, 5, 7, 10).
- `player`: `red` (the recorder, default), `blue`, or a player name. For the opponent pass **their** decklist; their hidden hand counts as unseen.

Per target and number of draws you get P(at least one), P(exactly k), the expected copies, plus the chance that at least one copy, or all copies, are among the Prize cards.

How it is computed: unseen cards = decklist minus everything the player has seen (Pokémon in play with their evolution stack and attached cards, the known hand, the discard pile, the Stadium), matched by **name** because printings differ. Those unseen cards are in the deck, the Prize cards or the opponent's hidden hand, and nothing says which, so the top n cards of the deck are a uniform random n-subset of them: P(at least one) = 1 − C(M−K, n) / C(M, n) with M = unseen pool and K = unseen copies. Ignored: information from searches and shuffles (a card put on top, a search that failed on purpose).

`warnings` appear when the numbers do not agree: a list that is not 60 cards, a seen card missing from the list (wrong deck?), or when decklist minus seen cards does not equal deck + prizes + hidden hand. Then the odds are approximate; Claude is told to report them.

**With facts** (`in_top`, `not_in_top`, `in_deck`, `prized`, `known_top`, `copies`, ... see the Facts paragraph under `draw_chain`) the same answer is computed by the chain engine, exactly for what is known, and the decklist is optional. The Prize statistics and the hypergeometric formula are then not used.

Try: *"At <link>, here is my list: … What are my chances of drawing a Boss's Orders or Iono within the next 3 cards, and how likely is it that they are prized?"*

### `draw_chain {link, decklist?, events | alternatives, goals, facts?, include_hand?, player?, section?, group?}`

For the model behind this tool (containers, layers, projection, budgets, approximations) see `mcp/docs/chain-engine.md`. To write a chain yourself, without Claude, follow the worked example in `mcp/docs/chain-by-hand.md` (run it with `node scripts/run-chain.js <file.json>`; examples in `mcp/docs/examples/`).

`draw_odds` answers for a fixed number of draws from the current pool. A **chain** is different: every event changes the state the next one sees. Cards are drawn, searched, put back, discarded or attached, and a draw can unlock the next event ("how likely is it that this turn plays out as planned?"). `draw_chain` follows the state through the chain **exactly** (every way the cards can fall, not a simulation).

**Claude does the translation.** The tool knows no card. Claude reads each card's text and writes down what it does as plain state changes, then reports the probability with the assumptions it made. The state is made of two kinds of containers. **Piles** are named bags of known cards with no order: `hand`, `board` (in play) and `discard` always exist, and you can declare more in `piles` (`[{name, cards: [{card, count}]}]`: a Lost Zone, a second player's hand, a separate attacker) or move cards into a new name. **The stack** is one ordered deck, with an optional **hidden** part (the Prize cards). Plus `revealed`: the cards just revealed, before they are placed. A pile you never mention costs nothing.

The deck is the unseen cards in random order (deck + prizes + hidden hand), **except** the blocks the chain itself puts on its top or bottom. Those are remembered: a draw takes the unknown middle first, and when that runs out it reaches the bottom blocks in order. A `shuffle_stack` forgets them. A block of several cards is in random order among itself; a single card is a block of one.

Each event has `actions`, in order:

| `do` | Meaning |
| --- | --- |
| `reveal` | Look at `count` cards: from `stack_top` (default), `stack_bottom`, or `hidden` (turn over cards of the hidden part: uniformly random among its cards, known ones included). Random like a draw, or known where an earlier action put them. They wait in `revealed` |
| `put` | Everything still revealed goes to `to`: a pile, `stack` (shuffled in), `stack_top`, `stack_bottom` or `hidden` |
| `move` | One card (`card`, `A|B`: first one present) from `from` to `to`, `count` times. Places: a pile, `revealed`, `stack`, `stack_top`, `stack_bottom`, `hidden`. From `stack` it is a **search** (found unless every copy left is hidden; a copy in a known block is found for certain). A move out of a pile also needs the card to be there, or the event does not happen |
| `shuffle_stack` | Forget everything put on the top or bottom: the cards are anywhere again |
| `shuffle_into_stack` | The whole `pile` goes into the stack, which is shuffled (Judge, Lillie's Determination, Unfair Stamp: `pile: "hand"`) |
| `remove_any` | `count` unnamed cards leave `pile` (assumed to be ones the goal does not need); needs that many cards there |
| `change_limit` | Add `by` uses to the limit `name` (negative: take away; never below none) |
| `offer_revealed` / `close_offer` | What `choose` is written with: keep the revealed cards on offer for a pick, then close the offer |

Revealed cards you do not place go back on top. Around the actions: `when` conditions (`{card, atLeast?, atMost?, zone?}`) decide whether the event happens at all; `limits` count the uses of a rule or Ability (`change_limit` adds or takes uses away, zone `limit_left` reads what is left); `repeat` runs the event up to N times.

**Zones** say where copies are counted (default `hand`): `<pile>` (`hand`, `board`, `discard`, or your own); `moved:<pile>` (only what the chain moved into it); `size:<pile>` (the number of cards in it, known or not; no `card`); `stack_top` / `stack_bottom` (goals: among the first `depth` cards of that end); `stacked` (copies in the known top / bottom blocks); `revealed`; `offer_pending`; `limit_left` (the limit's name goes in `card`). A list of zones (or names joined with `+`) sums them: `["hand", "moved:board"]`. Goals must give a `zone`.

Examples:

```jsonc
// Draw 2
{ "actions": [{ "do": "reveal", "count": 2 }, { "do": "put", "to": "hand" }] }

// Ultra Ball: play it, discard 2 other cards, search the deck for a Pokémon
{ "actions": [
    { "do": "move", "card": "Ultra Ball", "from": "hand", "to": "discard" },
    { "do": "remove_any", "pile": "hand", "count": 2 },
    { "do": "move", "card": "Mega Rayquaza ex", "from": "stack", "to": "hand" },
    { "do": "shuffle_stack" } ] }

// Look at the top 4, put 1 Energy into play, put the other 3 on the bottom
{ "actions": [
    { "do": "reveal", "count": 4 },
    { "do": "move", "card": "Basic Fire Energy|Basic Lightning Energy", "from": "revealed", "to": "board" },
    { "do": "put", "to": "stack_bottom" } ] }
```

The Ultra Ball needs a hand of at least 3 and takes the fetched card out of the deck, so the cards drawn afterwards come from a deck that is one card smaller and holds one fewer Mega Rayquaza.

`goals` are the same kind of condition, measured at the end. Zone `board` is what the board already holds (Pokémon, evolutions, attached cards, read from the position) plus what the chain put there, so "7 Energy in play" is `{card: "Basic Fire Energy|Basic Lightning Energy", atLeast: 7, zone: "board"}` with nothing to subtract. A goal can also ask where a card is in the deck: `{card: "Mega Rayquaza ex", zone: "stack_top", depth: 5}` is the chance it is among the top 5 cards (`stack_bottom`: the bottom ones). That includes cards the chain put there, so "how likely is the card I put on the bottom to still be reachable" is a question you can ask.

**Choices and ordering.** Mark an event `"optional": true` when the player may play it or not depending on what happened (play Buddy-Buddy Poffin after seeing the 3 cards that went to the bottom?). The tool solves the best policy exactly (backward induction, maximising the **first goal**) and reports `decisions`: for each optional event, the situations it can meet, how likely each is, `bestToPlay`, `chanceIfPlayed` and `chanceIfSkipped`. Example: 10 cards in the deck, 2 Energy, two Ruler's Roar hits needed, a Poffin (shuffle) in hand: `events: [roar, {label: "Poffin", optional: true, actions: [{do: "shuffle_stack"}]}, roar]` gives 0.415 with the best policy (shuffle only when the other Energy was among the 3 buried cards) against 0.356 never shuffling. The zone `stacked` (copies in the known top / bottom blocks of the deck) can be used in `when` and goals. To compare whole orders (Roar first or Poffin first), pass `alternatives: [{label, events}]` instead of `events`: each is evaluated (optional events inside still optimally) and the answer lists them with `best`.

**Facts.** The state is yours to assemble from the log and the card effects, so the tool does not have to assume. Every fact is taken as stated and none is derived from another (say `prized` as well as `not_in_deck` if both hold). They work in `draw_chain`, `draw_odds` and `check_plan` (`odds`), and with **no decklist** (then the copies the facts mention are all that are assumed to exist; `copies` says how many are unseen). Position-free: `in_deck` (copies are in the deck at random places, never Prize cards), `not_in_deck`, `prized` (copies are Prize cards; they stay in the Prize zone until an effect moves them), `not_prized` (in the model those copies are in the deck), `prizes` (how many Prize cards are still unknown), `copies`. Position: `known_top` / `known_bottom` (exact cards, in order), and any number of `in_top` / `in_bottom` / `not_in_top` / `not_in_bottom` with any depths (`{card, count?, depth}`: "X in the top 3, Y in the top 5, Z in the bottom 6, no X in the top 2"). Stretch facts are worked out exactly: every way the cards can sit is counted, the rest of the stretch is drawn lazily from the unseen cards (so a choice cannot peek at it), and facts that cannot all hold are an error. Approximations: "at least N" means N copies are in the place and the others are random; a card searched from a stretch is taken out without shifting the depths of the other facts. The second one rarely matters because every search effect seen so far is followed by a shuffle (written as `{do: "shuffle_stack"}` after the search), which drops all stretch facts. That is an assumption, not a rule: a search without a shuffle could exist or be printed in the future, and then the depths of the remaining facts would be slightly off.

**Picking one of several cards after a reveal (`choose`).** A card text like Ruler's Roar ("look at the top 4, put an Energy from among them into play") or Crispin (which of two Energy to attach) lets the player pick after seeing the cards. Make `choose` the last action of the event and list the picks as `options`, each with its own `actions` and an optional `when` (zone `revealed` = among the cards just looked at; a `move` from `revealed` adds that test itself):

```jsonc
{ "label": "Roar", "actions": [
    { "do": "reveal", "count": 4 },
    { "do": "choose",
      "options": [
        { "label": "take Fire",      "actions": [{ "do": "move", "card": "Basic Fire Energy",      "from": "revealed", "to": "board" }, { "do": "rest", "to": "bottom" }] },
        { "label": "take Lightning", "actions": [{ "do": "move", "card": "Basic Lightning Energy", "from": "revealed", "to": "board" }, { "do": "rest", "to": "bottom" }] } ],
      "otherwise": [{ "do": "rest", "to": "bottom" }] } ] }
```

The best pick is chosen for every way the reveal can fall (maximising the first goal), and the answer says which: `decisions` / the `playbook` list `Roar: take Fire` and `Roar: take Lightning` per situation, with `just looked at: …` in the situation. `otherwise` is what happens when no option is played (default: the revealed cards go back on top). Inside `choose_order`, an action with a `choose` is played as a whole. It costs nothing in card names beyond the cards the options mention. Under the hood the event is written out as plain events (a `hold` of the reveal, one optional event per option, a default), so `once` / `limits` / `when` on the event itself work as usual.

**Does the situation change the play? (`cases`).** Give each case a `weight` and the answer has a `summary`: the weighted chance over all cases, and per case the opening plus `openingChanged`, `newRules` and `droppedRules` against the first case (rules are "best action(s) over runner-up", from `choicePatterns`). Ask for this whenever the question is how something unknown (which cards are Prized, the deck size) alters the decisions, and report the changes, not only the weighted total.

**Translating cards into events.** read the card with lookup_card, then reduce it to the few things this tool tracks (deck order, hand, discard, board, revealed, Prizes). Almost every card is one of these, so do not call an effect "not representable" before trying; a card that changes none of the cards the goal reads (Boss's Orders, Switch, retreat, damage, an effect on the opponent's board) is simply left out of the chain. Recipes: DRAW N (Run Errand, Flip the Script, Lillie's after the shuffle): [{do:'reveal',count:N},{do:'put',to:'hand'}], once per Ability copy ({once:true}; with several copies a limit whose `max` is the number of copies, e.g. three Metang with Metal Maker = `limits: [{name: 'metal-maker', max: 3}]`, and a `change_limit` action (`{do: 'change_limit', name: 'metal-maker', by: 1}`, negative to take uses away) in the event that puts one more copy into play or takes one away). SEARCH (Ultra Ball, Cyrano, Talon Hunt, Last-Ditch Catch, Adventure Lantern, Crispin): `move` the card from `stack` to `hand`, then {do:'shuffle_stack'}; the card played is {do:'move', card:'Ultra Ball', from:'hand', to:'discard'} (first, so it is not in the hand any more), Ultra Ball also {do:'remove_any', pile:'hand', count:2}; Adventure Lantern = [move Adventure Lantern hand→discard, move Basic Fire Energy stack→hand, move Basic Lightning Energy stack→hand, shuffle_stack]. ATTACH FROM HAND (the manual attachment, Golden Flame, Teal Dance): move the card hand→board, `limits: [{name: 'attach', max: 1}]` on the manual one (one per turn); Golden Flame and Teal Dance are Abilities, not the manual attachment. CRISPIN takes TWO Basic Energy of different types out of the deck: one to hand and one attached, so write two moves from `stack` (one to 'hand', one to 'board') and then {do:'shuffle_stack'}; a single move leaves one Energy too many in the deck and understates how much Crispin thins it. ATTACH FROM DECK / TOP (Ruler's Roar): move … from `stack` or `revealed` to 'board'. LOOK AT THE TOP N (Roar, Fezandipiti-style looks): {do:'reveal',count:N}, then moves from `revealed`, then {do:'put',to:'stack_bottom'|'stack_top'|'stack'} as the text says. DISCARD COST (Blowtorch's Energy, Ultra Ball's 2 cards): move the named card hand→discard, or remove_any for unnamed ones. PLAY A POKÉMON (bench Rayquaza to enable Roar): move the card hand→board, and gate Roar on {card, zone:'board'}. ENERGY SWITCH / MOVING ENERGY BETWEEN POKÉMON: `board` is one pile, so a move changes nothing in the count; if the question is how many Energy sit on ONE Pokémon, declare a pile for it (e.g. `attacker`) and move the Energy between piles. HAND RESETS (Judge, Lillie's Determination, Unfair Stamp: shuffle the hand into the deck): {do:'shuffle_into_stack', pile:'hand'} puts the whole hand back into the stack at random places and shuffles it (known top/bottom blocks dissolve too), then draw with {do:'reveal',count:N},{do:'put',to:'hand'}; move the card played to the discard first (it is not shuffled in). Cards held before the reset are drawn again only by chance, so use it as a real choice: do everything that needs the hand first, or play it when the hand is worthless. OPPONENT-ONLY EFFECTS (Special Red Card, the opponent's draw): a marker move if the goal needs "was played", nothing otherwise. COIN FLIPS and damage: outside the chain; compute separately and multiply. Fixed limits to remember: at most 6 names and 6 actions; a card that is certain and not tested later does not need to be in the chain at all.

**Fixed orders vs choices.** `alternatives` compares fixed orders: a line cannot react to what an earlier event revealed. When the best play depends on what a Roar or look showed (Crispin first or after the draws, depending on whether a disruption card went under the bottom), put the reveal first and mark the later action `optional` (or use `choose_order`), then read `decisions`: the rule found that way can beat both fixed orders.

**Prize weights.** `draw_odds` returns the chance a card is in the Prizes (`atLeastOneInPrizes`, `allCopiesInPrizes`) in one call; use it for the weights of a `cases` sweep over Prize configurations, not a chain.

**Check the warnings.** With a link, start from `odds_state`: it reads the board (with attached cards), the Stadium, the discard pile and the hand from the replay, so you only add what the log cannot know. Retyping the position is fine when it is complete (every card in play with attached cards, the Stadium, the whole discard pile, the hand). A "decklist minus the cards seen leaves N cards, but the game says ..." warning means the position is missing a card or counts one twice: fix it and rerun before trusting the numbers.

**Budget.** A CHAIN THAT DOES NOT FIT IS NO LONGER REFUSED (default `simulate: auto`): after 30 to 80 s you get a `bounded` answer (`probability` floor, `atMost` ceiling, `lostMass` the probability left out; measured on four oversized Judge/Lillie/Stamp turns: lost mass 1.4% to 8% at 3 million transitions) or, if the bounds are more than 0.1 apart, a `refined` answer (the left-out states sampled: an estimate with a small standard error, always between `floor` and `atMost`), or, if most of the probability had to be left out, a `simulated` estimate (the whole chain sampled, `standardError`, no `decisions`). Both say so in `method`; treat the gap as the honest uncertainty and still prefer splitting the question when the bounds are wide. `simulate: never` brings back the exact-or-refuse behaviour. Leave `simulate` out (do not try `never` for an exact figure, do not use `always` to tighten an estimate): a `simulated` answer is the weakest kind (its choices come from noisy playouts, so it can sit 1 to 4 points below the true best chance although its error bar is small), and alternatives must not be ranked by less than about 5 points when one of them is `simulated`. Measured costs: up to 4 actions about 1 s, 5 actions a few seconds, 6 actions with a Roar-style `choose` about 20 s; a `choose_order` of 5 or more actions that contains a hand reset (`shuffle_into_stack` of the hand) can go over the limit (5 million states or 3 million transitions: a `choose_order` is always exact, so it then stops after about a minute with "Too many states"; some such shapes fit in seconds, others do not); fixed `events` or `alternatives` with several hand resets are cheap (measured: 4 resets, 312k states, 25 s). WHEN A `choose_order` WOULD NEED 5 OR MORE ACTIONS AND ONE IS A HAND RESET (Judge, Lillie's, Stamp), do not write it as a `choose_order`: write the same decision as fixed `alternatives`, one per order or timing you want to compare, with the resets and the other plays as `optional: true` events in each (the tool still decides each optional event from what it has seen, and the Supporters share one named limit, `limits: [{name: 'supporter', max: 1}]`, so only one is played). That shape is cheap even with several resets (a whole-turn model with Crispin, Judge, Lillie's and a Stamp dig ran in about 25 s), while the `choose_order` form of the same turn often fails after a minute. A `choose_order` run that fails with \"Too many states\" after about a minute is that shape: do not retry it, rewrite it this way. So your FIRST call has at most 4 actions and, if it uses `choose_order`, at most one hand reset: answer a big question in parts (the core of the turn first, then one call per Supporter or per extra route, then `cases` for the unknowns) and combine the parts in your answer. Do not start with the whole turn in one chain hoping it fits: a chain that does not fit takes 30 to 80 s and gives bounds or an estimate instead of the exact chance, and a `choose_order` that does not fit gives nothing. TEMPLATE FOR "SHOULD I PLAY JUDGE / LILLIE'S / STAMP NOW, OR AFTER MY DRAWS?" (measured: 15 actions, 3 hand resets, 26k states, 10 s; the same question written as a choose_order was refused after a minute, four times; as one big chain it takes 30 to 80 s and gives bounds). Two `alternatives` with the SAME certain setup events. HOLD: the draws first (draw events, `[{do:'reveal',count:n},{do:'put',to:'hand'}]`, in the order you would really use them), then the hand-resets as `optional: true, limits: [{name: 'supporter', max: 1}]` events, each `{actions: [{do: 'move', card: <the Supporter>, from: 'hand', to: 'discard'}, {do: 'shuffle_into_stack', pile: 'hand'}, {do: 'reveal', count: N}, {do: 'put', to: 'hand'}]}`, and Stamp (not a Supporter) as a last `optional: true` event. PLAY NOW: the same, but the Supporter's reset event comes BEFORE the draws, NOT optional (it is the line being compared), still with `limits: [{name: 'supporter', max: 1}]`. Put what is known as `facts` (in_deck, not_in_bottom for a Roar that showed 4 cards, prizes) and the goal as one condition on the card that matters (`Judge|Unfair Stamp` at least 1 in the discard for 'a disruption was played'). Read each alternative's chance and the `decisions` of the HOLD line (which Supporter the best policy plays after which draws). Do not model: Supporters you will not play, coin flips, the attack. A card that sits in the hand but is named nowhere in the chain is fine (it is counted).

**Keeping a chain small.** its cost grows multiplicatively with every action, choice and tracked name (5 actions: seconds; 6 actions with two choices: 20 s; one more: out of memory), and past the budget (see BUDGET) the answer is bounded or estimated instead of exact. So do not model the whole turn in one call. (1) Split by question: one call for the order (plain `events` or `alternatives`), one for the playbook of the part that depends on what was revealed, one `cases` call for the unknowns (Prize configurations, deck size): each stays small and answers one thing. (2) Fold in what is certain: an attachment that always happens goes into in_play / hand, an Ultra Ball already played goes into the starting facts, a Roar already seen becomes `not_in_bottom` / `in_top` facts instead of events. (3) Keep only choices that can matter: where two options are equal for the goal use one fixed `move` with `A|B` (first present is taken) instead of `choose`; a `choose` with two real options is worth it, a third is rarely. (4) Merge actions that are always used together (two draw Abilities: one `draw`, unless something must happen between them), and drop an action whose card cannot change the goal. (5) Compare variants coarsely first (4 actions, `detail` off), read in the playbook which actions are never played, remove those, and only then add the detail you still need. (6) Read `method` and `size`: exact with a few hundred thousand states is fine; if the answer is `bounded` with `lostMass` above about 5%, `refined` or `simulated`, the chain was too big: report the bounds or the estimate with its error as such, and split the question if you need an exact figure; do not retry the same request. (7) Supporters share ONE slot per turn (Crispin, Judge, Lillie's Determination, Cyrano, Boss's Orders...): they are alternatives, so run one call per Supporter on the shared core of the turn (the draws, the attachments, the Items), keep one hand reset per `choose_order` chain: giving them the same `limits` name keeps the rules right, but each reset adds its own states (a shuffled-back deck and a draw of 4 to 6). Several resets in fixed `events` / `alternatives` (Judge, Lillie's, a Stamp dig as optional events) are fine and are how you compare when to play which. (8) The tool optimises the FIRST goal only and reports the other goals under that same policy: to weigh two aims (the Energy for an attack against a disruption card), run it once with each as the first goal and compare what each costs the other. (9) Weights for `cases` over Prize configurations come from a separate draw_chain over the cards not known to be in the deck (how likely each card is to be Prized); say how you got them.

**Modelling tricks for `draw_chain`.** (1) A goal is ONE condition and goals are not combined: for "X AND Y" make an event, gated by `when` on what must already hold, that moves a marker card (the Item you play, say) to the board, and make the goal that marker (or a sum over A|B|C markers with atLeast 2, if the gates keep each part at most 1). (2) "None of this card" is {card, zone, atMost: 0} (atLeast then defaults to 0). (3) At most 6 actions and 6 distinct card names in all, counting names in facts and `when`: put what is certain into in_play (an Energy you will surely attach), merge names that only matter as a count (cards that are always written together as `A|B` in every condition, goal and move are merged into one name automatically, so write Special Red Card|Unfair Stamp, or two Energy types that only count, that way everywhere), or run one question per call. (4) One Supporter per turn: give every Supporter event `limits: [{name: 'supporter', max: 1}]` (Crispin, Judge, Lillie's, Cyrano, Boss's Orders...) and the tool lets only one of them happen; likewise `limits: [{name: 'attach', max: 1}]` on the manual Energy attachment from the hand (Golden Flame, Teal Dance and card effects are NOT the manual attachment). The name is yours: the tool only counts the events that share it, so any once-per-turn or at-most-N rule is written the same way (an Ability that may be used twice: max 2; uses can be added or taken away later with a `change_limit` action, and the uses left read with a condition of zone `limit_left` and the limit's name as `card`). No `when` gates, no extra names. (5) Whatever the chain cannot do (coin flips, damage, per-Pokémon Energy) is computed outside or tracked with a marker, and the answer says so. (6) Prize cards: run `cases` with `prized` / `prizes` per configuration (a card the log shows was shuffled back into the deck goes in `in_deck`) and report which configurations change the play, not only the chances.

**Choosing the order (`choose_order`).** A list of actions the player may play in any order, each at most once, picking the next one from what has been revealed so far (e.g. Roar 1, Roar 2, Ultra Ball, Crispin, two Energy attachments). The server expands it into every order (`optional` + `once` events, one pass per action) and the engine solves the best next action in every situation (backward induction on the first goal). The answer has a `playbook`: rows in play order, each an action the best policy plays in a situation (what is in hand, on the board, in the discard pile and known on the deck's top / bottom), with the situation's probability and the success chance after the action; an action not listed in a situation is not played there. `once` on an event limits it to one use (events with the same label share the mark); ties between playing now and later go to playing now. **Long calculations run as jobs.** Chains run in worker threads. `draw_chain` waits up to 45 s (`ROTOMI_CHAIN_WAIT_MS` changes it; keep it under the client's request timeout, 60 s for the MCP SDK's default); a faster answer comes back directly as always. If it is not ready, the call returns `{job, status: "running"}` right away and the answer is fetched with `chain_job {job, wait_seconds?}` (it waits up to 45 s per call, at most 55 s with `wait_seconds`, so a poll is cheap; call it again while the status is `running`). `chain_job {job, cancel: true}` stops a calculation that is no longer needed. A finished answer is also written to `mcp/out/chain-jobs/<job>.json` (or under `ROTOMI_OUT_DIR`). Jobs live in memory while the server runs (the last 50); up to 3 calculations run at the same time (each worker may use up to 4 GB of heap, `ROTOMI_CHAIN_HEAP_MB` changes it; running out gives a clear error). A chain that would build more than 5 million states (summed over its steps) stops early, after about 20 s, with a "Too many states" message naming the step it reached, instead of grinding for minutes until the memory runs out, `cases` runs its situations in parallel. **Assumptions.** Every answer has `modelled`: the start, facts, events (one line each: label, flags, `when`, limits, actions) and goals exactly as typed, and the `verdict` note tells Claude to say how each card's text was modelled and where that differs from the user's description. **Extending an example.** `extends: "<example name>"` starts from a verified example's whole input; every field you give replaces the same field, so a big chain is sent as a few changed fields. **Closest example.** `modelled.closestExample` names the verified example the request is nearest to. An unchanged example says whether its numbers reproduce (`baseline`: matches / DIFFERS); a changed one lists exactly what differs (`differences`), so a gap to the verified numbers can be traced to a difference instead of explained away. `verdict` and `modelled` come first in the answer; `verdict.baseline` / `gainOverBaselinePoints` name the hold/do-nothing line and what the best line gains over it. **Dry run.** `check_only: true` runs the same request with a small budget (2-4 s) and returns only validity, a size class (small / medium / large with what to expect) and the warnings, plus preview goals when the preview was exact. `modelChecks` lists cheap sanity problems (a goal nothing can reach, a hand card no event uses, an event naming a card that is in no start state or fact). Use it before a big chain; not for `cases` or `choose_order`. Rough costs: 4 actions about a second, 6 actions several seconds to about 20 s.

**Answer size:** a playbook can have hundreds of rows, so by default the answer shows the most likely 20 rows (in play order) and the 20 choice points with the biggest probability × gap, plus `playbookSummary` (per action: situations, how likely it is played at all, hopeless situations) and `choicePatterns` for everything. `max_rows` shows more; `detail: true` returns every row (a 6-action plan can be several hundred thousand characters). Limits: at most 6 actions and 6 distinct card names, about 15 s for 6 actions. A once-per-copy Ability is a limit: its starting uses are the copies already on the board, and a `change_limit` in the event that puts one more copy into play adds a use.

**General sequencing rules (`cases`, `choicePoints`, `choicePatterns`).** With `choose_order`, the answer also lists `choicePoints`: every situation where more than one action could be played next, with the best action, the runner-up, both success chances and the gap in percentage points (the engine reports every playable action per situation, `options`). `choicePatterns` groups them by kind ("Roar 2 over Crispin", "Crispin over Roar 2") with the number of situations, their total probability, the gap range and examples. Nothing is filtered by probability or count: a rare case (say, a Roar that shows 4 Energy) still appears, because a rule is judged by its cases, not by how likely they are. `cases` sweeps the same question over several situations in one call, each case overriding inputs such as `deck_size`, `hand`, `copies`, `prized` or `in_deck`; use it for questions like "when is it better to Crispin before the second Roar, by deck size and Energy split?". Run the default order as plain `events` to say what ignoring the rule costs.

**Prize cards.** The hidden part of the stack. `{do: "reveal", from: "hidden", count: N}` turns over N of its cards (random among all of them, the known prized ones included, uniformly), then `put` / `move` places them: "take 1 Prize card" is `[{do:"reveal",from:"hidden",count:1},{do:"put",to:"hand"}]`. `hidden` is also a place: `put` / `move` with `to: "hidden"` puts cards into it, so Redeemable Ticket is `[{do:"reveal",from:"hidden",count:6},{do:"put",to:"stack_bottom"},{do:"reveal",count:6},{do:"put",to:"hidden"}]` (piles and the hidden part have no order; only the stack does). With X prized and Y on top, the Ticket puts X on the bottom and Y into the Prize cards. The cards are face down in the game, but the chain knows what they are: that does not change any probability, but an `optional` choice made after such a move can peek, and the answer warns about it. Cards put back into the stack (`put` / `move` to `stack`, a shuffle of the known top and bottom blocks) are known to be in the deck from then on. Remaining approximation: a card searched from the unknown part of the deck with unknown Prize cards around is "found unless every copy is prized".

The answer has each event's `probabilityItHappens`, each goal's `probability` and `expectedCopies`, the pool and the same `warnings` as `draw_odds`.

**What the chain starts from.** The answer's `assumed` lists, for every card the chain names, its unseen copies, how many are known to be in the deck, and the chance at least one copy is a Prize card: compare it with what you meant to state. A first goal that is 100% or 0% in every alternative is flagged (it usually means the goal is mis-built).

Limits: at most 8 different card names across the conditions, goals and actions (the error lists the names it counted; a Pokémon that is only tested as in play with zone `board` and never moved is not counted; use `remove_any` for discard fodder); 20 cards per reveal.

**Which Pokémon holds an Energy** is not tracked: the board is one pile. When a goal depends on placement (Storm Emerald counts the Energy on all Pokémon, but an attacker needs its own), keep the bookkeeping in the chain: attach the Energy that must be on the attacker as its own card or marker, and gate later events with `when`. Say the assumptions in the answer. A `playbook` row with `hopeless: true` is a situation where nothing reaches the goal (success 0 whatever is played); `situation` includes which actions were already played. The Prize cards are treated as a uniformly random part of the unseen cards, which is slightly off after a search found something (the error is small). The order of a block you put on the top or bottom is random inside the block; put cards one at a time (several `move`s) to fix their order, the last one placed to `top` ends up on top and the last one placed to `bottom` ends deepest.

### `timeline {link, highlights_only?, from_section?, to_section?}`

The whole game, one line per step, grouped by section (Setup, each Turn, Result). Every line starts with its position `section.group`, which you can give to `describe_position`, and ends with tags: `used X (n damage)` (the log says "used" for attacks and Abilities alike), `KO …`, `prize xN`, `stadium …`, `evolve …`, `retreat …`, `problem`. `highlights_only` keeps only tagged steps: a short game summary. Card ids are left out. A whole game is about 8 KB, highlights about 4.5 KB.

Try: *"Summarise this game from <link>: who took the prizes and when did the game turn?"*

### `search_log {link, query, max_results?}`

Steps whose text contains the phrase (case-insensitive): a card, a Pokémon, an attack, a player. Returns position, section title, the step's first line and the matching lines (default 40 results).

Try: *"Where did I use Iono, and what did my opponent have in hand afterwards?"*

### `get_log {link, from_section, to_section?, max_lines?, card_ids?}`

The full text of whole sections (a turn is one section) including each step's detail lines: discards, damage, knock-outs. Capped at `max_lines` (default 300) and says where it was cut. `card_ids: true` keeps the ids.

`describe_position` now also includes each step's detail lines in `step.lines` (earlier only the top line was shown).

### `review_range {link, from, to?, max_lines?}`

A stretch of the game step by step, with what each step **changed**, so a turn can be reviewed without describing every position. `from` and `to` are positions as the timeline shows them: `"7"` is the whole of turn section 7, `"7.4"` one step; `"7"` to `"9"` runs from the start of section 7 to the end of section 9. Per step you get:

- the log lines (names, no ids);
- `moves`: where cards went, zone to zone (`hand → discard: Energy Switch`); `(inferred)` marks the viewer's guesses;
- `damage`: what each Pokémon gained or lost (`Beedrill ex +150 (now 150)`);
- `counts`: only the hand, deck, discard and Prize counts that changed, with the change;
- `PROBLEM` lines and the number of choices the viewer had to guess.

A step that took cards from the deck **by choice** (a search effect, see `tutoring` under `describe_position`) gets a `SEARCH …` line under it with the cards (or their count, when the log does not name them) and any later step that may have disrupted the hand.

Output is capped at `max_lines` (default 400) and says which step to continue from. For the whole board at one step use `describe_position`.

Try: *"Review turn 8 of <link> and tell me where the opponent could have played differently."*

### `render_position {link, section?, group?, art?}`

A picture of the board at one step, **for you to look at**, not for Claude (Claude has the same position as data from `describe_position` and does not receive the image). It shows both sides' Active and Benched Pokémon with attached Energy, damage and conditions, hands (known cards face up and grouped, hidden ones as one back with a count), Prize cards, deck and discard counts, and the Stadium (both halves of a Legendary Stadium). The step's first log line is under the title. Card art is downloaded from the card server (small versions, cached in your temp folder); `art: false` draws name tiles instead, offline.

The picture is one standalone SVG file in `mcp/out/` (set `ROTOMI_OUT_DIR` to change it): the card art is embedded in it. The answer gives the path, and Claude is told to hand it to you as a link, so you can open it, for example when it summarises a moment and a quick look helps.

It is a drawing of the position data, not a screenshot of the viewer. The drawing is `src/BoardImage.elm`: a pure function from a position to SVG text, so the web app uses the same code: with `debug=1` in the viewer's address there is a **Board image** button in the DEBUG row that shows it.

**Alternatives ("what if").** With `changes` (and a short `label`) the tool draws a *different* play from the same starting position, so a review can show what a suggestion would have led to. The position is the one at `section`/`group`, so give the step *before* the play; the edits are then applied in order:

| change | fields | what it does |
| --- | --- | --- |
| `attach` | `card`, `to`, `from?` | a card onto a Pokémon; from `hand` (default), `discard` or another Pokémon |
| `discard` | `card`, `from?` | a card from the hand (default) or a Pokémon to the discard pile |
| `bench` | `card` | a Basic Pokémon from the hand to the Bench |
| `evolve` | `pokemon`, `card` | a card from the hand evolves the Pokémon |
| `damage` | `pokemon`, `amount` | adds damage (negative heals) |
| `switch` | `to` | the benched Pokémon becomes Active; the old Active goes to the Bench and loses its conditions |
| `ko` | `pokemon` | the Pokémon and all its cards go to the discard pile |
| `stadium` | `card` | a Stadium in play (`none` clears it) |
| `condition` | `pokemon`, `condition`, `remove?` | Asleep, Confused, Paralyzed, Burned or Poisoned |
| `prize` | `count?` | Prize cards taken; they join the hand, unseen |
| `draw` | `cards?` or `count?` | known cards (by name) or unseen cards into the hand |

Every change takes an optional `player` (`red`, the recorder, is the default; `blue`, or a name). A Pokémon is `active`, `bench 2` (1 = leftmost) or its card name. The recorder's cards must be in their known hand (or discard, or attached); for the opponent, whose hand is hidden, a named card is taken from the unseen part. A change that cannot be applied stops the picture with a message that lists what is there.

**The edits are not checked against the rules**: they only move cards and numbers (an attach is not tested for being legal, damage is not tied to an attack). The picture is a drawing of what was asked for, titled "What if", with the label under it. The files are named `what-if-*.svg`.

Try: *"Review turn 7 of <link>. Where could I have done better? Show me the board for your best alternative to step 7.4."*

Try: *"Summarise turn 7 of <link> and show me the board after the Energy Switch."*

### Links to a moment

So an answer can point at the exact step it talks about, the tools return viewer links:

- `describe_position` and `draw_odds` put `position.viewerLink` on the step they describe.
- `timeline`, `get_log` and `search_log` give one **link template** with `{section}` and `{group}` slots (`…?replay_url=…&section={section}&group={group}&choices=…`), and Claude fills in the `section.group` position shown on each line (7.4 is section 7, group 4). Per-line links would triple the size of a timeline.
- Claude is told (in the server instructions) to cite moments as markdown links, for example `[turn 7, step 4](…)`, and not to invent links.

The links use the viewer's own format (`url-params.js`), carry your saved `choices` and the language, and point to the same viewer the input link came from. For a TrainingCourt link or a fixture the viewer address is not known: set the environment variable `ROTOMI_VIEWER_URL` (for example `https://rotomi.example.com/`), otherwise `http://localhost:8000/` is used. A fixture inside the repo links by its path (`replay_url=replay_fixtures/…`), which works while the dev server (`npm run dev`) is running. A file outside the repo has no address, so those answers carry no links.

### `legal_actions {link, section?, group?, lang?}`

What the player whose turn it is could do right **before** a step, as far as the rules decide it. Use it to check an alternative before suggesting it, and to compare the move actually played with what else was possible.

| Option | Rule it applies |
| --- | --- |
| `attach` | One Energy per turn, onto any Pokémon in play |
| `bench` | A Basic from the hand, while the Bench has fewer than 5 |
| `evolve` | The right Pokémon, not one that came into play or evolved this turn, never on a player's first turn |
| `retreat` | Once per turn, not Asleep or Paralyzed, Energy for the cost |
| `attack` | Not on the first player's first turn, not Asleep or Paralyzed, Energy for the cost (Colorless paid by any Energy) |
| `item`, `tool` | Any Item; a Tool on a Pokémon without one |
| `supporter` | One per turn, none for the first player's first turn |
| `stadium` | One per turn, not the same name as the Stadium in play |
| `pass` | Always |
| `ability` | Listed with its text, never judged (Pokémon in play and in hand) |
| `effect` | A Tool, Special Energy or Stadium in play whose quoted text may grant something (extra attack, evolving, HP); never judged |

Each option is `certain` (the rules allow it) or `check-card-text` (it depends on card text). That covers: Abilities and `effect` options; a Special Energy that may provide more Energy; an attack or retreat whose cost is not met (an Ability may lower it, e.g. Blood Moon); an evolve onto a Pokémon that is new or evolved this turn; a Basic onto a full Bench when a Stadium is in play; a Supporter on the first player's first turn whose text mentions the first turn (e.g. Team Rocket's Proton). Card text is quoted, never executed, so what an Item or Supporter needs, Rare Candy and cost reductions are not checked; `notes` says so.

The answer also has `turn` (whose turn, which turn of the game, what was already used this turn) and, for the step's own move, `played` with `listed`: whether that move is among the options. `listed` is `null` when the hand has cards the log does not show (the opponent's hand, or cards the recorder drew without seeing them), because the move may have used one of those.

`turn.stillAllowedThisTurn` spells out what the turn still allows (`1 Supporter`, `1 Energy attachment`, `1 retreat`, `1 attack (ends the turn)`, …), so a plan does not assume more.

### `check_plan {link, section?, group?, steps, odds?, lang?}`

Checks a **line of several moves in one turn**. `legal_actions` answers for one step only, so a plan built from it can use two Supporters, two Energy attachments or a move after the attack. `check_plan` takes the position before the plan (`section`/`group`, as for `legal_actions`) and the moves in order (`{kind, card?, target?}`: `attach`, `bench`, `evolve`, `retreat`, `attack`, `item`, `supporter`, `tool`, `stadium`, `ability`, `pass`) and checks each against what the earlier ones used up. The Energy goes onto the board, a Basic joins the Bench (so evolving it is only `check-card-text`), a Supporter or Item leaves the hand, a retreat swaps the Active, an attack ends the turn.

Returns `valid`, and per move `ok`, `certainty`, `problem` (why, e.g. *a Supporter was already played this turn*) and `stillAllowedAfter`. The first move that is not allowed stops the check; the later ones say `not checked`. Card effects are not executed, but a step may say what its effect did to the hand: `gains` (cards that entered it, like an Ultra Ball's fetch) and `discards` (other cards that left it). Later moves are then checked with that hand. Without it the notes say the hand may differ. For the odds of a line that depends on draws or searches, use `draw_chain`. Claude is told to run every multi-move plan through it before presenting it. Pass `odds` (the same line as `draw_chain` events and goals, with facts) to get its odds in the same answer: legal and how likely it is to work.

### `review_range` with options

`review_range {…, with_options: true, lang?}` appends, for each move of the turn player in the range (at most 40), one line of what the rules allowed right before it (the `legal_actions` options, compact; `?` marks `check-card-text`) and what was played, with `(listed)`, `(NOT listed …)` or `(hand not fully known)`. Use it to compare each played move with the alternatives; call `legal_actions` at a step for the full option details and card text.

### `lookup_card {cards: string[], lang?}`

Text for several cards in one call, for cards that are not already in a position's `cardText` (a decklist, a card under consideration). Each entry is a log card id (`sv1_173`) or a card name (`Boss's Orders`, which returns some printing with the same rules text). The answer maps each entry to its card, or `null` if unknown.

Try: *"Look at <link>. Which of my Pokémon could use Ruler's Roar this turn, and what would Storm Emerald do?"*

Card text comes from pokedata.ovh, the same source as the viewer, and is cached in your temp folder (`$TMPDIR/rotomi-mcp/cards.json`; delete it to refetch).

### `solve_choices {link, save?}`

Infers the same-name Pokémon choices ("Which Drakloak?") from card-count evidence: each open question is replayed with every candidate, and the one that gets further with fewer warnings wins. `determined` are backed by evidence; `undecided` could not be told apart (counts come out equal), so the guess stands. `choices` is ready for the viewer's `choices=` parameter. `save: true` with a fixture path writes `<fixture>.choices`. When the counts tie, a second check (no card data, no network) prefers the candidate whose attacker holds at least as many Energy as the same attack was ever used with in the other saved fixtures. Same engine as `node scripts/solve-choices.js --all [--write]`.

### `get_patterns {example?}`

The `draw_chain` patterns and the verified examples (also the resources `rotomi://patterns` and `rotomi://examples`), as a tool because some clients cannot read resources. Without `example`: patterns plus the example list with checked numbers; with `example`: that example's full input.

### `get_rules {section?}`

The Pokémon TCG rules summary in `mcp/docs/game-rules.md`. `section` is part of a `##` heading (`special conditions`); without it you get the whole document. The same files are MCP resources: `rotomi://rules` and `rotomi://reading-the-log` (how to interpret the output: recorder, known/inferred/unknown, ambiguities).

The rules file is a draft in our own words, not the official rulebook. To correct or extend it, edit `mcp/docs/game-rules.md` (keep `##` headings for the topics; the server picks changes up on restart). The server also sends short instructions on first connect that describe the workflow (position, rules, card lookup) and the known limits.

## Limits

- Replays are the recorder's view. The recorder is `red`; the opponent's hand and both deck orders are unknown.
- Moves with `inferred: true` and entries in `ambiguities` are the viewer's best guess (`decidedByUser` tells whether a choice came from the link).
- Card text is data from the card database; it is not interpreted. Claude has to apply it to the position, and effects that depend on hidden information still can't be checked.

## How it is built

The logic is Elm; JavaScript is only where Elm cannot reach (MCP over stdio, network, disk).

| Where | What |
| --- | --- |
| `src/StateExport.elm` | The worker the server talks to: position, picture, odds, log views, card requests |
| `src/Position.elm`, `src/WhatIf.elm` | A position as data; the "what if" edits |
| `src/GameLog.elm` | timeline, search, log text, review |
| `src/Odds.elm` | decklist reading and draw odds |
| `src/Counts.elm` | Copies of each tracked card name as a eight-slot vector (used by `src/Chain.elm`) |
| `src/Chain.elm` | The chain engine behind `draw_chain`: containers, events, exact layers, bounds and sampling. Mental model and workings: `mcp/docs/chain-engine.md` |
| `src/CardBrief.elm`, `src/Docs.elm` | Card text for the model; the rules document by section |
| `src/BoardImage.elm` | The picture (SVG) |
| `mcp/server.js` | The MCP tools (schemas), asks Elm and returns its answer |
| `mcp/jobs.js`, `chain-worker.js` | Long chains: worker threads and the job list behind `chain_job` |
| `mcp/replay-source.js`, `links.js` | Fetch the log from a link; links back to the viewer (the viewer's own `url-params.js`) |
| `mcp/cards.js`, `picture.js` | Fetch and cache card text and art |
| `scripts/solve-choices-lib.js`, `fixtures-lib.js` | `solve_choices`: runs the card-count worker (`src/CardCountCheck.elm`, also built by `npm run mcp:build`) with each candidate |

## Tests

The logic is tested in Elm with the rest of the app; the Node tests check the wiring.

```bash
npx elm-test                  # Position, WhatIf, GameLog, Odds, LegalActions, Docs, CardBrief and the app
node --test mcp/*.test.js     # the server end to end, links, card lookup
```

The Node tests that read replays use the fixtures in `replay_fixtures/`, which is git-ignored (local replays): on a fresh checkout those tests are skipped, not failed. Add a fixture with `npm run fetch-fixture -- <TrainingCourt link>` (the tests use `match_875c8c29.txt` and `dummy_layout.txt`).

Output sizes: a whole-game `timeline` is about 8 KB; `get_log` is capped at 300 lines and `review_range` at 400 (`max_lines`); `review_range` options at 40 moves per call; `describe_position` is the largest (card text once per card, tens of KB late in a game).

## Prize reading

The log never shows which cards ARE Prized (only the number, and the cards taken from them), but it shows cards that are NOT: a copy seen earlier in the game (hand, play, discard, Stadium) and not visible now was shuffled back into the deck, and Prize cards are never seen. With several copies the most copies seen together at any step is kept, and what is missing now is in the deck (`knownInDeck`, also put into `facts.in_deck`). `odds_state` and `describe_position` with a `decklist` therefore add `prizeReading`: every unseen card with its count and its chance of having at least one copy, or all copies, among the Prize cards (every unseen card is equally likely to be one of them). Use it as the weights of Prize configurations instead of working them out. Facts that a card effect proves (`prized`, `not_prized`, `in_deck`) still go into the odds tools by hand.

## Usage log

Every tool call is appended to `mcp/out/usage-log.jsonl` (git-ignored; `ROTOMI_OUT_DIR` moves it, `ROTOMI_USAGE_LOG=0` switches it off): the full input, the outcome (ok / error, with the message), the time, the warnings, and for `draw_chain` the size drivers (events, actions, hand resets, cases) and, when the engine job ends, its real working time and size (`size.states`, `size.transitions` against the limits). Each line has a `session` (server process), a `run` (calls with no gap longer than 10 minutes, `ROTOMI_RUN_GAP_MIN`) and `n` (the call's number in its run).

```
npm run usage                   # the last run: every call, time inside tools vs between calls vs engine, failures, warnings, repeats
npm run usage -- --last 3       # the last 3 runs
npm run usage -- --full         # also the full input of every failed call
npm run usage -- --calls 5      # the full input of call number 5
```

The log holds the decklists and positions you ask about: it stays on this machine.

## Troubleshooting

- `mcp/state-export-elm.js is missing`: run `npm run mcp:build`.
- `Cannot find module '@modelcontextprotocol/sdk…'`: run `npm install`.
- Claude seems to ignore a new feature or parameter: the old server is still running; restart it (see Setup).
- Card text is missing or stale: the card database (pokedata.ovh) was unreachable (`cardTextError`), or delete `$TMPDIR/rotomi-mcp/cards.json` to refetch.
- A link answer says the viewer address is unknown: set `ROTOMI_VIEWER_URL`.
- A fixture path outside the repo works but its answers carry no viewer links.
