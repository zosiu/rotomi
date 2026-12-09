# draw_chain patterns

Verified building blocks for `draw_chain`. Adapt them: they are starting points, not a fixed vocabulary. The full examples are in
`get_patterns` examples (each with the numbers it gave when it was checked). Read the card text with `lookup_card` before you copy
any pattern: a pattern is only right if the card does what it says.

## 1. Starting state

- `deck_size` is the stack: the cards you cannot see **now**. Take the position's deck count and subtract every card the plan
  already took out for sure (Ultra Ball fetched one: -1; a card a draw has just shown and you place by name: it is moved out of
  the stack by the event, so do NOT also subtract it).
- Cards in hand that nothing reads can stay out; but a hand that a shuffle will return to the deck must keep every card (they
  return as unnamed cards). List the unread ones in `hand` anyway.
- `prizes: 3` says how many of the unseen cards are Prized. Known-in-deck cards (`odds_state` with the decklist reports them) go
  in `in_deck`.

## 2. "The first draw has just shown X" is an event, not a probability

```json
{"label": "Errand showed Judge", "actions": [
  {"do": "move", "card": "Judge", "from": "stack", "to": "hand"},
  {"do": "reveal", "count": 1}, {"do": "put", "to": "hand"}]}
```

The shown cards are moved by name; the rest of the draw is a random `reveal`. One file then answers every situation by changing
only the opening events.

## 3. Draws

`{"do":"reveal","count":N}` then `{"do":"put","to":"hand"}`. A reveal that is never placed goes back on top (the tool warns).

## 4. Free actions after every draw

Golden Flame, Energy Switch, Special Red Card and other Items cost nothing, but they must happen before a hand shuffle takes the
cards away. Write them after every draw and every shuffle, as `optional` + `once` events with a `when` that checks the cards are
in hand: the tool chooses when to use them.

```json
{"label": "GF2", "when": [{"card": "Basic Fire Energy", "zone": "hand"}], "optional": true, "once": true,
 "actions": [{"do": "move", "card": "Basic Fire Energy", "from": "hand", "to": "board"}]}
```

## 5. One Supporter per turn, Items outside it

Every Supporter event carries `"limits": [{"name": "supporter", "max": 1}]`. Items (Stamp, Special Red Card, Lantern, Energy
Switch, Ultra Ball) carry none. Check the card's subtype: Unfair Stamp is an Item.

## 6. Hand shuffles

Judge: move Judge to `discard`, `shuffle_into_stack` `{"pile":"hand"}`, reveal 4, put to hand. Lillie's Determination: reveal 6 (8
with exactly 6 Prizes left). Unfair Stamp: reveal 5 (it also makes the opponent draw 2; ignore). Special Red Card shuffles the
OPPONENT's hand, so it changes nothing of yours. `shuffle_stack` (a search that shuffles the deck: Crispin, Lantern, Ultra Ball)
forgets what was known about the top and bottom of the deck: a card buried by Ruler's Roar is back in play after it.

## 7. "A and B and C" across events: counters and a win flag

```json
"limits": [{"name":"need","max":1},{"name":"disrupted","max":1},{"name":"win","max":1}],
"goals": [{"card":"win","atMost":0,"zone":"limit_left"}]
```

Spend `need` / `disrupted` with `change_limit` (`by: -1`), and finish with a `check` event whose `when` is
`need atMost 0` AND `disrupted atMost 0` (zone `limit_left`) and whose action spends `win`. Counters are not card names: they do
not count towards the 8-name limit.

## 8. Facts about the buried cards

`not_in_bottom` with ONE depth for every entry: list every card the chain names if the stretch is known to hold none of them
(Ruler's Roar showed no Energy: list the Energy too). Mixed depths are only approximate. Never drop a card the question needs to
make the model fit: split the question instead.

## 9. Size

Names tracked: at most 8. Measured: 7 names / 22 actions: about 1 s (3k states). 10 names / 39 actions: 100-130 s and bounded
(250k states). Keep Crispin in hand as an unread card if it cannot matter. Compare lines with `alternatives`; the answer's
`verdict` says how each line was got (exact / bounded / refined / simulated), the margin, whether the winner is clear, and every
warning: report it as it stands.

Before a big chain, call `draw_chain` with `check_only: true`: in 2-4 s it says whether the request is valid, how big it is (small / medium / large) and what the warnings are.

The answer's `modelled.closestExample` does the comparison for you: it lists what differs from the nearest verified example, or says whether an unchanged example reproduces its numbers.

## 10. Before you trust a comparison

Reproduce a number you already have (the previous situation, or a hand calculation) in the new encoding first. If a scenario
that has strictly more help for you comes out lower, test the model; do not explain the gap. A gap under about 2 points is not a
recommendation.
