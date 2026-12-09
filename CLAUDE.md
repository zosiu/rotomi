# rotomi

## Pokémon TCG questions: use the rotomi MCP tools

For any question about a Pokémon TCG situation, call the rotomi tools. Do not answer from memory or estimate by hand. This holds with or without a replay link.

- "Which route / line / order gives me the better chance?", "what are my chances of ...", "should I play X before Y", sequencing of searches, draws, shuffles, Prize effects: use `draw_chain`, with each route as an entry in `alternatives`. Describe the situation yourself when there is no link (`deck_size`, `hand`, `in_play`, `discard`, and facts such as `copies`, `in_deck`, `prized`, `in_top`).
- Read every card's text with `lookup_card` before you translate it into events. If the printing found does not have the Ability or attack the user named, ask the user which printing they mean (set and number). Never guess what a card does.
- Users abbreviate and misspell card names ("Petrel" is "Team Rocket's Petrel", "Scarmory" is "Skarmory"), and an Ability name ("Metal Maker") is not a card name. When `lookup_card` says not found, retry with the official name you know, or `Name SET number` (`Metang TEF 114`), before asking the user.
- A single plain draw chance: `draw_odds`. A replay link: `odds_state` first, then add the facts you know.
- Always pass the player's decklist to `odds_state` and `describe_position` when you have it. Only then do they report which unseen cards are known to be in the deck (`knownInDeck`, already in `facts.in_deck`) and each unseen card's chance of being Prized (`prizeReading`). Use those; do not work Prize odds out yourself.
- Multi-move turn plans: run them through `check_plan` before presenting them. Without a replay, describe the turn yourself (`active`, `bench` with attached Energy, `hand`, `discard`, `stadium`, `turn_number`, `going_first`, and what the turn already used) and omit `link`; `legal_actions` works the same way.

- Your first `draw_chain` call has at most 4 actions and at most one hand reset (`shuffle_hand`); split a big turn into parts and combine them in the answer.
- Keep each `draw_chain` call small: one question per call (order, playbook after a reveal, `cases` for unknowns like Prize configurations), certain things as starting facts, only choices that matter. A run that says "Too many states" is not retried: split it.

The server's own instructions and `mcp/README.md` have the details.
