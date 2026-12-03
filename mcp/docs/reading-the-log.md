# Reading rotomi's output

How to interpret what `describe_position` returns, and how far to trust it. For the Pokémon rules
themselves see `get_rules`.

## Whose game is this

- Replays are recorded from one player's seat. That player is `recorder`, shown as `red` in `players`.
  Their hand is known (`hand.knownCards`). The opponent's (`blue`) hand is mostly unknown: expect
  `unknownCards > 0` and only the cards the log happened to name.
- Neither deck's order is known. `deck` is only a count. Prize cards are unknown until taken
  (`prizes.takenCards` lists those that were), so the real deck contents are the unseen cards minus the prizes.
- A search that took no card from the deck does not mean the card is absent: deck searches may be failed on purpose.
  Do not count a failed search as evidence about the deck's contents.
- Never state the opponent's hand as fact. Say what is known and what is not.

## What a step is

A position is one `section` (Setup, a Turn, a Pokémon Checkup, the Result) and one `group` in it: a
single action and the detail lines below it ("played X", "drew 2 cards", an attack with its damage).
The board is the state **after** that step. `step.lines` are the log lines of the step, `step.moves`
where each card went.

## Inferred versus logged

The log states what happened but rarely where a card came from.

- A move with `inferred: true` is a guess ("probably from the deck"), not something the log said.
- `ambiguities` lists lines that could mean several same-name Pokémon (for example two Ho-Oh ex on the
  Bench). `options` are the candidates, `assumed` is the one used, `decidedByUser: true` means the person who
  made the link picked it and it is reliable; false means a default.
- `problems` are lines the viewer could not make sense of. If the position looks wrong, check these first
  and say that the data may be off instead of building an argument on it.

## Cards

- `card.id` is the log's printing id (`sv1_173`). Different printings of the same card have different ids,
  so compare cards by `name`, not id.
- `cardText` (keyed by id) is the full card text from the card database. Use it; do not rely on memory for
  what a card does. `cardTextMissing` lists cards without text: say so rather than guessing.
- Legendary Stadiums are two cards: the hand can hold both halves (two ids, one name), and they are played together as one
  Stadium (see `get_rules` "Legendary Stadiums"). In play, `stadium` shows the card and `otherHalves`. Their `cardText` only
  has the effect text, not the printed rule about combining halves.
- `cardText.rule` is the card's effect text for Trainers (and the rule box for ex-type Pokémon). Some printed rule lines (like the
  Legendary Stadium one) are missing from the database, so check `get_rules` for exceptions of that kind.
- Pokémon entries show `evolvedFrom` (earlier stages underneath), `attached` (Energy and Tools), `damage`
  (total damage in points, 10 per counter) and `conditions` (Special Conditions).

## When answering

- Name your assumptions (who is the recorder, what is unknown, which moves are inferred).
- Quote the card text that matters instead of paraphrasing from memory.
- If a question needs something the data cannot give (the opponent's hand, the order of a deck), say so and
  answer with probabilities or conditions on it instead.

## Cards taken by choice (`tutoring`)

A random draw tells you little about a hidden hand; a **search** tells you a lot: the player chose what they got, and need not show it.
`describe_position` has `tutoring.searches`, every step up to the position where a player moved cards from deck to hand with a
card whose text says to search the deck (or to look at the top cards and take some). Each entry has the player, the source card,
how many cards and their names when the log shows them (`cards: null` when it only gives the count).

When judging what the opponent can do next, assume they still hold what they searched for, unless `possiblyDisruptedBy` lists a
later step that shuffled or discarded their hand (Iono-style effects, a discard-the-hand Supporter), or the log shows the cards
were played since. Say that this is an assumption.
