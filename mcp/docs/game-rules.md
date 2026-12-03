# Pokémon TCG rules (core summary)

> Written in our own words for the rotomi MCP server and checked against the official Pokémon TCG
> rulebook (web rulebook, Mega Evolution – Delta Reign, last updated November 2026). It is a summary, not
> the rulebook: for a ruling that matters, check the official text, and always read the card's own text,
> which overrides everything below. Extend or correct this file freely; the server serves whatever it
> contains. Sections are the `##` headings (`get_rules {section}`).

## Deck and setup

- A deck is exactly 60 cards. At most 4 cards with the same **name**, except basic Energy (any number).
  At least 1 Basic Pokémon. At most 1 ACE SPEC card in total, and at most 1 Radiant Pokémon.
- What counts as a name: a Level is not part of the name (Gengar LV.43 and Gengar are the same name);
  "ex", a Radiant prefix, and owner or form names ("Alolan", "Rocket's", "Brock's") are part of the name,
  so Miraidon and Miraidon ex are different names. When evolving, the "Evolves from" name must match
  the Pokémon's name.
- Setup: shuffle, draw 7 cards, a coin flip decides who goes first. Put a Basic Pokémon face down as the
  Active Pokémon and up to 5 more Basic Pokémon face down on the Bench, then set the top 6 cards of the deck
  aside face down as Prize cards, then flip the Pokémon face up.
- The Bench holds at most 5 Pokémon (unless a card says otherwise).

### Mulligan

- A player with no Basic Pokémon in the opening hand reveals the hand, shuffles it into the deck and draws 7 again,
  repeating until there is a Basic.
- If both players mulligan, both just start over (no extra cards for anyone).
- If only one player mulligans, the other may draw one card for each extra mulligan taken; any Basic Pokémon among those
  cards may be put on the Bench.

## Turn structure

1. **Draw** a card. A player with no card to draw at the start of their turn loses.
2. **Main phase**: do any of the following, in any order (see below).
3. **Attack** (optional). Attacking ends the turn, so everything else is done before.
4. **Pokémon Checkup** between turns (see special conditions).

### What you may do in the main phase

- Put any number of Basic Pokémon from hand onto the Bench (while there is room).
- **Evolve** any number of Pokémon, Active or Benched, by playing the matching card from hand on top of the Pokémon it
  evolves from. The Pokémon keeps attached cards and damage counters; effects from attacks and Asleep, Confused and
  Poisoned end. It cannot use the attacks or Abilities of its earlier stages. A Pokémon cannot evolve the turn it was put
  into play or the turn it already evolved, and **neither player can evolve on that player's own first turn**.
- **Attach one Energy** card from hand to one of your Pokémon, once per turn (card effects can allow more).
- **Play Trainer cards**: any number of Items and Pokémon Tools; at most **one Supporter per turn**, and **the player who
  goes first cannot play a Supporter on their first turn**; at most one Stadium per turn. Follow the card's text; Item and
  Supporter cards go to the discard pile afterwards.
- **Stadium**: it stays in play. Only one Stadium is in play at a time; a new one discards the old one. A Stadium with the same
  name as the one in play cannot be played.
- **Retreat** the Active Pokémon once per turn: discard Energy from it equal to the number of Energy symbols in its Retreat Cost
  (no symbols: it retreats free), then switch it with a Benched Pokémon. Damage counters and attached cards stay with each Pokémon.
  Asleep and Paralyzed Pokémon cannot retreat. You can still attack with the new Active Pokémon.
- **Use Abilities** as many times as the ability allows (the text says "once during your turn" when limited). An Ability is not an
  attack, so you can use Abilities and still attack. Abilities work from the Active Spot and the Bench.
- **The player who goes first skips the attack step on their first turn.**

## Attacking and damage

- Attack steps: choose an attack and check the Energy cost is attached (Colorless can be paid by any Energy; a cost of 0 needs none),
  apply effects that alter or cancel the attack (for example a coin flip forced by an earlier attack), if Confused flip a coin (tails:
  the attack does not happen and the attacker takes 3 damage counters), make the attack's choices, do what it says (coin flips),
  apply effects that happen before damage, do the damage, then the other effects.
- Whatever counts as an attack: anything on the Pokémon that is not an Ability, even if it does no damage.
- **Damage calculation**, in this order: (1) base damage printed next to the attack, as changed by its text (×, −, +);
  an attack that *places damage counters* is not calculated at all, the counters just go on, unaffected by Weakness, Resistance or
  other effects; (2) effects from Trainer cards or other effects on the attacker (stop here if the damage is 0); (3) add the defender's
  Weakness (usually ×2); (4) subtract the defender's Resistance (usually −30); (5) effects on the defending Active Pokémon (for example
  "takes 20 less damage"); (6) one damage counter per 10 final damage; 0 or less places none.
- **Weakness and Resistance apply only to the opponent's Active Pokémon**, never to damage on Benched Pokémon.
- A Pokémon with damage counters worth at least its HP is **Knocked Out**: it and all cards attached to it go to the discard pile.
- The opponent of the Knocked Out Pokémon's owner takes Prize cards into their hand: **1 normally; Pokémon ex, V, VSTAR and Tera Pokémon ex
  are worth 2; Mega Evolution Pokémon ex are worth 3.** (The card's rule box says so.)
- The owner of the Knocked Out Pokémon picks a new Active Pokémon from the Bench. After a Checkup (between turns), the Pokémon with
  damage at least its HP are Knocked Out only after **both** players have done their checkups.
- When the Active Pokémon goes to the Bench in any way, it recovers from Special Conditions and the effects of attacks end.
- Tera Pokémon ex take no attack damage while on the Bench.

## Special conditions

Only the Active Pokémon can have them. Moving to the Bench, or evolving, removes all of them.

- **Asleep**: cannot attack or retreat. Checkup: flip a coin, heads recovers.
- **Burned**: Checkup: 2 damage counters (20 damage), then flip a coin, heads recovers. A new Burn replaces the old one, not stacking.
- **Confused**: before attacking flip a coin; tails: the attack does nothing and the Pokémon puts 3 damage counters on itself.
- **Paralyzed**: cannot attack or retreat. It recovers during the Pokémon Checkup after its owner's next turn.
- **Poisoned**: Checkup: 1 damage counter (10 damage). A new Poison replaces the old one, not stacking.
- Asleep, Confused and Paralyzed all rotate the card, so only the most recent of these three is in effect. Burned and Poisoned use markers
  and combine with anything: a Pokémon can be Burned, Paralyzed and Poisoned at once.

### Pokémon Checkup (between turns)

Poisoned, Burned, Asleep and Paralyzed are all applied in that order, at the same time, together with any other "between turns" effects
of Abilities or Trainer cards (the player whose turn is next decides the order of unrelated effects, but conditions happen together).
After both players have gone through it, Pokémon with no HP left are Knocked Out, new Active Pokémon are chosen and Prize cards taken.

## Winning the game

You win by: taking all your Prize cards, **or** Knocking Out all of the opponent's Pokémon in play (they have no Benched Pokémon to
replace a Knocked Out Active one), **or** the opponent having no card to draw at the start of their turn. You also win by taking your last
Prize card even if the opponent still has Pokémon.

- If both players win at the same time, they play a **tiebreaker game**: set up normally including the 6 Prize cards and a coin flip,
  but the first player to take a Prize card (or to have fewer Prize cards left) wins. If you win in both ways and the opponent wins in only
  one, you are the winner.
- Cards that tell you to draw or look at more cards than the deck holds: do it with what is there. You only lose by being unable to draw at
  the start of your turn.

## Legendary Stadiums

Legendary Stadium cards (for example Legendary Pyroduct, Mega Evolution – Delta Reign) are Stadium cards printed as **two halves**.

- Both halves have the same name and their own card numbers (Legendary Pyroduct has two different cards in the set). Four copies
  of the name is the deck limit in total, not four of each half.
- A half cannot be played alone: **both halves are played together, from the hand, as one Stadium play**. You cannot play two of the
  same half. The two halves in a hand are therefore not two separate Stadiums: playing them is one Stadium play (one per turn).
- While in play the pair counts as one card. Anywhere else (hand, deck, discard pile, Prize cards) each half is a separate card: an
  effect that finds "a Stadium card" gets only one half.
- The normal Stadium rules still apply: one Stadium card per turn, a new Stadium discards the old one, and a Stadium with the same name
  as the one in play cannot be played.
- The card database provides the effect text of a Legendary Stadium but not the printed line about combining the halves. This section
  is that rule.

## Zones and hidden information

- **Deck** (face down, shuffled by many effects), **hand** (known to its owner), **discard pile** (face up, public), **Prize cards** (face down
  and unknown to everyone until taken: they are a random part of the deck), **Active** and **Bench** (face up), **Stadium** (shared, one in play),
  cards **attached to or under** Pokémon (Energy, Tools, earlier Evolution stages), and the **Lost Zone**: out of play, cards there cannot be
  recovered and are gone for the game.
- A Prize card taken goes to the hand.
- The deck is private information, so a player searching it may choose to find nothing even if a matching card is there
  (a "failed" search). A search that finds nothing therefore does not prove the card is not in the deck, and it does not
  reveal anything to the opponent; but a revealed or taken card is public. (This convention is not in the rulebook pages
  checked above; it comes from standard play.)
- "Up to X" on an attack: any number from 0 to X; on other effects (Trainers, Abilities): 1 to X. "Any amount" allows 0.
  A search for any card you want with no kind specified must pick at least 1.

## Things that depend on the card

Everything not above is decided by card text: Abilities, Trainer effects, Special Energy, effects that last until the end of the turn or the next
turn, VSTAR Powers (one per game), and exceptions to the rules above. When unsure, say what the card text says and which rule it overrides; do not guess.
