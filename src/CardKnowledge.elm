module CardKnowledge exposing
    ( Appearance(..)
    , Target(..)
    , Entry
    , Rule(..)
    , TargetEntry
    , entries
    , isPairedStadium
    , rulesOf
    , comboPartsOf
    , expand
    , targetEntries
    , targetsOf
    )

{-| Card-by-card knowledge: the ONLY place that names specific cards.

The log says what happened ("played Wondrous Patch", "attached Basic Psychic
Energy") but rarely where a card came from. For most cards the generic rules in
Enrich are enough. A card whose effect moves cards in a way the log doesn't
reveal gets one `Entry` below.

To support a new card:
  1. Add an `Entry` to `entries` (name, how the log shows it, the rule, a note
     quoting what the card does).
  2. For an attack or ability, give both the Pokémon's name and the move's.
  3. If no existing `Rule` describes its effect, add one and handle it in
     Enrich (search for the Rule constructor there).

Kinds of knowledge, kept apart on purpose:

  * `Rule` / `entries`: where a card's cards COME FROM or go, which the log does not say.
    The rules audit can suggest these from the card text, and `rules-audit:apply` writes them.
  * `Target` / `targetEntries`: which Pokémon an effect LANDS on (an attach, placed damage counters),
    when the log's line is ambiguous between copies of a Pokémon. A CONVENIENCE: without them the replay
    still works, the viewer just asks the user which copy was meant. Rules are the priority: a missing
    rule makes the replay wrong, a missing target only makes it ask.

  * `Combo`: a Rule made of other Rules, for a card that does several of those things in one go. List the
    parts; everything reads them as if each had its own entry.

To review what's covered, read `entries` and `targetEntries`: one line of data per card.
To find cards that probably need an entry before a replay breaks, run
`npm run rules-audit` (see scripts/rules-audit.js).

-}

import Action exposing (Action(..), ActionGroup)


{-| How the card appears as a group's top line in the log. -}
type Appearance
    = PlayedTrainer String
      -- ^ "A played Wondrous Patch."
    | UsedMove { pokemon : String, move : String }
      -- ^ "A's (sv5_114) Metang used Metal Maker."  An attack or ability is
      -- identified by the Pokémon AND the move: different Pokémon can share a
      -- move name and do different things.
    | UsedMoveByAny String
      -- ^ A move granted by a card (a Pokémon Tool) so any Pokémon can use it:
      -- "A's (id) Munkidori used Evolution." Identified by the move alone.
    | Activated String
      -- ^ "(id) Boomerang Energy was activated."


{-| What the card does that the log leaves out. -}
type Rule
    = -- Cards it shuffles into the deck come from the discard pile (not the hand).
      ShufflesFromDiscard
    | -- Energy it attaches comes from the discard pile (not the hand).
      AttachesFromDiscard
    | -- The cards it moves to the hand come off the board, not the discard pile:
      -- a Pokémon and the cards attached to it, or just attached Energy (the log
      -- lists them, but not where they were).
      ReturnsFromBoardToHand
    | -- Energy it attaches is moved from another of the player's Pokémon (the
      -- log only shows the attach, not where the energy came from).
      AttachesFromBoard
    | -- The cards it discards come off the top of the deck (not the hand).
      DiscardsFromDeck
    | -- The cards it discards come from the player's own hand (what an unmarked discard already means: written out
      -- so a combo can say "this discard is from the hand").
      DiscardsFromHand
    | -- It shuffles chosen Pokémon of the opponent's Bench into the opponent's deck
      -- with everything attached to them or under them, though the log lists only
      -- the Pokémon and credits the line to the player using it.
      ShufflesOpponentBench
    | -- The cards it discards are the OPPONENT's hand, although the log credits
      -- the line to the player who played it.
      DiscardsFromOpponentHand
    | -- A card it discards that is a Pokémon in play (not in hand) comes off the board and leaves play.
      DiscardsFromBoard
    | -- The Pokémon it puts into play (onto the Bench, or the Active Spot) come from the discard pile, although
      -- the log words it as a draw ("drew Duskull and played it to the Bench").
      PlaysFromDiscard
    | -- Playing it takes a second copy of the same card (matched by name) from the hand too ("You must play 2
      -- Transformation Tome cards at once"); the log shows only one played card.
      PlaysTwoCopies
    | -- A card it puts on top of the deck comes from the discard pile (not the hand).
      PutsOnDeckFromDiscard
    | -- Several of the rules above at once, in the order the log lists their effects: the first discard line follows
      -- the first discarding rule, the second line the second one, and so on (the last rule covers any further lines).
      Combo (List Rule)


{-| Which Pokémon an effect lands on, for a card whose log line is ambiguous between copies of a Pokémon.
Only narrows the viewer's questions: nothing breaks without it. -}
type Target
    = -- Energy it attaches goes to the copy of the Pokémon played most recently
      -- (it can only be used as the Pokémon is played from the hand).
      NewestCopy
    | -- Everything it attaches goes to one Pokémon: only the first attach needs
      -- working out, the rest follow it.
      OnePokemon
    | -- Energy it moves leaves the player's Active Pokémon (the attacker that
      -- triggered it), so there is no need to ask which Pokémon held it.
      FromActive
    | -- Damage counters it places go on the opponent's Active Pokémon.
      CountersOnActive
    | -- Damage counters it places go on the opponent's Benched Pokémon.
      CountersOnBench


type alias TargetEntry =
    { name : String
    , appearsAs : Appearance
    , target : Target
    , note : String
    }


type alias Entry =
    { name : String
    , appearsAs : Appearance
    , rule : Rule
    , note : String
    }


{-| Legendary Stadiums come as two different halves (each its own card id, same
name) that are placed and leave play together. The log shows the placing as
"attached (half 2) to (half 1)" then "played (half 1) to the Stadium spot", and
the leaving as a discard of each half. -}
isPairedStadium : String -> Bool
isPairedStadium name =
    List.member name [ "Legendary Pyroduct", "Legendary Summit", "Legendary Trench" ]


{-| Every card we have special knowledge about. Keep alphabetical by name. -}
entries : List Entry
entries =
    [ { name = "Alomomola"
      , appearsAs = UsedMove { pokemon = "Alomomola", move = "Gentle Fin" }
      , rule = PlaysFromDiscard
      , note = "Once during your turn, if this Pokémon is in the Active Spot, you may put a Basic Pokémon with 70 HP or less from your discard pile onto your Bench."
      }
    , { name = "Archaludon ex"
      , appearsAs = UsedMove { pokemon = "Archaludon ex", move = "Assemble Alloy" }
      , rule = AttachesFromDiscard
      , note = "When you play this Pokémon from your hand to evolve 1 of your Pokémon during your turn, you may attach up to 2 Basic [ M ] Energy cards from your discard pile to your [ M ] Pokémon in any way you like."
      }
    , { name = "Avalugg"
      , appearsAs = UsedMove { pokemon = "Avalugg", move = "Iceberg Breaker" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 6 cards of your deck, and this attack does 60 damage for each Basic [ W ] Energy card you discarded in this way."
      }
    , { name = "Azumarill ex"
      , appearsAs = UsedMove { pokemon = "Azumarill ex", move = "Bubble Gathering" }
      , rule = AttachesFromBoard
      , note = "As often as you like during your turn, you may use this Ability. Move an Energy from 1 of your other Pokémon to this Pokémon."
      }
    , { name = "Blaziken ex"
      , appearsAs = UsedMove { pokemon = "Blaziken ex", move = "Seething Spirit" }
      , rule = AttachesFromDiscard
      , note = "Once during your turn, you may attach a Basic Energy card from your discard pile to 1 of your Pokémon."
      }
    , { name = "Blissey ex"
      , appearsAs = UsedMove { pokemon = "Blissey ex", move = "Happy Switch" }
      , rule = AttachesFromBoard
      , note = "Once during your turn, you may move a Basic Energy from 1 of your Pokémon to another of your Pokémon."
      }
    , { name = "Boomerang Energy"
      , appearsAs = Activated "Boomerang Energy"
      , rule = AttachesFromDiscard
      , note = "Discarded by an attack's cost, it attaches itself again from the discard pile."
      }
    , { name = "Brilliant Blender"
      , appearsAs = PlayedTrainer "Brilliant Blender"
      , rule = DiscardsFromDeck
      , note = "Search your deck for up to 5 cards and discard them. Then, shuffle your deck."
      }
    , { name = "Caretaker"
      , appearsAs = PlayedTrainer "Caretaker"
      , rule = ShufflesFromDiscard
      , note = "Draw 2 cards. If you drew any cards in this way and if Community Center is in play, shuffle this Caretaker into your deck instead of discarding it."
      }
    , { name = "Castform Sunny Form"
      , appearsAs = UsedMove { pokemon = "Castform Sunny Form", move = "Sunny Assist" }
      , rule = AttachesFromBoard
      , note = "Move all Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Centiskorch"
      , appearsAs = UsedMove { pokemon = "Centiskorch", move = "Controlled Burn" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 2 cards of your opponent's deck."
      }
    , { name = "Chien-Pao"
      , appearsAs = UsedMove { pokemon = "Chien-Pao", move = "Icicle Loop" }
      , rule = ReturnsFromBoardToHand
      , note = "Put an Energy attached to this Pokémon into your hand."
      }
    , { name = "Coalossal"
      , appearsAs = UsedMove { pokemon = "Coalossal", move = "Cragalanche" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 2 cards of your opponent's deck."
      }
    , { name = "Cobalion ex"
      , appearsAs = UsedMove { pokemon = "Cobalion ex", move = "Metal Road" }
      , rule = AttachesFromBoard
      , note = "Once during your turn, when this Pokémon moves from your Bench to the Active Spot, you may use this Ability. Move any amount of [ M ] Energy from your other Pokémon to this Pokémon."
      }
    , { name = "Combee"
      , appearsAs = UsedMove { pokemon = "Combee", move = "Bug Out" }
      , rule = DiscardsFromDeck
      , note = "Reveal the bottom 7 cards of your deck, and this attack does 50 damage for each Pokémon you find there that has the Bug Out attack. Then, shuffle any revealed Pokémon back into your deck. Discard the other cards."
      }
    , { name = "Combee"
      , appearsAs = UsedMove { pokemon = "Combee", move = "Fade Out" }
      , rule = ReturnsFromBoardToHand
      , note = "Put this Pokémon and all attached cards into your hand."
      }
    , { name = "Cornerstone Mask Ogerpon"
      , appearsAs = UsedMove { pokemon = "Cornerstone Mask Ogerpon", move = "Mountain Ramming" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your opponent's deck."
      }
    , { name = "Crawdaunt"
      , appearsAs = UsedMove { pokemon = "Crawdaunt", move = "Snip Snip" }
      , rule = DiscardsFromDeck
      , note = "Flip 2 coins. For each heads, discard the top card of your opponent's deck."
      }
    , { name = "Dedenne"
      , appearsAs = UsedMove { pokemon = "Dedenne", move = "Tail Generator" }
      , rule = AttachesFromDiscard
      , note = "Choose Basic [ L ] Energy cards from your discard pile up to the amount of Energy attached to all of your opponent's Pokémon and attach them to your [ L ] Pokémon in any way you like."
      }
    , { name = "Deino"
      , appearsAs = UsedMove { pokemon = "Deino", move = "Stomp Off" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your opponent's deck."
      }
    , { name = "Dewgong"
      , appearsAs = UsedMove { pokemon = "Dewgong", move = "Wash Out" }
      , rule = AttachesFromBoard
      , note = "As often as you like during your turn, you may use this Ability. Move a [ W ] Energy from 1 of your Benched Pokémon to your Active Pokémon."
      }
    , { name = "Dialga"
      , appearsAs = UsedMove { pokemon = "Dialga", move = "Reversed Clock" }
      , rule = ShufflesFromDiscard
      , note = "Shuffle up to 3 in any combination of Pokémon and Basic Energy cards from your discard pile into your deck."
      }
    , { name = "Dipplin"
      , appearsAs = UsedMove { pokemon = "Dipplin", move = "Energy Loop" }
      , rule = ReturnsFromBoardToHand
      , note = "Put an Energy attached to this Pokémon into your hand."
      }
    , { name = "Drifblim"
      , appearsAs = UsedMove { pokemon = "Drifblim", move = "Balloon Return" }
      , rule = ReturnsFromBoardToHand
      , note = "Put this Pokémon and all attached cards into your hand."
      }
    , { name = "Drilbur"
      , appearsAs = UsedMove { pokemon = "Drilbur", move = "Burrow" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your opponent's deck."
      }
    , { name = "Drilbur"
      , appearsAs = UsedMove { pokemon = "Drilbur", move = "Dig Dig Dig" }
      , rule = DiscardsFromDeck
      , note = "When you play this Pokémon from your hand onto your Bench during your turn, you may search your deck for up to 3 Basic [ F ] Energy cards and discard them. Then, shuffle your deck."
      }
    , { name = "Druddigon"
      , appearsAs = UsedMove { pokemon = "Druddigon", move = "Dragon's Fury" }
      , rule = AttachesFromDiscard
      , note = "Attach a Basic [ R ] Energy card from your discard pile to 1 of your [ N ] Pokémon."
      }
    , { name = "Durant ex"
      , appearsAs = UsedMove { pokemon = "Durant ex", move = "Sudden Shearing" }
      , rule = DiscardsFromDeck
      , note = "When you play this Pokémon from your hand onto your Bench during your turn, you may discard the top card of your opponent's deck."
      }
    , { name = "Duskull"
      , appearsAs = UsedMove { pokemon = "Duskull", move = "Come and Get You" }
      , rule = PlaysFromDiscard
      , note = "Put up to 3 Duskull from your discard pile onto your Bench."
      }
    , { name = "Eelektrik"
      , appearsAs = UsedMove { pokemon = "Eelektrik", move = "Dynamotor" }
      , rule = AttachesFromDiscard
      , note = "Once during your turn, you may attach a Basic Lightning Energy card from your discard pile to 1 of your Benched Pokémon."
      }
    , { name = "Emolga"
      , appearsAs = UsedMove { pokemon = "Emolga", move = "Sky Return" }
      , rule = ReturnsFromBoardToHand
      , note = "Put this Pokémon and all attached cards into your hand."
      }
    , { name = "Energy Recycler"
      , appearsAs = PlayedTrainer "Energy Recycler"
      , rule = ShufflesFromDiscard
      , note = "Shuffle up to 4 Basic Energy cards from your discard pile into your deck."
      }
    , { name = "Energy Switch"
      , appearsAs = PlayedTrainer "Energy Switch"
      , rule = AttachesFromBoard
      , note = "Move a basic Energy from 1 of your Benched Pokémon to your Active Pokémon."
      }
    , { name = "Excadrill"
      , appearsAs = UsedMove { pokemon = "Excadrill", move = "Digging Claw" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your opponent's deck."
      }
    , { name = "Explorer's Guidance"
      , appearsAs = PlayedTrainer "Explorer's Guidance"
      , rule = DiscardsFromDeck
      , note = "Look at the top 6 cards of your deck and put 2 of them into your hand. Discard the other cards."
      }
    , { name = "Ferrothorn"
      , appearsAs = UsedMove { pokemon = "Ferrothorn", move = "Startling Drop" }
      , rule = DiscardsFromDeck
      , note = "During your opponent's turn, if this Pokémon is discarded from your deck by an effect of an attack or Ability from your opponent's Pokémon, or by an effect of your opponent's Item or Supporter cards, discard the top 8 cards of your opponent's deck."
      }
    , { name = "Flygon"
      , appearsAs = UsedMove { pokemon = "Flygon", move = "Sandy Flapping" }
      , rule = DiscardsFromDeck
      , note = "Once during your turn, when you play this Pokémon from your hand to evolve 1 of your Pokémon, you may use this Ability. You may also use this Ability if this Pokémon is in the Active Spot and is Knocked Out by damage from an attack from your opponent's Pokémon. Discard the top 2 cards of your opponent's deck."
      }
    , { name = "Fraxure"
      , appearsAs = UsedMove { pokemon = "Fraxure", move = "Dragon Pulse" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your deck."
      }
    , { name = "Frosmoth"
      , appearsAs = UsedMove { pokemon = "Frosmoth", move = "Cold Cyclone" }
      , rule = AttachesFromBoard
      , note = "Move a [ W ] Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Furfrou"
      , appearsAs = UsedMove { pokemon = "Furfrou", move = "Energy Assist" }
      , rule = AttachesFromDiscard
      , note = "Attach a Basic Energy card from your discard pile to 1 of your Benched Pokémon."
      }
    , { name = "Gardevoir ex"
      , appearsAs = UsedMove { pokemon = "Gardevoir ex", move = "Psychic Embrace" }
      , rule = AttachesFromDiscard
      , note = "As often as you like during your turn, you may attach a Basic Psychic Energy card from your discard pile to 1 of your Psychic Pokémon. If you attached Energy to a Pokémon in this way, put 2 damage counters on that Pokémon."
      }
    , { name = "Glass Trumpet"
      , appearsAs = PlayedTrainer "Glass Trumpet"
      , rule = AttachesFromDiscard
      , note = "You can use this card only if you have any Tera Pokémon in play. Choose up to 2 of your Benched [ C ] Pokémon and attach a Basic Energy card from your discard pile to each of them."
      }
    , { name = "Goodra"
      , appearsAs = UsedMove { pokemon = "Goodra", move = "Dragon Pulse" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your deck."
      }
    , { name = "Grafaiai"
      , appearsAs = UsedMove { pokemon = "Grafaiai", move = "Mischievous Painting" }
      , rule = AttachesFromDiscard
      , note = "Attach up to 3 Energy cards from your opponent's discard pile to their Pokémon in any way you like."
      }
    , { name = "Great Haul Net"
      , appearsAs = PlayedTrainer "Great Haul Net"
      , rule = ShufflesFromDiscard
      , note = "Choose 1 or both: • Shuffle up to 3 [ W ] Pokémon from your discard pile into your deck. • Shuffle up to 3 Basic [ W ] Energy cards from your discard pile into your deck."
      }
    , { name = "Great Tusk"
      , appearsAs = UsedMove { pokemon = "Great Tusk", move = "Land Collapse" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your opponent's deck. If you played an Ancient Supporter card from your hand during this turn, discard 3 more cards in this way."
      }
    , { name = "Gurdurr"
      , appearsAs = UsedMove { pokemon = "Gurdurr", move = "Hammer Arm" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your opponent's deck."
      }
    , { name = "Handheld Fan"
      , appearsAs = Activated "Handheld Fan"
      , rule = AttachesFromBoard
      , note = "If the Pokémon this is attached to is Active and is damaged by an attack, move an Energy from the Attacking Pokémon to 1 of your opponent's Benched Pokémon."
      }
    , { name = "Haxorus"
      , appearsAs = UsedMove { pokemon = "Haxorus", move = "Dragon Pulse" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 3 cards of your deck."
      }
    , { name = "Heat Rotom ex"
      , appearsAs = UsedMove { pokemon = "Heat Rotom ex", move = "Rewarm" }
      , rule = ShufflesFromDiscard
      , note = "This attack does 30 damage for each Basic [ R ] Energy card in your discard pile. Then, shuffle those cards into your deck."
      }
    , { name = "Heavy Baton"
      , appearsAs = Activated "Heavy Baton"
      , rule = AttachesFromBoard
      , note = "If the Pokémon this card is attached to has a Retreat Cost of exactly 4, is in the Active Spot, and is Knocked Out by damage from an attack from your opponent's Pokémon, move up to 3 Basic Energy cards from that Pokémon to your Benched Pokémon in any way you like."
      }
    , { name = "Hippowdon"
      , appearsAs = UsedMove { pokemon = "Hippowdon", move = "Twister Spewing" }
      , rule = DiscardsFromDeck
      , note = "If you played Tarragon from your hand during this turn, discard the top 3 cards of your opponent's deck."
      }
    , { name = "Ho-Oh"
      , appearsAs = UsedMove { pokemon = "Ho-Oh", move = "Flames of Revival" }
      , rule = PlaysFromDiscard
      , note = "Put up to 3 Basic Pokémon from your discard pile onto your Bench."
      }
    , { name = "Hole-Digging Shovel"
      , appearsAs = PlayedTrainer "Hole-Digging Shovel"
      , rule = DiscardsFromDeck
      , note = "Discard the top 2 cards of your deck."
      }
    , { name = "Hydreigon ex"
      , appearsAs = UsedMove { pokemon = "Hydreigon ex", move = "Crashing Headbutt" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 3 cards of your opponent's deck."
      }
    , { name = "Iron Leaves ex"
      , appearsAs = UsedMove { pokemon = "Iron Leaves ex", move = "Rapid Vernier" }
      , rule = AttachesFromBoard
      , note = "When you play this Pokémon from your hand onto your Bench during your turn, you may switch it with your Active Pokémon. If you do, you may move any amount of Energy from your other Pokémon to this Pokémon."
      }
    , { name = "Iron Thorns"
      , appearsAs = UsedMove { pokemon = "Iron Thorns", move = "Destructo-Press" }
      , rule = DiscardsFromDeck
      , note = "Reveal the top 5 cards of your deck. This attack does 70 damage for each Future card you find there. Then, discard those Future cards and shuffle the other cards back into your deck."
      }
    , { name = "Iron Thorns ex"
      , appearsAs = UsedMove { pokemon = "Iron Thorns ex", move = "Volt Cyclone" }
      , rule = AttachesFromBoard
      , note = "Move an Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Iron Treads"
      , appearsAs = UsedMove { pokemon = "Iron Treads", move = "Wheel Pass" }
      , rule = AttachesFromBoard
      , note = "Move an Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Jirachi"
      , appearsAs = UsedMove { pokemon = "Jirachi", move = "Swelling Wish" }
      , rule = AttachesFromDiscard
      , note = "Attach a Basic Energy card from your discard pile to 1 of your Benched Pokémon."
      }
    , { name = "Keldeo"
      , appearsAs = UsedMove { pokemon = "Keldeo", move = "Reflect Energy" }
      , rule = AttachesFromBoard
      , note = "Move an Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Kingdra ex"
      , appearsAs = UsedMove { pokemon = "Kingdra ex", move = "King's Order" }
      , rule = PlaysFromDiscard
      , note = "Put up to 3 [ W ] Pokémon from your discard pile onto your Bench."
      }
    , { name = "Kyogre"
      , appearsAs = UsedMove { pokemon = "Kyogre", move = "Riptide" }
      , rule = ShufflesFromDiscard
      , note = "This attack does 20 damage for each Basic [ W ] Energy card in your discard pile. Then, shuffle those cards into your deck."
      }
    , { name = "Landorus"
      , appearsAs = UsedMove { pokemon = "Landorus", move = "Abundant Harvest" }
      , rule = AttachesFromDiscard
      , note = "Attach a Basic [ F ] Energy card from your discard pile to this Pokémon."
      }
    , { name = "Landorus"
      , appearsAs = UsedMove { pokemon = "Landorus", move = "Fist of Focus" }
      , rule = AttachesFromDiscard
      , note = "Attach an Energy card from your discard pile to this Pokémon."
      }
    , { name = "Landorus"
      , appearsAs = UsedMove { pokemon = "Landorus", move = "Screw Knuckle" }
      , rule = ReturnsFromBoardToHand
      , note = "Put an Energy attached to this Pokémon into your hand."
      }
    , { name = "Latios"
      , appearsAs = UsedMove { pokemon = "Latios", move = "Lustrous Assist" }
      , rule = AttachesFromBoard
      , note = "Once during your turn, when your Mega Latias ex moves from your Bench to the Active Spot, you may use this Ability. Move any amount of Energy from your Benched Pokémon to your Active Pokémon."
      }
    , { name = "Lillie's Comfey"
      , appearsAs = UsedMove { pokemon = "Lillie's Comfey", move = "Fade Out" }
      , rule = ReturnsFromBoardToHand
      , note = "Put this Pokémon and all attached cards into your hand."
      }
    , { name = "Litwick"
      , appearsAs = UsedMove { pokemon = "Litwick", move = "Brighten and Burn" }
      , rule = DiscardsFromDeck
      , note = "Look at the top card of your deck. You may discard that card."
      }
    , { name = "Lycanroc"
      , appearsAs = UsedMove { pokemon = "Lycanroc", move = "Spike-Clad" }
      , rule = AttachesFromDiscard
      , note = "When you play this Pokémon from your hand to evolve 1 of your Pokémon during your turn, you may attach up to 2 Spiky Energy cards from your discard pile to this Pokémon."
      }
    , { name = "Lycanroc"
      , appearsAs = UsedMove { pokemon = "Lycanroc", move = "Turbo Edge" }
      , rule = AttachesFromDiscard
      , note = "Attach up to 2 Basic [ F ] Energy cards from your discard pile to your Benched Pokémon in any way you like."
      }
    , { name = "Magcargo ex"
      , appearsAs = UsedMove { pokemon = "Magcargo ex", move = "Ground Burn" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of each player's deck. This attack does 140 more damage for each Energy card discarded in this way."
      }
    , { name = "Magneton"
      , appearsAs = UsedMove { pokemon = "Magneton", move = "Overvolt Discharge" }
      , rule = AttachesFromDiscard
      , note = "Once during your turn, you may attach up to 3 Basic Energy cards from your discard pile to your [ L ] Pokémon in any way you like. If you use this Ability, this Pokémon is Knocked Out."
      }
    , { name = "Masquerain"
      , appearsAs = UsedMove { pokemon = "Masquerain", move = "Bug Out" }
      , rule = DiscardsFromDeck
      , note = "Reveal the bottom 7 cards of your deck, and this attack does 50 damage for each Pokémon you find there that has the Bug Out attack. Then, shuffle any revealed Pokémon back into your deck. Discard the other cards."
      }
    , { name = "Maushold"
      , appearsAs = UsedMove { pokemon = "Maushold", move = "Gnaw Together" }
      , rule = DiscardsFromDeck
      , note = "Flip a coin for each Maushold you have in play. For each heads, discard the top 2 cards of your opponent's deck."
      }
    , { name = "Mega Abomasnow ex"
      , appearsAs = UsedMove { pokemon = "Mega Abomasnow ex", move = "Hammer-lanche" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 6 cards of your deck, and this attack does 100 damage for each Basic [ W ] Energy card that you discarded in this way."
      }
    , { name = "Mega Excadrill ex"
      , appearsAs = UsedMove { pokemon = "Mega Excadrill ex", move = "Undermine" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 2 cards of your opponent's deck."
      }
    , { name = "Mega Gengar ex"
      , appearsAs = UsedMove { pokemon = "Mega Gengar ex", move = "Void Gale" }
      , rule = AttachesFromBoard
      , note = "Move an Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Mega Greninja ex"
      , appearsAs = UsedMove { pokemon = "Mega Greninja ex", move = "Ninja Spinner" }
      , rule = ReturnsFromBoardToHand
      , note = "You may put a [ W ] Energy attached to this Pokémon into your hand and have this attack do 80 more damage."
      }
    , { name = "Mega Heracross ex"
      , appearsAs = UsedMove { pokemon = "Mega Heracross ex", move = "Mountain Ramming" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 2 cards of your opponent's deck."
      }
    , { name = "Mega Lucario ex"
      , appearsAs = UsedMove { pokemon = "Mega Lucario ex", move = "Aura Jab" }
      , rule = AttachesFromDiscard
      , note = "Attach up to 3 Basic Fighting Energy cards from your discard pile to your Benched Pokémon in any way you like."
      }
    , { name = "Mega Scrafty ex"
      , appearsAs = UsedMove { pokemon = "Mega Scrafty ex", move = "Outlaw Leg" }
      , rule = Combo [ DiscardsFromOpponentHand, DiscardsFromDeck ]
      , note = "Discard a random card from your opponent's hand. Discard the top card of your opponent's deck."
      }
    , { name = "Mega Venusaur ex"
      , appearsAs = UsedMove { pokemon = "Mega Venusaur ex", move = "Solar Transfer" }
      , rule = AttachesFromBoard
      , note = "As often as you like during your turn, you may use this Ability. Move a Basic Grass Energy from 1 of your Pokémon to another of your Pokémon."
      }
    , { name = "Meowth ex"
      , appearsAs = UsedMove { pokemon = "Meowth ex", move = "Tuck Tail" }
      , rule = ReturnsFromBoardToHand
      , note = "Put this Pokémon and all attached cards into your hand."
      }
    , { name = "Mewtwo"
      , appearsAs = UsedMove { pokemon = "Mewtwo", move = "Empower" }
      , rule = AttachesFromDiscard
      , note = "Attach up to 2 Basic Energy cards from your discard pile to 1 of your Pokémon."
      }
    , { name = "Miraidon"
      , appearsAs = UsedMove { pokemon = "Miraidon", move = "Photon Cord" }
      , rule = AttachesFromBoard
      , note = "If this Pokémon is in the Active Spot and is Knocked Out by damage from an attack from your opponent's Pokémon, move up to 2 Basic [ L ] Energy cards from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Misty's Gyarados"
      , appearsAs = UsedMove { pokemon = "Misty's Gyarados", move = "Splashing Panic" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 7 cards of your deck, and this attack does 70 damage for each Misty's Pokémon that you discarded in this way."
      }
    , { name = "Misty's Psyduck"
      , appearsAs = PlayedTrainer "Misty's Psyduck"
      , rule = Combo [ DiscardsFromDeck, DiscardsFromBoard, PutsOnDeckFromDiscard ]
      , note = "Flustered Leap, logged as \"played\" when the Pokémon is a revealed copy: discard the bottom card of your deck, discard all cards from this Pokémon and put it on top of your deck."
      }
    , { name = "Misty's Psyduck"
      , appearsAs = UsedMove { pokemon = "Misty's Psyduck", move = "Flustered Leap" }
      , rule = Combo [ DiscardsFromDeck, DiscardsFromBoard, PutsOnDeckFromDiscard ]
      , note = "Once during your turn, if this Pokémon is on your Bench, you may discard the bottom card of your deck. If you do, discard all cards from this Pokémon and put this Pokémon on top of your deck."
      }
    , { name = "Morpeko"
      , appearsAs = UsedMove { pokemon = "Morpeko", move = "Pick and Stick" }
      , rule = AttachesFromDiscard
      , note = "Attach up to 2 Basic Energy cards from your discard pile to your Pokémon in any way you like."
      }
    , { name = "Morpeko"
      , appearsAs = UsedMove { pokemon = "Morpeko", move = "Select a Snack" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 3 cards of your deck and put 1 of them into your hand."
      }
    , { name = "Morpeko"
      , appearsAs = UsedMove { pokemon = "Morpeko", move = "Snack Seek" }
      , rule = DiscardsFromDeck
      , note = "Once during your turn, you may look at the top card of your deck. You may discard that card."
      }
    , { name = "Mudsdale"
      , appearsAs = UsedMove { pokemon = "Mudsdale", move = "Mud Stock" }
      , rule = AttachesFromDiscard
      , note = "Attach a Basic [ F ] Energy card from your discard pile to each of your Benched Pokémon."
      }
    , { name = "N's PP Up"
      , appearsAs = PlayedTrainer "N's PP Up"
      , rule = AttachesFromDiscard
      , note = "Attach a Basic Energy card from your discard pile to 1 of your Benched N's Pokémon."
      }
    , { name = "N's Plan"
      , appearsAs = PlayedTrainer "N's Plan"
      , rule = AttachesFromBoard
      , note = "Move up to 2 Energy from your Benched Pokémon to your Active Pokémon."
      }
    , { name = "Ninetales"
      , appearsAs = UsedMove { pokemon = "Ninetales", move = "Supernatural Shapeshifter" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your deck, and if that card is a Supporter card, use the effect of that card as the effect of this attack."
      }
    , { name = "Oricorio"
      , appearsAs = UsedMove { pokemon = "Oricorio", move = "Energy Assist" }
      , rule = AttachesFromDiscard
      , note = "Attach up to 2 Basic Energy cards from your discard pile to 1 of your Benched Pokémon."
      }
    , { name = "Pachirisu"
      , appearsAs = UsedMove { pokemon = "Pachirisu", move = "Crackling Charge" }
      , rule = AttachesFromDiscard
      , note = "Flip 3 coins. Attach a number of Basic [ L ] Energy cards up to the number of heads from your discard pile to your Benched Pokémon in any way you like."
      }
    , { name = "Pal Pad"
      , appearsAs = PlayedTrainer "Pal Pad"
      , rule = ShufflesFromDiscard
      , note = "Shuffle 2 Supporter cards from your discard pile into your deck."
      }
    , { name = "Pawmot"
      , appearsAs = UsedMove { pokemon = "Pawmot", move = "Generator's Touch" }
      , rule = AttachesFromDiscard
      , note = "Once during your turn, you may use this Ability. Attach a Basic [ L ] Energy card from your discard pile to 1 of your Pokémon."
      }
    , { name = "Penny"
      , appearsAs = PlayedTrainer "Penny"
      , rule = ReturnsFromBoardToHand
      , note = "Put 1 of your Basic Pokémon and all attached cards into your hand."
      }
    , { name = "Philippe"
      , appearsAs = PlayedTrainer "Philippe"
      , rule = AttachesFromDiscard
      , note = "Attach up to 2 Basic [ M ] Energy cards from your discard pile to 1 of your [ M ] Pokémon."
      }
    , { name = "Powerglass"
      , appearsAs = Activated "Powerglass"
      , rule = AttachesFromDiscard
      , note = "At the end of your turn (after your attack), if the Pokémon this card is attached to is in the Active Spot, you may attach a Basic Energy card from your discard pile to it."
      }
    , { name = "Quagsire"
      , appearsAs = UsedMove { pokemon = "Quagsire", move = "Drenched Headbutt" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 3 cards of your deck. This attack does 80 damage for each Energy card you discarded in this way."
      }
    , { name = "Reboot Pod"
      , appearsAs = PlayedTrainer "Reboot Pod"
      , rule = AttachesFromDiscard
      , note = "Attach a Basic Energy card from your discard pile to each of your Future Pokémon."
      }
    , { name = "Regice ex"
      , appearsAs = UsedMove { pokemon = "Regice ex", move = "Regi Charge" }
      , rule = AttachesFromDiscard
      , note = "Attach up to 2 Basic [ W ] Energy cards from your discard pile to this Pokémon."
      }
    , { name = "Regirock ex"
      , appearsAs = UsedMove { pokemon = "Regirock ex", move = "Regi Charge" }
      , rule = AttachesFromDiscard
      , note = "Attach up to 2 Basic [ F ] Energy cards from your discard pile to this Pokémon."
      }
    , { name = "Registeel ex"
      , appearsAs = UsedMove { pokemon = "Registeel ex", move = "Regi Charge" }
      , rule = AttachesFromDiscard
      , note = "Attach up to 2 Basic [ M ] Energy cards from your discard pile to this Pokémon."
      }
    , { name = "Rockruff"
      , appearsAs = UsedMove { pokemon = "Rockruff", move = "Dig It Up" }
      , rule = DiscardsFromDeck
      , note = "Look at the top card of your deck. You may discard that card."
      }
    , { name = "Rosa's Encouragement"
      , appearsAs = PlayedTrainer "Rosa's Encouragement"
      , rule = AttachesFromDiscard
      , note = "You can use this card only if you have more Prize cards remaining than your opponent. Attach up to 2 Basic Energy cards from your discard pile to 1 of your Stage 2 Pokémon."
      }
    , { name = "Sacred Ash"
      , appearsAs = PlayedTrainer "Sacred Ash"
      , rule = ShufflesFromDiscard
      , note = "Shuffle up to 5 Pokémon from your discard pile into your deck."
      }
    , { name = "Salamence ex"
      , appearsAs = UsedMove { pokemon = "Salamence ex", move = "Dragon Pulse" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 2 cards of your deck."
      }
    , { name = "Salamence ex"
      , appearsAs = UsedMove { pokemon = "Salamence ex", move = "Booming Call" }
      , rule = PlaysFromDiscard
      , note = "Put up to 3 [ N ] Pokémon from your discard pile onto your Bench."
      }
    , { name = "Sandslash"
      , appearsAs = UsedMove { pokemon = "Sandslash", move = "Digging Claw" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your opponent's deck."
      }
    , { name = "Scoop Up Cyclone"
      , appearsAs = PlayedTrainer "Scoop Up Cyclone"
      , rule = ReturnsFromBoardToHand
      , note = "Put 1 of your Pokémon and all attached cards into your hand."
      }
    , { name = "Shaymin"
      , appearsAs = UsedMove { pokemon = "Shaymin", move = "Reflect Energy" }
      , rule = AttachesFromBoard
      , note = "Move an Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Shiftry"
      , appearsAs = UsedMove { pokemon = "Shiftry", move = "Energy Loop" }
      , rule = ReturnsFromBoardToHand
      , note = "Put an Energy attached to this Pokémon into your hand."
      }
    , { name = "Sinistcha ex"
      , appearsAs = UsedMove { pokemon = "Sinistcha ex", move = "Re-Brew" }
      , rule = ShufflesFromDiscard
      , note = "Put 2 damage counters on 1 of your opponent's Pokémon for each Basic [ G ] Energy card in your discard pile. Then, shuffle those Energy cards into your deck."
      }
    , { name = "Sizzlipede"
      , appearsAs = UsedMove { pokemon = "Sizzlipede", move = "Bug Out" }
      , rule = DiscardsFromDeck
      , note = "Reveal the bottom 7 cards of your deck, and this attack does 50 damage for each Pokémon you find there that has the Bug Out attack. Then, shuffle any revealed Pokémon back into your deck. Discard the other cards."
      }
    , { name = "Sizzlipede"
      , appearsAs = UsedMove { pokemon = "Sizzlipede", move = "Controlled Burn" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your opponent's deck."
      }
    , { name = "Slowking"
      , appearsAs = UsedMove { pokemon = "Slowking", move = "Seek Inspiration" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your deck, and if that card is a Pokémon that doesn't have a Rule Box, choose 1 of its attacks and use it as this attack."
      }
    , { name = "Smeargle"
      , appearsAs = UsedMove { pokemon = "Smeargle", move = "Energizing Sketch" }
      , rule = AttachesFromDiscard
      , note = "Flip 3 coins. Attach an amount of Basic Energy up to the number of heads from your discard pile to your Benched Pokémon in any way you like."
      }
    , { name = "Spinarak"
      , appearsAs = UsedMove { pokemon = "Spinarak", move = "Bug Out" }
      , rule = DiscardsFromDeck
      , note = "Reveal the bottom 7 cards of your deck, and this attack does 50 damage for each Pokémon you find there that has the Bug Out attack. Then, shuffle any revealed Pokémon back into your deck. Discard the other cards."
      }
    , { name = "Spiritomb"
      , appearsAs = UsedMove { pokemon = "Spiritomb", move = "Mountain Breaker" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your opponent's deck."
      }
    , { name = "Super Rod"
      , appearsAs = PlayedTrainer "Super Rod"
      , rule = ShufflesFromDiscard
      , note = "Put up to 3 in any combination of Pokémon and Basic Energy cards from your discard pile into your deck."
      }
    , { name = "Swoobat"
      , appearsAs = UsedMove { pokemon = "Swoobat", move = "Happy Return" }
      , rule = ReturnsFromBoardToHand
      , note = "Put 1 of your Benched Pokémon and all attached cards into your hand."
      }
    , { name = "Sylveon ex"
      , appearsAs = UsedMove { pokemon = "Sylveon ex", move = "Angelite" }
      , rule = ShufflesOpponentBench
      , note = "Choose 2 of your opponent's Benched Pokémon. Shuffle those Pokémon and all attached cards into your opponent's deck. If 1 of your Pokémon used Angelite during your last turn, this attack can't be used."
      }
    , { name = "Team Rocket's Diglett"
      , appearsAs = UsedMove { pokemon = "Team Rocket's Diglett", move = "Relentless Burrowing" }
      , rule = DiscardsFromDeck
      , note = "Flip a coin until you get tails. For each heads, discard the top card of your opponent's deck."
      }
    , { name = "Team Rocket's Larvitar"
      , appearsAs = UsedMove { pokemon = "Team Rocket's Larvitar", move = "Mountain Munch" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your opponent's deck."
      }
    , { name = "Team Rocket's Spidops"
      , appearsAs = UsedMove { pokemon = "Team Rocket's Spidops", move = "Charging Up" }
      , rule = AttachesFromDiscard
      , note = "Once during your turn, you may attach a Basic Energy card from your discard pile to this Pokémon."
      }
    , { name = "Tornadus"
      , appearsAs = UsedMove { pokemon = "Tornadus", move = "Hurricane" }
      , rule = AttachesFromBoard
      , note = "Move a Basic Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Transformation Tome"
      , appearsAs = PlayedTrainer "Transformation Tome"
      , rule = PlaysTwoCopies
      , note = "You must play 2 Transformation Tome cards at once. (This effect works one time for 2 cards.) Choose a Basic Pokémon in your discard pile and switch it with 1 of your Basic Pokémon in play."
      }
    , { name = "Tyranitar"
      , appearsAs = UsedMove { pokemon = "Tyranitar", move = "Cracking Stomp" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 2 cards of your opponent's deck."
      }
    , { name = "Tyrantrum"
      , appearsAs = UsedMove { pokemon = "Tyrantrum", move = "Wreak Havoc" }
      , rule = DiscardsFromDeck
      , note = "Flip a coin until you get tails. For each heads, discard the top card of your opponent's deck."
      }
    , { name = "Varoom"
      , appearsAs = UsedMove { pokemon = "Varoom", move = "Metal Coating" }
      , rule = AttachesFromDiscard
      , note = "Attach a Basic [ M ] Energy card from your discard pile to this Pokémon."
      }
    , { name = "Volcanion"
      , appearsAs = UsedMove { pokemon = "Volcanion", move = "Backfire" }
      , rule = ReturnsFromBoardToHand
      , note = "Put 2 [ R ] Energy attached to this Pokémon into your hand."
      }
    , { name = "Volcanion ex"
      , appearsAs = UsedMove { pokemon = "Volcanion ex", move = "Scorching Cyclone" }
      , rule = AttachesFromBoard
      , note = "Move an Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Wally's Compassion"
      , appearsAs = PlayedTrainer "Wally's Compassion"
      , rule = ReturnsFromBoardToHand
      , note = "Heal all damage from 1 of your Mega Evolution Pokémon ex. If you healed any damage in this way, put all Energy attached to that Pokémon into your hand."
      }
    , { name = "Wo-Chien"
      , appearsAs = UsedMove { pokemon = "Wo-Chien", move = "Entangling Whip" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 3 cards of your deck."
      }
    , { name = "Wondrous Patch"
      , appearsAs = PlayedTrainer "Wondrous Patch"
      , rule = AttachesFromDiscard
      , note = "Attach a Basic Psychic Energy card from your discard pile to 1 of your Benched Psychic Pokémon."
      }
    , { name = "Wooper"
      , appearsAs = UsedMove { pokemon = "Wooper", move = "Scoop Water" }
      , rule = ShufflesFromDiscard
      , note = "Shuffle up to 3 Basic [ W ] Energy cards from your discard pile into your deck."
      }
    , { name = "Xerosic's Machinations"
      , appearsAs = PlayedTrainer "Xerosic's Machinations"
      , rule = DiscardsFromOpponentHand
      , note = "Your opponent discards cards from their hand until they have 3 cards in their hand."
      }
    , { name = "Yanmega ex"
      , appearsAs = UsedMove { pokemon = "Yanmega ex", move = "Jet Cyclone" }
      , rule = AttachesFromBoard
      , note = "Move 3 Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Zarude"
      , appearsAs = UsedMove { pokemon = "Zarude", move = "Jungle Whip" }
      , rule = ReturnsFromBoardToHand
      , note = "You may put all Energy attached to this Pokémon into your hand to have this attack do 80 more damage."
      }
    , { name = "Zweilous"
      , appearsAs = UsedMove { pokemon = "Zweilous", move = "Stomp Off" }
      , rule = DiscardsFromDeck
      , note = "Discard the top 2 cards of your opponent's deck."
      }
    ]


{-| Where attaches and placed counters land, for the cards that have it. Keep alphabetical by name. -}
targetEntries : List TargetEntry
targetEntries =
    [ { name = "Alakazam"
      , appearsAs = UsedMove { pokemon = "Alakazam", move = "Powerful Hand" }
      , target = CountersOnActive
      , note = "Place 2 damage counters on your opponent's Active Pokémon for each card in your hand."
      }
    , { name = "Annihilape"
      , appearsAs = UsedMove { pokemon = "Annihilape", move = "Ghostly Blow" }
      , target = CountersOnBench
      , note = "Place 5 damage counters on 1 of your opponent's Benched Pokémon."
      }
    , { name = "Castform Sunny Form"
      , appearsAs = UsedMove { pokemon = "Castform Sunny Form", move = "Sunny Assist" }
      , target = FromActive
      , note = "Move all Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Dragapult ex"
      , appearsAs = UsedMove { pokemon = "Dragapult ex", move = "Phantom Dive" }
      , target = CountersOnBench
      , note = "Put 6 damage counters on your opponent's Benched Pokémon in any way you like."
      }
    , { name = "Ethan's Ho-Oh ex"
      , appearsAs = UsedMove { pokemon = "Ethan's Ho-Oh ex", move = "Golden Flame" }
      , target = OnePokemon
      , note = "Once during your turn, you may attach up to 2 Basic [ R ] Energy cards from your hand to 1 of your Benched Ethan's Pokémon."
      }
    , { name = "Flutter Mane"
      , appearsAs = UsedMove { pokemon = "Flutter Mane", move = "Hex Hurl" }
      , target = CountersOnBench
      , note = "Put 2 damage counters on your opponent's Benched Pokémon in any way you like."
      }
    , { name = "Frosmoth"
      , appearsAs = UsedMove { pokemon = "Frosmoth", move = "Cold Cyclone" }
      , target = FromActive
      , note = "Move a [ W ] Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Handheld Fan"
      , appearsAs = Activated "Handheld Fan"
      , target = FromActive
      , note = "If the Pokémon this is attached to is Active and is damaged by an attack, move an Energy from the Attacking Pokémon to 1 of your opponent's Benched Pokémon."
      }
    , { name = "Haunter"
      , appearsAs = UsedMove { pokemon = "Haunter", move = "Haunt" }
      , target = CountersOnActive
      , note = "Place 3 damage counters on your opponent's Active Pokémon."
      }
    , { name = "Heavy Baton"
      , appearsAs = Activated "Heavy Baton"
      , target = FromActive
      , note = "If the Pokémon this card is attached to has a Retreat Cost of exactly 4, is in the Active Spot, and is Knocked Out by damage from an attack from your opponent's Pokémon, move up to 3 Basic Energy cards from that Pokémon to your Benched Pokémon in any way you like."
      }
    , { name = "Hisuian Zoroark"
      , appearsAs = UsedMove { pokemon = "Hisuian Zoroark", move = "Swirling Resentment" }
      , target = CountersOnActive
      , note = "Place damage counters on your opponent's Active Pokémon until its remaining HP is 50."
      }
    , { name = "Iron Thorns ex"
      , appearsAs = UsedMove { pokemon = "Iron Thorns ex", move = "Volt Cyclone" }
      , target = FromActive
      , note = "Move an Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Iron Treads"
      , appearsAs = UsedMove { pokemon = "Iron Treads", move = "Wheel Pass" }
      , target = FromActive
      , note = "Move an Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Keldeo"
      , appearsAs = UsedMove { pokemon = "Keldeo", move = "Reflect Energy" }
      , target = FromActive
      , note = "Move an Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Medicham ex"
      , appearsAs = UsedMove { pokemon = "Medicham ex", move = "Chi-Atsu" }
      , target = CountersOnActive
      , note = "Put damage counters on your opponent's Active Pokémon until its remaining HP is 50."
      }
    , { name = "Mega Gengar ex"
      , appearsAs = UsedMove { pokemon = "Mega Gengar ex", move = "Void Gale" }
      , target = FromActive
      , note = "Move an Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Mega Rayquaza ex"
      , appearsAs = UsedMove { pokemon = "Mega Rayquaza ex", move = "Ruler's Roar" }
      , target = NewestCopy
      , note = "It only works as the Pokémon is played, so the energy goes to the copy just played."
      }
    , { name = "Miraidon"
      , appearsAs = UsedMove { pokemon = "Miraidon", move = "Photon Cord" }
      , target = FromActive
      , note = "If this Pokémon is in the Active Spot and is Knocked Out by damage from an attack from your opponent's Pokémon, move up to 2 Basic [ L ] Energy cards from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Mismagius"
      , appearsAs = UsedMove { pokemon = "Mismagius", move = "Assassin's Magic" }
      , target = CountersOnBench
      , note = "If your opponent's Active Pokémon is affected by a Special Condition, place 6 damage counters on 1 of your opponent's Benched Pokémon."
      }
    , { name = "Palossand ex"
      , appearsAs = UsedMove { pokemon = "Palossand ex", move = "Barite Jail" }
      , target = CountersOnBench
      , note = "Put damage counters on each of your opponent's Benched Pokémon until its remaining HP is 100."
      }
    , { name = "Poltchageist"
      , appearsAs = UsedMove { pokemon = "Poltchageist", move = "Furtive Drop" }
      , target = CountersOnActive
      , note = "Place 1 damage counter on your opponent's Active Pokémon."
      }
    , { name = "Scolipede"
      , appearsAs = UsedMove { pokemon = "Scolipede", move = "Dastardly Jab" }
      , target = CountersOnActive
      , note = "Put damage counters on your opponent's Active Pokémon until its remaining HP is 10."
      }
    , { name = "Shaymin"
      , appearsAs = UsedMove { pokemon = "Shaymin", move = "Reflect Energy" }
      , target = FromActive
      , note = "Move an Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Smoochum"
      , appearsAs = UsedMove { pokemon = "Smoochum", move = "Delightful Kiss" }
      , target = OnePokemon
      , note = "Both Energy cards go to the same Benched Pokémon."
      }
    , { name = "Tornadus"
      , appearsAs = UsedMove { pokemon = "Tornadus", move = "Hurricane" }
      , target = FromActive
      , note = "Move a Basic Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Volcanion ex"
      , appearsAs = UsedMove { pokemon = "Volcanion ex", move = "Scorching Cyclone" }
      , target = FromActive
      , note = "Move an Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Yanmega ex"
      , appearsAs = UsedMove { pokemon = "Yanmega ex", move = "Jet Cyclone" }
      , target = FromActive
      , note = "Move 3 Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    ]


{-| The targets that apply to a group, from its top line. -}
targetsOf : ActionGroup -> List Target
targetsOf group =
    targetEntries
        |> List.filter (\entry -> matches entry.appearsAs group.action)
        |> List.map .target


{-| The rules that apply to a group, from its top line. -}
rulesOf : ActionGroup -> List Rule
rulesOf group =
    entries
        |> List.filter (\entry -> matches entry.appearsAs group.action)
        |> List.concatMap (.rule >> expand)


{-| The parts of the group's combos in order, each combo's own order kept (a combo inside a combo is flattened). -}
comboPartsOf : ActionGroup -> List Rule
comboPartsOf group =
    entries
        |> List.filter (\entry -> matches entry.appearsAs group.action)
        |> List.concatMap
            (\entry ->
                case entry.rule of
                    Combo parts ->
                        List.concatMap expand parts

                    _ ->
                        []
            )


{-| A rule as the plain rules it stands for: a `Combo` becomes its parts, any other rule itself. -}
expand : Rule -> List Rule
expand rule =
    case rule of
        Combo parts ->
            List.concatMap expand parts

        _ ->
            [ rule ]


matches : Appearance -> Action -> Bool
matches appearance action =
    case ( appearance, action ) of
        ( PlayedTrainer name, Action.PlayedTrainer { card } ) ->
            card.name == name

        ( UsedMove used, UsedAttack { attacker, move } ) ->
            attacker.card.name == used.pokemon && move == used.move

        ( UsedMoveByAny name, UsedAttack { move } ) ->
            move == name

        ( Activated name, CardActivated { card } ) ->
            card.name == name

        _ ->
            False
