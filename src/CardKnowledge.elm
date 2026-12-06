module CardKnowledge exposing
    ( Appearance(..)
    , Entry
    , Rule(..)
    , entries
    , isPairedStadium
    , rulesOf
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

To review what's covered, read `entries`: one line of data per card.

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
    | -- The attack also does damage to one of the opponent's Benched Pokémon: the
      -- "X took N damage" line right after it is that, and goes on the Bench.
      ExtraDamageToBench
    | -- Damage counters it places go on the opponent's Active Pokémon.
      CountersOnActive
    | -- Damage counters it places go on the opponent's Benched Pokémon.
      CountersOnBench
    | -- Energy it attaches comes from the deck (not the hand).
      AttachesFromDeck
    | -- Energy it attaches comes from the discard pile (not the hand).
      AttachesFromDiscard
    | -- The cards it moves to the hand come off the board: a Pokémon and the
      -- cards attached to it (not from the discard pile).
      ReturnsFromBoardToHand
    | -- The Pokémon it evolves into come from the deck (not the hand).
      EvolvesFromDeck
    | -- Energy it attaches goes to the copy of the Pokémon played most recently
      -- (it can only be used as the Pokémon is played from the hand).
      AttachesToNewestCopy
    | -- Everything it attaches goes to one Pokémon: only the first attach needs
      -- working out, the rest follow it.
      AttachesToOnePokemon
    | -- Energy it attaches is moved from the player's Active Pokémon (the attacker
      -- that triggered it).
      AttachesFromActive
    | -- Energy it attaches is moved from another of the player's Pokémon (the
      -- log only shows the attach, not where the energy came from).
      AttachesFromBoard
    | -- The cards it discards come off the top of the deck (not the hand).
      DiscardsFromDeck
    | -- Both players shuffle their hands away and draw again, but the log credits
      -- every line to one player: the draw that shows its cards is the recorder's,
      -- the one that doesn't is the opponent's.
      BothPlayersDraw
    | -- It shuffles chosen Pokémon of the opponent's Bench into the opponent's deck
      -- with everything attached to them or under them, though the log lists only
      -- the Pokémon and credits the line to the player using it.
      ShufflesOpponentBench
    | -- The card it discards is a cost paid from the hand, even when the hand is
      -- hidden and the log doesn't say so.
      DiscardsFromHand
    | -- The cards it discards are the OPPONENT's hand, although the log credits
      -- the line to the player who played it.
      DiscardsFromOpponentHand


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
    [ { name = "Alakazam"
      , appearsAs = UsedMove { pokemon = "Alakazam", move = "Powerful Hand" }
      , rule = CountersOnActive
      , note = "Place 2 damage counters on your opponent's Active Pokémon for each card in your hand."
      }
    , { name = "Blaziken ex"
      , appearsAs = UsedMove { pokemon = "Blaziken ex", move = "Seething Spirit" }
      , rule = AttachesFromDiscard
      , note = "Once during your turn, you may attach a Basic Energy card from your discard pile to 1 of your Pokémon."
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
    , { name = "Dragapult ex"
      , appearsAs = UsedMove { pokemon = "Dragapult ex", move = "Phantom Dive" }
      , rule = CountersOnBench
      , note = "Put 6 damage counters on your opponent's Benched Pokémon in any way you like."
      }
    , { name = "Earthen Vessel"
      , appearsAs = PlayedTrainer "Earthen Vessel"
      , rule = DiscardsFromHand
      , note = "You can use this card only if you discard another card from your hand. Search your deck for up to 2 Basic Energy cards, reveal them, and put them into your hand. Then, shuffle your deck."
      }
    , { name = "Eelektrik"
      , appearsAs = UsedMove { pokemon = "Eelektrik", move = "Dynamotor" }
      , rule = AttachesFromDiscard
      , note = "Once during your turn, you may attach a Basic Lightning Energy card from your discard pile to 1 of your Benched Pokémon."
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
    , { name = "Explorer's Guidance"
      , appearsAs = PlayedTrainer "Explorer's Guidance"
      , rule = DiscardsFromDeck
      , note = "Look at the top 6 cards of your deck and put 2 of them into your hand. Discard the other cards."
      }
    , { name = "Gardevoir ex"
      , appearsAs = UsedMove { pokemon = "Gardevoir ex", move = "Psychic Embrace" }
      , rule = AttachesFromDiscard
      , note = "As often as you like during your turn, you may attach a Basic Psychic Energy card from your discard pile to 1 of your Psychic Pokémon. If you attached Energy to a Pokémon in this way, put 2 damage counters on that Pokémon."
      }
    , { name = "Grand Tree"
      , appearsAs = PlayedTrainer "Grand Tree"
      , rule = EvolvesFromDeck
      , note = "Once per turn, each player may search their deck for a Stage 1 (then a Stage 2) Pokémon and evolve a Basic Pokémon with it."
      }
    , { name = "Handheld Fan"
      , appearsAs = Activated "Handheld Fan"
      , rule = AttachesFromActive
      , note = "If the Pokémon this is attached to is Active and is damaged by an attack, move an Energy from the Attacking Pokémon to 1 of your opponent's Benched Pokémon."
      }
    , { name = "Iono"
      , appearsAs = PlayedTrainer "Iono"
      , rule = BothPlayersDraw
      , note = "Each player shuffles their hand and puts it on the bottom of their deck. If they put any cards there, they draw a card for each of their remaining Prize cards."
      }
    , { name = "Iron Leaves ex"
      , appearsAs = UsedMove { pokemon = "Iron Leaves ex", move = "Rapid Vernier" }
      , rule = AttachesFromBoard
      , note = "When you play this Pokémon from your hand onto your Bench during your turn, you may switch it with your Active Pokémon. If you do, you may move any amount of Energy from your other Pokémon to this Pokémon."
      }
    , { name = "Iron Thorns ex"
      , appearsAs = UsedMove { pokemon = "Iron Thorns ex", move = "Volt Cyclone" }
      , rule = AttachesFromActive
      , note = "Move an Energy from this Pokémon to 1 of your Benched Pokémon."
      }
    , { name = "Marnie's Grimmsnarl ex"
      , appearsAs = UsedMove { pokemon = "Marnie's Grimmsnarl ex", move = "Shadow Bullet" }
      , rule = ExtraDamageToBench
      , note = "This attack also does 30 damage to 1 of your opponent's Benched Pokémon."
      }
    , { name = "Mega Lucario ex"
      , appearsAs = UsedMove { pokemon = "Mega Lucario ex", move = "Aura Jab" }
      , rule = AttachesFromDiscard
      , note = "Attach up to 3 Basic Fighting Energy cards from your discard pile to your Benched Pokémon in any way you like."
      }
    , { name = "Mega Rayquaza ex"
      , appearsAs = UsedMove { pokemon = "Mega Rayquaza ex", move = "Ruler's Roar" }
      , rule = AttachesFromDeck
      , note = "Once during your turn, when you play this Pokémon from your hand onto your Bench, you may use this Ability. Look at the top 4 cards of your deck and attach a Basic Energy card you find there to this Pokémon. Shuffle the other cards and put them on the bottom of your deck."
      }
    , { name = "Mega Rayquaza ex (target)"
      , appearsAs = UsedMove { pokemon = "Mega Rayquaza ex", move = "Ruler's Roar" }
      , rule = AttachesToNewestCopy
      , note = "It only works as the Pokémon is played, so the energy goes to the copy just played."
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
    , { name = "Metal Maker"
      , appearsAs = UsedMove { pokemon = "Metang", move = "Metal Maker" }
      , rule = AttachesFromDeck
      , note = "Look at the top 4 cards of your deck and attach any number of Metal Energy to your Pokémon."
      }
    , { name = "N's PP Up"
      , appearsAs = PlayedTrainer "N's PP Up"
      , rule = AttachesFromDiscard
      , note = "Attach a Basic Energy card from your discard pile to 1 of your Benched N's Pokémon."
      }
    , { name = "Penny"
      , appearsAs = PlayedTrainer "Penny"
      , rule = ReturnsFromBoardToHand
      , note = "Put 1 of your Basic Pokémon and all attached cards into your hand."
      }
    , { name = "Sacred Ash"
      , appearsAs = PlayedTrainer "Sacred Ash"
      , rule = ShufflesFromDiscard
      , note = "Shuffle up to 5 Pokémon from your discard pile into your deck."
      }
    , { name = "Scoop Up Cyclone"
      , appearsAs = PlayedTrainer "Scoop Up Cyclone"
      , rule = ReturnsFromBoardToHand
      , note = "Put 1 of your Pokémon and all attached cards into your hand."
      }
    , { name = "Slowking"
      , appearsAs = UsedMove { pokemon = "Slowking", move = "Seek Inspiration" }
      , rule = DiscardsFromDeck
      , note = "Discard the top card of your deck, and if that card is a Pokémon that doesn't have a Rule Box, choose 1 of its attacks and use it as this attack."
      }
    , { name = "Smoochum"
      , appearsAs = UsedMove { pokemon = "Smoochum", move = "Delightful Kiss" }
      , rule = AttachesFromDeck
      , note = "Search your deck for up to 2 Basic Psychic Energy cards and attach them to 1 of your Benched Pokémon. Then, shuffle your deck."
      }
    , { name = "Smoochum (target)"
      , appearsAs = UsedMove { pokemon = "Smoochum", move = "Delightful Kiss" }
      , rule = AttachesToOnePokemon
      , note = "Both Energy cards go to the same Benched Pokémon."
      }
    , { name = "Super Rod"
      , appearsAs = PlayedTrainer "Super Rod"
      , rule = ShufflesFromDiscard
      , note = "Put up to 3 in any combination of Pokémon and Basic Energy cards from your discard pile into your deck."
      }
    , { name = "Sylveon ex"
      , appearsAs = UsedMove { pokemon = "Sylveon ex", move = "Angelite" }
      , rule = ShufflesOpponentBench
      , note = "Choose 2 of your opponent's Benched Pokémon. Shuffle those Pokémon and all attached cards into your opponent's deck. If 1 of your Pokémon used Angelite during your last turn, this attack can't be used."
      }
    , { name = "Team Rocket's Spidops"
      , appearsAs = UsedMove { pokemon = "Team Rocket's Spidops", move = "Charging Up" }
      , rule = AttachesFromDiscard
      , note = "Once during your turn, you may attach a Basic Energy card from your discard pile to this Pokémon."
      }
    , { name = "Technical Machine: Evolution"
      , appearsAs = UsedMoveByAny "Evolution"
      , rule = EvolvesFromDeck
      , note = "The Pokémon this is attached to can use the attack Evolution: choose up to 2 of your Benched Pokémon and search your deck for a card that evolves from each, putting it onto it to evolve it."
      }
    , { name = "Wally's Compassion"
      , appearsAs = PlayedTrainer "Wally's Compassion"
      , rule = ReturnsFromBoardToHand
      , note = "Heal all damage from 1 of your Mega Evolution Pokémon ex. If you healed any damage in this way, put all Energy attached to that Pokémon into your hand."
      }
    , { name = "Wondrous Patch"
      , appearsAs = PlayedTrainer "Wondrous Patch"
      , rule = AttachesFromDiscard
      , note = "Attach a Basic Psychic Energy card from your discard pile to 1 of your Benched Psychic Pokémon."
      }
    , { name = "Xerosic's Machinations"
      , appearsAs = PlayedTrainer "Xerosic's Machinations"
      , rule = DiscardsFromOpponentHand
      , note = "Your opponent discards cards from their hand until they have 3 cards in their hand."
      }
    ]


{-| The rules that apply to a group, from its top line. -}
rulesOf : ActionGroup -> List Rule
rulesOf group =
    entries
        |> List.filter (\entry -> matches entry.appearsAs group.action)
        |> List.map .rule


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
