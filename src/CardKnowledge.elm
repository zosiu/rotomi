module CardKnowledge exposing
    ( Appearance(..)
    , Entry
    , Rule(..)
    , entries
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
    | Activated String
      -- ^ "(id) Boomerang Energy was activated."


{-| What the card does that the log leaves out. -}
type Rule
    = -- Cards it shuffles into the deck come from the discard pile (not the hand).
      ShufflesFromDiscard
    | -- Energy it attaches comes from the deck (not the hand).
      AttachesFromDeck
    | -- Energy it attaches comes from the discard pile (not the hand).
      AttachesFromDiscard
    | -- The cards it moves to the hand come off the board: a Pokémon and the
      -- cards attached to it (not from the discard pile).
      ReturnsFromBoardToHand
    | -- The Pokémon it evolves into come from the deck (not the hand).
      EvolvesFromDeck
    | -- Energy it attaches is moved from another of the player's Pokémon (the
      -- log only shows the attach, not where the energy came from).
      AttachesFromBoard
    | -- The cards it discards are the OPPONENT's hand, although the log credits
      -- the line to the player who played it.
      DiscardsFromOpponentHand


type alias Entry =
    { name : String
    , appearsAs : Appearance
    , rule : Rule
    , note : String
    }


{-| Every card we have special knowledge about. Keep alphabetical by name. -}
entries : List Entry
entries =
    [ { name = "Boomerang Energy"
      , appearsAs = Activated "Boomerang Energy"
      , rule = AttachesFromDiscard
      , note = "Discarded by an attack's cost, it attaches itself again from the discard pile."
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
    , { name = "Grand Tree"
      , appearsAs = PlayedTrainer "Grand Tree"
      , rule = EvolvesFromDeck
      , note = "Once per turn, each player may search their deck for a Stage 1 (then a Stage 2) Pokémon and evolve a Basic Pokémon with it."
      }
    , { name = "Mega Lucario ex"
      , appearsAs = UsedMove { pokemon = "Mega Lucario ex", move = "Aura Jab" }
      , rule = AttachesFromDiscard
      , note = "Attach up to 3 Basic Fighting Energy cards from your discard pile to your Benched Pokémon in any way you like."
      }
    , { name = "Metal Maker"
      , appearsAs = UsedMove { pokemon = "Metang", move = "Metal Maker" }
      , rule = AttachesFromDeck
      , note = "Look at the top 4 cards of your deck and attach any number of Metal Energy to your Pokémon."
      }
    , { name = "Penny"
      , appearsAs = PlayedTrainer "Penny"
      , rule = ReturnsFromBoardToHand
      , note = "Put 1 of your Basic Pokémon and all attached cards into your hand."
      }
    , { name = "Scoop Up Cyclone"
      , appearsAs = PlayedTrainer "Scoop Up Cyclone"
      , rule = ReturnsFromBoardToHand
      , note = "Put 1 of your Pokémon and all attached cards into your hand."
      }
    , { name = "Super Rod"
      , appearsAs = PlayedTrainer "Super Rod"
      , rule = ShufflesFromDiscard
      , note = "Put up to 3 in any combination of Pokémon and Basic Energy cards from your discard pile into your deck."
      }
    , { name = "Team Rocket's Spidops"
      , appearsAs = UsedMove { pokemon = "Team Rocket's Spidops", move = "Charging Up" }
      , rule = AttachesFromDiscard
      , note = "Once during your turn, you may attach a Basic Energy card from your discard pile to this Pokémon."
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

        ( Activated name, CardActivated { card } ) ->
            card.name == name

        _ ->
            False
