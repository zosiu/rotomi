module CardKnowledgeTest exposing (suite)

import Action
import CardKnowledge exposing (Appearance(..), Rule(..))
import Expect
import Test exposing (Test, describe, test)


group : Action.Action -> Action.ActionGroup
group action =
    { raw = "", action = action, details = [], moves = [], effects = [], targets = [], choicePoints = [], problems = [] }


suite : Test
suite =
    describe "CardKnowledge"
        [ test "every card appears in the table once" <|
            \_ ->
                let
                    names =
                        List.map .name CardKnowledge.entries
                in
                List.length names |> Expect.equal (List.length (List.sort names |> dedupe))
        , test "entries are kept alphabetical so they are easy to review" <|
            \_ ->
                let
                    names =
                        List.map .name CardKnowledge.entries
                in
                names |> Expect.equal (List.sort names)
        , test "every entry's note explains the card" <|
            \_ ->
                CardKnowledge.entries
                    |> List.filter (\e -> String.isEmpty (String.trim e.note))
                    |> List.map .name
                    |> Expect.equal []
        , test "a played trainer is matched by name" <|
            \_ ->
                group (Action.PlayedTrainer { player = "A", card = { id = "x", name = "Wondrous Patch" } })
                    |> CardKnowledge.rulesOf
                    |> Expect.equal [ AttachesFromDiscard ]
        , test "an attack or ability is matched by move name" <|
            \_ ->
                group
                    (Action.UsedAttack
                        { attacker = { player = "A", card = { id = "sv5_114", name = "Metang" }, instance = Nothing }
                        , move = "Metal Maker"
                        , target = Nothing
                        , modifier = Nothing
                        }
                    )
                    |> CardKnowledge.rulesOf
                    |> Expect.equal [ AttachesFromDeck ]
        , test "the same move name on a different Pokémon does not match" <|
            \_ ->
                group
                    (Action.UsedAttack
                        { attacker = { player = "A", card = { id = "q", name = "Magnemite" }, instance = Nothing }
                        , move = "Metal Maker"
                        , target = Nothing
                        , modifier = Nothing
                        }
                    )
                    |> CardKnowledge.rulesOf
                    |> Expect.equal []
        , test "a move a Tool grants matches whichever Pokémon uses it" <|
            \_ ->
                let
                    use pokemon =
                        group
                            (Action.UsedAttack
                                { attacker = { player = "A", card = { id = "x", name = pokemon }, instance = Nothing }
                                , move = "Evolution"
                                , target = Nothing
                                , modifier = Nothing
                                }
                            )
                            |> CardKnowledge.rulesOf
                in
                ( use "Munkidori", use "Pidgeot ex" ) |> Expect.equal ( [ EvolvesFromDeck ], [ EvolvesFromDeck ] )
        , test "an unknown card has no rules" <|
            \_ ->
                group (Action.PlayedTrainer { player = "A", card = { id = "z", name = "Poké Ball" } })
                    |> CardKnowledge.rulesOf
                    |> Expect.equal []
        ]


dedupe : List String -> List String
dedupe list =
    case list of
        a :: b :: rest ->
            if a == b then
                dedupe (b :: rest)

            else
                a :: dedupe (b :: rest)

        _ ->
            list
