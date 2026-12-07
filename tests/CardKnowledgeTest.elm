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
        [ test "every effect appears in the table once (a Pokémon with two moves has two entries)" <|
            \_ ->
                let
                    sameEffect a b =
                        a.name == b.name && a.appearsAs == b.appearsAs
                in
                CardKnowledge.entries
                    |> List.filter (\e -> List.length (List.filter (sameEffect e) CardKnowledge.entries) > 1)
                    |> List.map .name
                    |> Expect.equal []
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
                        { attacker = { player = "A", card = { id = "x", name = "Sylveon ex" }, instance = Nothing }
                        , move = "Angelite"
                        , target = Nothing
                        , modifier = Nothing
                        }
                    )
                    |> CardKnowledge.rulesOf
                    |> Expect.equal [ ShufflesOpponentBench ]
        , test "an attach target is read from its own table, not from the rules" <|
            \_ ->
                let
                    smoochum =
                        group
                            (Action.UsedAttack
                                { attacker = { player = "A", card = { id = "x", name = "Smoochum" }, instance = Nothing }
                                , move = "Delightful Kiss"
                                , target = Nothing
                                , modifier = Nothing
                                }
                            )
                in
                ( CardKnowledge.rulesOf smoochum, CardKnowledge.targetsOf smoochum )
                    |> Expect.equal ( [], [ CardKnowledge.OnePokemon ] )
        , test "moving Energy off the Active attacker is a board rule plus a FromActive target" <|
            \_ ->
                let
                    volt =
                        group
                            (Action.UsedAttack
                                { attacker = { player = "A", card = { id = "x", name = "Iron Thorns ex" }, instance = Nothing }
                                , move = "Volt Cyclone"
                                , target = Nothing
                                , modifier = Nothing
                                }
                            )
                in
                ( CardKnowledge.rulesOf volt, CardKnowledge.targetsOf volt )
                    |> Expect.equal ( [ AttachesFromBoard ], [ CardKnowledge.FromActive ] )
        , test "a card's own behaviour is read from its own table, not from the rules" <|
            \_ ->
                let
                    psyduck =
                        group
                            (Action.UsedAttack
                                { attacker = { player = "A", card = { id = "x", name = "Misty's Psyduck" }, instance = Nothing }
                                , move = "Flustered Leap"
                                , target = Nothing
                                , modifier = Nothing
                                }
                            )
                in
                CardKnowledge.rulesOf psyduck
                    |> Expect.equal [ CardKnowledge.DiscardsFromDeck, CardKnowledge.DiscardsFromBoard, CardKnowledge.PutsOnDeckFromDiscard ]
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
        , test "an unknown card has no rules" <|
            \_ ->
                group (Action.PlayedTrainer { player = "A", card = { id = "z", name = "Poké Ball" } })
                    |> CardKnowledge.rulesOf
                    |> Expect.equal []
        ]
