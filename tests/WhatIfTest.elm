module WhatIfTest exposing (suite)

import Expect
import Json.Decode as Decode
import Position exposing (Card, Pokemon, Position)
import Test exposing (Test, describe, test)
import WhatIf


card : String -> Card
card name =
    { id = name, name = name }


pokemon : String -> List String -> Int -> Pokemon
pokemon name attached damage =
    { instance = 1, card = card name, evolvedFrom = [], attached = List.map card attached, damage = damage, conditions = [] }


{-| zosiu (red, the recorder): Beldum Active, Munkidori / Celebi / Yveltal Benched, a known hand and a Stadium. -}
position : Position
position =
    { red =
        { player = "zosiu"
        , active = Just { instance = 1, card = card "Beldum", evolvedFrom = [ card "Egg" ], attached = [ card "Basic Fire Energy", card "Hero's Cape" ], damage = 40, conditions = [ "Poisoned" ] }
        , bench = [ pokemon "Munkidori" [] 0, pokemon "Celebi" [ "Neo Upper Energy" ] 0, pokemon "Yveltal" [] 60 ]
        , hand = { known = List.map card [ "Basic Darkness Energy", "Ultra Ball", "Cyrano", "Latios", "Makuhita" ], unknown = 1 }
        , deck = 30
        , discardCount = 2
        , discard = [ card "Crispin" ]
        , prizesLeft = 6
        , prizesTaken = []
        , buried = 0
        }
    , blue =
        { player = "Dummy"
        , active = Just (pokemon "Dragapult ex" [] 0)
        , bench = []
        , hand = { known = [], unknown = 4 }
        , deck = 30
        , discardCount = 0
        , discard = []
        , prizesLeft = 6
        , prizesTaken = []
        , buried = 0
        }
    , stadium = Nothing
    }


changes : String -> List WhatIf.Change
changes json =
    Decode.decodeString WhatIf.changesDecoder json |> Result.withDefault []


run : String -> Result String ( Position, List String )
run json =
    WhatIf.apply (changes json) position


edited : String -> Position
edited json =
    run json |> Result.map Tuple.first |> Result.withDefault position


errorOf : String -> String
errorOf json =
    case run json of
        Err message ->
            message

        Ok _ ->
            ""


suite : Test
suite =
    describe "WhatIf"
        [ test "attach moves a card from the hand onto a Pokémon" <|
            \_ ->
                let
                    result =
                        run """[{"op":"attach","card":"Basic Darkness Energy","to":"bench 2"}]"""
                in
                case result of
                    Ok ( after, notes ) ->
                        Expect.equal
                            ( [ "Neo Upper Energy", "Basic Darkness Energy" ]
                            , 4
                            , [ "zosiu attaches Basic Darkness Energy to Celebi" ]
                            )
                            ( after.red.bench |> List.drop 1 |> List.head |> Maybe.map (.attached >> List.map .name) |> Maybe.withDefault []
                            , List.length after.red.hand.known
                            , notes
                            )

                    Err message ->
                        Expect.fail message
        , test "a card that is not where it was said to be is an error that lists what is there" <|
            \_ ->
                Expect.equal
                    [ "Change 1 (attach): \"Boss's Orders\" is not in zosiu's known hand (Basic Darkness Energy, Ultra Ball, Cyrano, Latios, Makuhita)."
                    , "Change 1 (damage): zosiu has no Pokémon \"Pikachu\". In play: active (Beldum), bench 1 (Munkidori), bench 2 (Celebi), bench 3 (Yveltal)."
                    , "Change 1 (attach): The \"attach\" change needs \"card\"."
                    , "Change 1 (teleport): Unknown change \"teleport\". Known: attach, discard, bench, evolve, damage, switch, ko, stadium, condition, prize, draw."
                    ]
                    [ errorOf """[{"op":"attach","card":"Boss's Orders","to":"active"}]"""
                    , errorOf """[{"op":"damage","pokemon":"Pikachu","amount":10}]"""
                    , errorOf """[{"op":"attach","to":"active"}]"""
                    , errorOf """[{"op":"teleport"}]"""
                    ]
        , test "damage adds and heals, never below zero" <|
            \_ ->
                Expect.equal
                    ( Just 80, Just 0 )
                    ( (edited """[{"op":"damage","pokemon":"active","amount":40}]""").red.active |> Maybe.map .damage
                    , (edited """[{"op":"damage","pokemon":"Beldum","amount":-999}]""").red.active |> Maybe.map .damage
                    )
        , test "switch swaps the Active with a benched Pokémon and clears the old Active's conditions" <|
            \_ ->
                let
                    after =
                        edited """[{"op":"switch","to":"Celebi"}]"""
                in
                Expect.equal
                    ( Just "Celebi", Just [], 3 )
                    ( after.red.active |> Maybe.map (.card >> .name)
                    , after.red.bench |> List.filter (\p -> p.card.name == "Beldum") |> List.head |> Maybe.map .conditions
                    , List.length after.red.bench
                    )
        , test "ko sends the Pokémon and everything under and on it to the discard pile" <|
            \_ ->
                let
                    after =
                        edited """[{"op":"ko","pokemon":"active"}]"""
                in
                Expect.equal ( Nothing, 2 + 1 + 1 + 2 ) ( after.red.active, after.red.discardCount )
        , test "bench, evolve, discard, condition, prize, draw and stadium" <|
            \_ ->
                let
                    after =
                        edited """[
                          {"op":"bench","card":"Latios"},
                          {"op":"evolve","pokemon":"Munkidori","card":"Makuhita"},
                          {"op":"discard","card":"Cyrano"},
                          {"op":"condition","pokemon":"active","condition":"asleep"},
                          {"op":"condition","pokemon":"active","condition":"poisoned","remove":true},
                          {"op":"prize","count":2},
                          {"op":"draw","cards":["Iono"]},
                          {"op":"draw","count":2},
                          {"op":"stadium","card":"Ultra Ball"}
                        ]"""

                    evolved =
                        after.red.bench |> List.filter (\p -> p.card.name == "Makuhita") |> List.head
                in
                Expect.equal
                    { benched = True
                    , evolvedFrom = Just [ "Munkidori" ]
                    , discarded = True
                    , conditions = Just [ "Asleep" ]
                    , prizes = 4
                    , unseenInHand = 1 + 2 + 2
                    , drewIono = True
                    , stadium = Just "Ultra Ball"
                    }
                    { benched = List.any (\p -> p.card.name == "Latios") after.red.bench
                    , evolvedFrom = evolved |> Maybe.map (.evolvedFrom >> List.map .name)
                    , discarded = List.any (\c -> c.name == "Cyrano") after.red.discard
                    , conditions = after.red.active |> Maybe.map .conditions
                    , prizes = after.red.prizesLeft
                    , unseenInHand = after.red.hand.unknown
                    , drewIono = List.any (\c -> c.name == "Iono") after.red.hand.known
                    , stadium = after.stadium |> Maybe.map (.card >> .name)
                    }
        , test "the Stadium can be cleared" <|
            \_ ->
                let
                    withStadium =
                        edited """[{"op":"stadium","card":"Ultra Ball"}]"""
                in
                Expect.equal Nothing (WhatIf.apply (changes """[{"op":"stadium","card":"none"}]""") withStadium |> Result.map (Tuple.first >> .stadium) |> Result.withDefault withStadium.stadium)
        , test "the opponent's hidden hand supplies a named card" <|
            \_ ->
                let
                    after =
                        edited """[{"op":"attach","player":"blue","card":"Basic Fire Energy","to":"active"}]"""
                in
                Expect.equal
                    ( 3, Just [ "Basic Fire Energy" ] )
                    ( after.blue.hand.unknown, after.blue.active |> Maybe.map (.attached >> List.map .name) )
        , test "the input position is not changed" <|
            \_ ->
                let
                    _ =
                        edited """[{"op":"damage","pokemon":"active","amount":40}]"""
                in
                Expect.equal (Just 40) (position.red.active |> Maybe.map .damage)
        ]
