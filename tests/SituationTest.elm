module SituationTest exposing (suite)

import Dict
import Expect
import Json.Encode as Encode
import LegalActions exposing (Facts)
import PlanCheck
import Situation
import Test exposing (Test, describe, test)


facts : Dict.Dict String Facts
facts =
    let
        base name category subtypes =
            { name = name, category = category, subtypes = subtypes, evolvesFrom = Nothing, retreatCost = [], attacks = [], abilities = [], rule = Nothing }
    in
    Dict.fromList
        [ ( "name:Iono", base "Iono" "trainer" [ "Supporter" ] )
        , ( "name:Boss's Orders", base "Boss's Orders" "trainer" [ "Supporter" ] )
        , ( "name:Fire Energy", base "Fire Energy" "energy" [ "Basic Energy" ] )
        , ( "name:Charmander", base "Charmander" "pokemon" [ "Basic" ] )
        ]


description : List ( String, Encode.Value ) -> Encode.Value
description extra =
    Encode.object
        ([ ( "active", Encode.object [ ( "card", Encode.string "Charmander" ) ] )
         , ( "hand", Encode.list (\n -> Encode.object [ ( "card", Encode.string n ) ]) [ "Iono", "Boss's Orders", "Fire Energy" ] )
         , ( "turnNumber", Encode.int 4 )
         ]
            ++ extra
        )


plan : List ( String, Encode.Value ) -> List PlanCheck.Move -> List Bool
plan extra moves =
    let
        scene =
            Situation.fromDescription (description extra)
    in
    PlanCheck.check facts scene.turn scene.position moves |> List.map .ok


supporter : String -> PlanCheck.Move
supporter name =
    { move = { kind = "supporter", card = Just name, target = Nothing }, gains = [], discards = [] }


suite : Test
suite =
    describe "Situation (a turn described in words)"
        [ test "builds a position whose cards are looked up by name" <|
            \_ ->
                Situation.fromDescription (description [])
                    |> .position
                    |> .red
                    |> .hand
                    |> .known
                    |> List.map .id
                    |> Expect.equal [ "name:Iono", "name:Boss's Orders", "name:Fire Energy" ]
        , test "one Supporter is fine" <|
            \_ -> plan [] [ supporter "Iono" ] |> Expect.equal [ True ]
        , test "a second Supporter in the plan is refused" <|
            \_ -> plan [] [ supporter "Iono", supporter "Boss's Orders" ] |> Expect.equal [ True, False ]
        , test "a Supporter already played this turn is refused" <|
            \_ -> plan [ ( "supporterPlayed", Encode.bool True ) ] [ supporter "Iono" ] |> Expect.equal [ False ]
        , test "the first player cannot play a Supporter on turn 1" <|
            \_ -> plan [ ( "turnNumber", Encode.int 1 ) ] [ supporter "Iono" ] |> Expect.equal [ False ]
        ]
