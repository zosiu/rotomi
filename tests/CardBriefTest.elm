module CardBriefTest exposing (suite)

import CardBrief
import CardSource exposing (ApiCard)
import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Test exposing (Test, describe, test)


bulbasaur : ApiCard
bulbasaur =
    { key = "sv1|1"
    , category = "pokemon"
    , name = "Bulbasaur"
    , image = "x"
    , regulation = Just "G"
    , subtypes = [ "Basic" ]
    , rule = Nothing
    , attacks = [ { name = "Vine Whip", cost = [ "Grass" ], damage = "20", text = "" } ]
    , abilities = []
    , hp = Just "70"
    , types = [ "Grass" ]
    , weakness = Just { energy = "Fire", value = "x2" }
    , resistance = Nothing
    , retreatCost = [ "Colorless" ]
    , evolvesFrom = Nothing
    }


keys : Decode.Value -> List String
keys value =
    Decode.decodeValue (Decode.keyValuePairs Decode.value) value |> Result.map (List.map Tuple.first) |> Result.withDefault []


suite : Test
suite =
    describe "CardBrief"
        [ test "empty parts are left out and the play-relevant ones kept" <|
            \_ ->
                let
                    out =
                        CardBrief.encode bulbasaur
                in
                Expect.all
                    [ \_ -> Expect.equal [ "name", "category", "subtypes", "hp", "types", "attacks", "weakness", "retreatCost", "regulation" ] (keys out)
                    , \_ -> Expect.equal (Ok 70) (Decode.decodeValue (Decode.field "hp" Decode.int) out)
                    , \_ -> Expect.equal (Ok 1) (Decode.decodeValue (Decode.field "retreatCost" Decode.int) out)
                    , \_ ->
                        Expect.equal
                            (Ok [ Encode.encode 0 (Encode.object [ ( "name", Encode.string "Vine Whip" ), ( "cost", Encode.list Encode.string [ "Grass" ] ), ( "damage", Encode.string "20" ) ]) ])
                            (Decode.decodeValue (Decode.field "attacks" (Decode.list Decode.value |> Decode.map (List.map (Encode.encode 0)))) out)
                    ]
                    ()
        , test "weakness reads as one phrase, an Ability keeps its text" <|
            \_ ->
                let
                    out =
                        CardBrief.encode { bulbasaur | abilities = [ { name = "Seed", cost = [], damage = "", text = "Heal." } ] }
                in
                Expect.equal
                    ( Ok "Fire x2", Ok "Heal." )
                    ( Decode.decodeValue (Decode.field "weakness" Decode.string) out
                    , Decode.decodeValue (Decode.at [ "abilities" ] (Decode.index 0 (Decode.field "text" Decode.string))) out
                    )
        ]
