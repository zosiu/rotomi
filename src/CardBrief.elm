module CardBrief exposing (encode)

{-| A card as shown to the model: only what matters for play, empty parts left out. -}

import CardSource exposing (ApiCard)
import Json.Encode as Encode exposing (Value)


encode : ApiCard -> Value
encode card =
    let
        nonEmpty name items =
            if List.isEmpty items then
                []

            else
                [ ( name, Encode.list Encode.string items ) ]

        optional name maybe =
            maybe |> Maybe.map (\text -> [ ( name, Encode.string text ) ]) |> Maybe.withDefault []

        matchup name =
            Maybe.map (\m -> [ ( name, Encode.string (m.energy ++ " " ++ m.value) ) ]) >> Maybe.withDefault []

        move m =
            Encode.object
                (( "name", Encode.string m.name )
                    :: (if m.text == "" then [] else [ ( "text", Encode.string m.text ) ])
                )

        attack a =
            Encode.object
                (( "name", Encode.string a.name )
                    :: ( "cost", Encode.list Encode.string a.cost )
                    :: (if a.damage == "" then [] else [ ( "damage", Encode.string a.damage ) ])
                    ++ (if a.text == "" then [] else [ ( "text", Encode.string a.text ) ])
                )

        hp text =
            case String.toInt text of
                Just n ->
                    Encode.int n

                Nothing ->
                    Encode.string text
    in
    Encode.object
        (List.concat
            [ [ ( "name", Encode.string card.name ), ( "category", Encode.string card.category ) ]
            , nonEmpty "subtypes" card.subtypes
            , card.hp |> Maybe.andThen (\text -> if text == "" then Nothing else Just [ ( "hp", hp text ) ]) |> Maybe.withDefault []
            , nonEmpty "types" card.types
            , card.evolvesFrom |> Maybe.andThen (\text -> if text == "" then Nothing else Just text) |> optional "evolvesFrom"
            , card.rule |> Maybe.andThen (\text -> if text == "" then Nothing else Just text) |> optional "rule"
            , if List.isEmpty card.abilities then [] else [ ( "abilities", Encode.list move card.abilities ) ]
            , if List.isEmpty card.attacks then [] else [ ( "attacks", Encode.list attack card.attacks ) ]
            , matchup "weakness" card.weakness
            , matchup "resistance" card.resistance
            , if card.category == "pokemon" then [ ( "retreatCost", Encode.int (List.length card.retreatCost) ) ] else []
            , card.regulation |> Maybe.andThen (\text -> if text == "" then Nothing else Just text) |> optional "regulation"
            ]
        )
