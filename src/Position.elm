module Position exposing
    ( Card
    , Hand
    , Pokemon
    , Position
    , Side
    , Stadium
    , cardRefs
    , encode
    , listPokemon
    )

{-| A game position as plain data: both boards, hands, piles and the Stadium.

It is what the MCP tools talk about: `StateExport` builds one from the replay
(`describe_position`), `WhatIf` edits one (an alternative play) and `Odds` reads
the cards a player has seen from one.

-}

import Json.Encode as Encode exposing (Value)


type alias Card =
    { id : String, name : String }


type alias Pokemon =
    { instance : Int
    , card : Card
    , evolvedFrom : List Card
    , attached : List Card
    , damage : Int
    , conditions : List String
    }


type alias Hand =
    { known : List Card
    , unknown : Int
    }


type alias Side =
    { player : String
    , active : Maybe Pokemon
    , bench : List Pokemon
    , hand : Hand
    , deck : Int
    , discardCount : Int
    , discard : List Card
    , prizesLeft : Int
    , prizesTaken : List (Maybe Card)
    , -- Cards under Pokémon whose owner is not known.
      buried : Int
    }


type alias Stadium =
    { player : String
    , card : Card
    , otherHalves : List Card
    }


{-| `red` is the recorder, `blue` the opponent. -}
type alias Position =
    { red : Side
    , blue : Side
    , stadium : Maybe Stadium
    }


{-| The Active Pokémon and the Bench, each with the name the tools use for it: "active", "bench 1" (leftmost), ... -}
listPokemon : Side -> List ( String, Pokemon )
listPokemon side =
    (case side.active of
        Just p ->
            [ ( "active", p ) ]

        Nothing ->
            []
    )
        ++ List.indexedMap (\i p -> ( "bench " ++ String.fromInt (i + 1), p )) side.bench


{-| Every card the position mentions, each once. -}
cardRefs : Position -> List Card
cardRefs position =
    let
        pokemonCards p =
            p.card :: p.evolvedFrom ++ p.attached

        sideCards side =
            List.concatMap (Tuple.second >> pokemonCards) (listPokemon side)
                ++ side.hand.known
                ++ side.discard
                ++ List.filterMap identity side.prizesTaken

        stadiumCards =
            case position.stadium of
                Just st ->
                    st.card :: st.otherHalves

                Nothing ->
                    []
    in
    (sideCards position.red ++ sideCards position.blue ++ stadiumCards)
        |> List.foldl
            (\card ( seen, acc ) ->
                if List.member card.id seen then
                    ( seen, acc )

                else
                    ( card.id :: seen, card :: acc )
            )
            ( [], [] )
        |> Tuple.second
        |> List.reverse



-- JSON


encodeCard : Card -> Value
encodeCard card =
    Encode.object [ ( "id", Encode.string card.id ), ( "name", Encode.string card.name ) ]


encodePokemon : Pokemon -> Value
encodePokemon p =
    Encode.object
        [ ( "instance", Encode.int p.instance )
        , ( "card", encodeCard p.card )
        , ( "evolvedFrom", Encode.list encodeCard p.evolvedFrom )
        , ( "attached", Encode.list encodeCard p.attached )
        , ( "damage", Encode.int p.damage )
        , ( "conditions", Encode.list Encode.string p.conditions )
        ]


encodeSide : Side -> Value
encodeSide side =
    Encode.object
        [ ( "player", Encode.string side.player )
        , ( "active", Maybe.map encodePokemon side.active |> Maybe.withDefault Encode.null )
        , ( "bench", Encode.list encodePokemon side.bench )
        , ( "hand"
          , Encode.object
                [ ( "count", Encode.int (List.length side.hand.known + side.hand.unknown) )
                , ( "knownCards", Encode.list encodeCard side.hand.known )
                , ( "unknownCards", Encode.int side.hand.unknown )
                ]
          )
        , ( "deck", Encode.int side.deck )
        , ( "discard", Encode.object [ ( "count", Encode.int side.discardCount ), ( "cards", Encode.list encodeCard side.discard ) ] )
        , ( "prizes"
          , Encode.object
                [ ( "remaining", Encode.int side.prizesLeft )
                , ( "takenCards", Encode.list (Maybe.map encodeCard >> Maybe.withDefault Encode.null) side.prizesTaken )
                ]
          )
        , ( "cardsUnderPokemon", Encode.int side.buried )
        ]


{-| The position as `describe_position` shows it: `board.red`, `board.blue` and `stadium`. -}
encode : Position -> List ( String, Value )
encode position =
    [ ( "board", Encode.object [ ( "red", encodeSide position.red ), ( "blue", encodeSide position.blue ) ] )
    , ( "stadium"
      , case position.stadium of
            Just st ->
                Encode.object
                    [ ( "player", Encode.string st.player )
                    , ( "card", encodeCard st.card )
                    , ( "otherHalves", Encode.list encodeCard st.otherHalves )
                    ]

            Nothing ->
                Encode.null
      )
    ]
