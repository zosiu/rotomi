module Situation exposing (fromDescription, moves)

{-| A game state described in words rather than read from a replay: the board, hand, discard, stadium and what this turn
already used. Produces the same `Position` and `LegalActions.Turn` the replay does, so legal actions and plan checks
do not care where the state came from. Knows nothing of replays, requests or the card API.

Cards get the id `name:<Name>` so a card lookup by name finds them.

-}

import Json.Decode as Decode exposing (Decoder, Value)
import LegalActions
import PlanCheck
import Position exposing (Position)


{-| The game state of a player's turn as a description gives it (no replay): `board` (Pokémon with what is
attached), `hand`, `handUnknown`, `deckSize`, `discard`, `stadium`, `turn`. The player to move is "you". Cards get the id
`name:<Name>` so the card lookup finds them by name. -}
fromDescription : Value -> { position : Position, turn : LegalActions.Turn }
fromDescription description =
    let
        field name decoder fallback =
            Decode.decodeValue (Decode.field name decoder) description |> Result.withDefault fallback

        optionalField name decoder =
            Decode.decodeValue (Decode.field name decoder) description |> Result.toMaybe

        ref name =
            { id = "name:" ++ name, name = name }

        counted =
            Decode.map2 Tuple.pair (Decode.field "card" Decode.string) (Decode.oneOf [ Decode.field "count" Decode.int, Decode.succeed 1 ])

        cardsOf name =
            field name (Decode.list counted) []
                |> List.concatMap (\( card, count ) -> List.repeat (max 1 count) (ref card))

        or name decoder fallback =
            Decode.oneOf [ Decode.field name decoder, Decode.succeed fallback ]

        pokemon =
            Decode.map6 (\card attached damage evolvedFrom conditions fresh -> { card = card, attached = attached, damage = damage, evolvedFrom = evolvedFrom, conditions = conditions, fresh = fresh })
                (Decode.field "card" Decode.string)
                (or "attached" (Decode.list counted) [])
                (or "damage" Decode.int 0)
                (or "evolvedFrom" (Decode.list Decode.string) [])
                (or "conditions" (Decode.list Decode.string) [])
                (or "cameThisTurn" Decode.bool False)

        active =
            field "active" (Decode.nullable pokemon) Nothing

        bench =
            field "bench" (Decode.list pokemon) []

        specs =
            List.indexedMap Tuple.pair (List.filterMap identity [ active ] ++ bench)

        build ( i, p ) =
            { instance = i + 1
            , card = ref p.card
            , evolvedFrom = List.map ref p.evolvedFrom
            , attached = List.concatMap (\( c, n ) -> List.repeat (max 1 n) (ref c)) p.attached
            , damage = p.damage
            , conditions = p.conditions
            }

        boolParam name =
            field name Decode.bool False

        mine =
            { player = "you"
            , active = Maybe.map (\p -> build ( 0, p )) active
            , bench =
                List.indexedMap (\i p -> build ( i + List.length (List.filterMap identity [ active ]), p )) bench
            , hand = { known = cardsOf "hand", unknown = field "handUnknown" Decode.int 0 }
            , deck = field "deckSize" Decode.int 0
            , discardCount = List.length (cardsOf "discard")
            , discard = cardsOf "discard"
            , prizesLeft = field "prizesLeft" Decode.int 6
            , prizesTaken = []
            , buried = 0
            }

        theirs =
            { mine | player = "opponent", active = Nothing, bench = [], hand = { known = [], unknown = 0 }, discard = [], discardCount = 0 }

        evolved =
            specs |> List.filter (\( _, p ) -> not (List.isEmpty p.evolvedFrom) && p.fresh) |> List.map (\( i, _ ) -> i + 1)
    in
    { position = { red = mine, blue = theirs, stadium = optionalField "stadium" Decode.string |> Maybe.map (\name -> { player = "you", card = ref name, otherHalves = [] }) }
    , turn =
        { player = "you"
        , number = field "turnNumber" Decode.int 3
        , firstPlayer =
            if field "goingFirst" Decode.bool True then
                "you"

            else
                "opponent"
        , energyAttached = field "energyAttached" Decode.bool False
        , supporterPlayed = field "supporterPlayed" Decode.bool False
        , stadiumPlayed = field "stadiumPlayed" Decode.bool False
        , retreated = field "retreated" Decode.bool False
        , attacked = False
        , evolved = evolved
        , inPlayAtStart = specs |> List.filter (\( _, p ) -> not p.fresh) |> List.map (\( i, _ ) -> i + 1)
        }
    }


moves : Decoder (List PlanCheck.Move)
moves =
    Decode.list
        (Decode.map5 (\kind card target gains discards -> { move = { kind = kind, card = card, target = target }, gains = gains, discards = discards })
            (Decode.field "kind" Decode.string)
            (Decode.oneOf [ Decode.field "card" (Decode.nullable Decode.string), Decode.succeed Nothing ])
            (Decode.oneOf [ Decode.field "target" (Decode.nullable Decode.string), Decode.succeed Nothing ])
            (Decode.oneOf [ Decode.field "gains" (Decode.list Decode.string), Decode.succeed [] ])
            (Decode.oneOf [ Decode.field "discards" (Decode.list Decode.string), Decode.succeed [] ])
        )
