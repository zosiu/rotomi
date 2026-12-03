module WhatIf exposing (Change, apply, changesDecoder, ops)

{-| "What if" edits of a position, so a picture can show an alternative play.

`apply` takes a position and a list of small edits and returns the edited position
and one sentence per edit. The edits only move cards and numbers around; they are
NOT checked against the rules (no check that an attach is legal, that an attack was
possible, ...). The picture of the result is a drawing of what the caller said.

An edit is `{ op, player?, ... }`. `player` is "red" (the recorder, the default),
"blue", or a player's name. A Pokémon is named "active", "bench 2" (1 = leftmost)
or by its card name.

    attach    { card, to, from? }    a card onto a Pokémon; from "hand" (default), "discard" or a Pokémon
    discard   { card, from? }        a card to the discard pile; from "hand" (default) or a Pokémon
    bench     { card }               a Basic Pokémon from the hand to the Bench
    evolve    { pokemon, card }      a card from the hand evolves the Pokémon
    damage    { pokemon, amount }    add damage (negative heals)
    switch    { to }                 the benched Pokémon becomes Active; the old Active goes to the Bench
    ko        { pokemon }            the Pokémon and all its cards go to the discard pile
    stadium   { card }               a Stadium is in play ("none" clears it)
    condition { pokemon, condition, remove? }   Asleep, Confused, Paralyzed, Burned or Poisoned
    prize     { count? }             Prize cards taken (they join the hand, unseen)
    draw      { cards? | count? }    known cards (by name) or a number of unseen cards into the hand

-}

import Json.Decode as Decode exposing (Decoder)
import Position exposing (Card, Pokemon, Position, Side)


ops : List String
ops =
    [ "attach", "discard", "bench", "evolve", "damage", "switch", "ko", "stadium", "condition", "prize", "draw" ]


type alias Change =
    { op : String
    , player : Maybe String
    , card : Maybe String
    , cards : List String
    , pokemon : Maybe String
    , to : Maybe String
    , from : Maybe String
    , amount : Maybe Float
    , count : Maybe Int
    , condition : Maybe String
    , remove : Bool
    }


changesDecoder : Decoder (List Change)
changesDecoder =
    let
        optional name decoder =
            Decode.oneOf [ Decode.field name decoder |> Decode.map Just, Decode.succeed Nothing ]

        change =
            Decode.map8
                (\op player card cards pokemon to from amount ->
                    { op = op, player = player, card = card, cards = cards, pokemon = pokemon, to = to, from = from, amount = amount, count = Nothing, condition = Nothing, remove = False }
                )
                (Decode.field "op" Decode.string)
                (optional "player" Decode.string)
                (optional "card" Decode.string)
                (Decode.oneOf [ Decode.field "cards" (Decode.list Decode.string), Decode.succeed [] ])
                (optional "pokemon" Decode.string)
                (optional "to" Decode.string)
                (optional "from" Decode.string)
                (optional "amount" Decode.float)
                |> Decode.andThen
                    (\partial ->
                        Decode.map3 (\count condition remove -> { partial | count = count, condition = condition, remove = remove })
                            (optional "count" Decode.int)
                            (optional "condition" Decode.string)
                            (Decode.oneOf [ Decode.field "remove" Decode.bool, Decode.succeed False ])
                    )
    in
    Decode.list change



-- HELPERS


norm : String -> String
norm text =
    String.words (String.toLower text) |> String.join " "


type Key
    = Red
    | Blue


sideOf : Position -> Maybe String -> Result String ( Key, Side )
sideOf position spec =
    case Maybe.map norm spec of
        Nothing ->
            Ok ( Red, position.red )

        Just "red" ->
            Ok ( Red, position.red )

        Just "blue" ->
            Ok ( Blue, position.blue )

        Just wanted ->
            if norm position.red.player == wanted then
                Ok ( Red, position.red )

            else if norm position.blue.player == wanted then
                Ok ( Blue, position.blue )

            else
                Err ("Unknown player \"" ++ Maybe.withDefault "" spec ++ "\". Use \"red\" (" ++ position.red.player ++ "), \"blue\" (" ++ position.blue.player ++ ") or a name.")


withSide : Key -> Side -> Position -> Position
withSide key side position =
    case key of
        Red ->
            { position | red = side }

        Blue ->
            { position | blue = side }


findPokemon : Side -> String -> Result String ( String, Pokemon )
findPokemon side ref =
    let
        all =
            Position.listPokemon side

        wanted =
            norm ref

        pick =
            case List.filter (\( r, _ ) -> r == wanted) all of
                hit :: _ ->
                    Just hit

                [] ->
                    case List.filter (\( _, p ) -> norm p.card.name == wanted) all of
                        hit :: _ ->
                            Just hit

                        [] ->
                            List.filter (\( _, p ) -> String.contains wanted (norm p.card.name)) all |> List.head
    in
    case pick of
        Just hit ->
            Ok hit

        Nothing ->
            Err
                (side.player
                    ++ " has no Pokémon \""
                    ++ ref
                    ++ "\". In play: "
                    ++ (if List.isEmpty all then
                            "none"

                        else
                            String.join ", " (List.map (\( r, p ) -> r ++ " (" ++ p.card.name ++ ")") all)
                       )
                    ++ "."
                )


{-| Change one Pokémon, found by the name `findPokemon` gave it. -}
updatePokemon : String -> (Pokemon -> Pokemon) -> Side -> Side
updatePokemon ref f side =
    if ref == "active" then
        { side | active = Maybe.map f side.active }

    else
        { side | bench = List.indexedMap (\i p -> if "bench " ++ String.fromInt (i + 1) == ref then f p else p) side.bench }


indexOfCard : List Card -> String -> Maybe Int
indexOfCard cards name =
    let
        wanted =
            norm name

        indexWhere test =
            cards |> List.indexedMap Tuple.pair |> List.filter (\( _, c ) -> test c) |> List.head |> Maybe.map Tuple.first
    in
    case indexWhere (\c -> norm c.name == wanted || c.id == name) of
        Just i ->
            Just i

        Nothing ->
            indexWhere (\c -> String.contains wanted (norm c.name))


{-| The card at `i`, and the list without it. -}
removeAt : Int -> List a -> Maybe ( a, List a )
removeAt i list =
    case List.drop i list of
        hit :: _ ->
            Just ( hit, List.take i list ++ List.drop (i + 1) list )

        [] ->
            Nothing


names : List Card -> String
names cards =
    if List.isEmpty cards then
        "nothing"

    else
        String.join ", " (List.map .name cards)


{-| A card taken out of the hand. The recorder's hand is known; the opponent's is not,
so a card named there is taken from the unseen part of the hand. -}
takeFromHand : Side -> String -> Bool -> Result String ( Card, Side )
takeFromHand side name isRecorder =
    case indexOfCard side.hand.known name |> Maybe.andThen (\i -> removeAt i side.hand.known) of
        Just ( card, rest ) ->
            Ok ( card, { side | hand = { known = rest, unknown = side.hand.unknown } } )

        Nothing ->
            if not isRecorder && side.hand.unknown > 0 then
                Ok ( { id = name, name = name }, { side | hand = { known = side.hand.known, unknown = side.hand.unknown - 1 } } )

            else
                Err
                    ("\""
                        ++ name
                        ++ "\" is not in "
                        ++ side.player
                        ++ "'s known hand ("
                        ++ (if List.isEmpty side.hand.known then
                                "empty"

                            else
                                names side.hand.known
                           )
                        ++ ")."
                    )


toDiscard : Card -> Side -> Side
toDiscard card side =
    { side | discard = side.discard ++ [ card ], discardCount = side.discardCount + 1 }


takeFromPokemon : Side -> String -> String -> Result String ( Card, Side )
takeFromPokemon side ref name =
    findPokemon side ref
        |> Result.andThen
            (\( found, pokemon ) ->
                case indexOfCard pokemon.attached name |> Maybe.andThen (\i -> removeAt i pokemon.attached) of
                    Just ( card, rest ) ->
                        Ok ( card, updatePokemon found (\p -> { p | attached = rest }) side )

                    Nothing ->
                        Err ("\"" ++ name ++ "\" is not attached to " ++ pokemon.card.name ++ " (attached: " ++ names pokemon.attached ++ ").")
            )


takeCard : Side -> Maybe String -> String -> Bool -> Result String ( Card, Side )
takeCard side from name isRecorder =
    case norm (Maybe.withDefault "hand" from) of
        "hand" ->
            takeFromHand side name isRecorder

        "discard" ->
            case indexOfCard side.discard name |> Maybe.andThen (\i -> removeAt i side.discard) of
                Just ( card, rest ) ->
                    Ok ( card, { side | discard = rest, discardCount = side.discardCount - 1 } )

                Nothing ->
                    Err
                        ("\""
                            ++ name
                            ++ "\" is not in "
                            ++ side.player
                            ++ "'s discard pile (known: "
                            ++ names side.discard
                            ++ ")."
                        )

        _ ->
            takeFromPokemon side (Maybe.withDefault "hand" from) name


need : Change -> String -> Maybe String -> Result String String
need change field value =
    case value of
        Just text ->
            if text == "" then
                missing change field

            else
                Ok text

        Nothing ->
            missing change field


missing : Change -> String -> Result String a
missing change field =
    Err ("The \"" ++ change.op ++ "\" change needs \"" ++ field ++ "\".")


conditionName : String -> Maybe String
conditionName text =
    case norm text of
        "asleep" ->
            Just "Asleep"

        "sleep" ->
            Just "Asleep"

        "confused" ->
            Just "Confused"

        "paralyzed" ->
            Just "Paralyzed"

        "paralysed" ->
            Just "Paralyzed"

        "burned" ->
            Just "Burned"

        "burn" ->
            Just "Burned"

        "poisoned" ->
            Just "Poisoned"

        "poison" ->
            Just "Poisoned"

        _ ->
            Nothing



-- APPLYING


applyOne : Change -> Position -> Result String ( Position, String )
applyOne change position =
    if not (List.member change.op ops) then
        Err ("Unknown change \"" ++ change.op ++ "\". Known: " ++ String.join ", " ops ++ ".")

    else
        sideOf position change.player
            |> Result.andThen
                (\( key, side ) ->
                    let
                        isRecorder =
                            key == Red

                        who =
                            side.player

                        done newSide note =
                            Ok ( withSide key newSide position, note )
                    in
                    case change.op of
                        "attach" ->
                            Result.map3 (\name toRef () -> ( name, toRef )) (need change "card" change.card) (need change "to" change.to) (Ok ())
                                |> Result.andThen
                                    (\( name, toRef ) ->
                                        findPokemon side toRef
                                            |> Result.andThen
                                                (\( ref, target ) ->
                                                    takeCard side change.from name isRecorder
                                                        |> Result.andThen
                                                            (\( card, taken ) ->
                                                                done (updatePokemon ref (\p -> { p | attached = p.attached ++ [ card ] }) taken)
                                                                    (who ++ " attaches " ++ card.name ++ " to " ++ target.card.name)
                                                            )
                                                )
                                    )

                        "discard" ->
                            need change "card" change.card
                                |> Result.andThen (\name -> takeCard side change.from name isRecorder)
                                |> Result.andThen (\( card, taken ) -> done (toDiscard card taken) (who ++ " discards " ++ card.name))

                        "bench" ->
                            need change "card" change.card
                                |> Result.andThen (\name -> takeFromHand side name isRecorder)
                                |> Result.andThen
                                    (\( card, taken ) ->
                                        done { taken | bench = taken.bench ++ [ { instance = -1, card = card, evolvedFrom = [], attached = [], damage = 0, conditions = [] } ] }
                                            (who ++ " benches " ++ card.name)
                                    )

                        "evolve" ->
                            need change "pokemon" change.pokemon
                                |> Result.andThen (findPokemon side)
                                |> Result.andThen
                                    (\( ref, target ) ->
                                        need change "card" change.card
                                            |> Result.andThen (\name -> takeFromHand side name isRecorder)
                                            |> Result.andThen
                                                (\( card, taken ) ->
                                                    done (updatePokemon ref (\p -> { p | evolvedFrom = p.evolvedFrom ++ [ p.card ], card = card }) taken)
                                                        (who ++ " evolves " ++ target.card.name ++ " into " ++ card.name)
                                                )
                                    )

                        "damage" ->
                            need change "pokemon" change.pokemon
                                |> Result.andThen (findPokemon side)
                                |> Result.andThen
                                    (\( ref, target ) ->
                                        case change.amount of
                                            Just amount ->
                                                let
                                                    delta =
                                                        round amount

                                                    now =
                                                        max 0 (target.damage + delta)
                                                in
                                                done (updatePokemon ref (\p -> { p | damage = now }) side)
                                                    (target.card.name
                                                        ++ (if delta >= 0 then " takes " else " heals ")
                                                        ++ String.fromInt (abs delta)
                                                        ++ " (now "
                                                        ++ String.fromInt now
                                                        ++ ")"
                                                    )

                                            Nothing ->
                                                missing change "amount"
                                    )

                        "switch" ->
                            need change "to" change.to
                                |> Result.andThen (findPokemon side)
                                |> Result.andThen
                                    (\( ref, incoming ) ->
                                        if ref == "active" then
                                            Err (incoming.card.name ++ " is already Active.")

                                        else
                                            let
                                                index =
                                                    String.dropLeft 6 ref |> String.toInt |> Maybe.withDefault 1 |> (\n -> n - 1)

                                                outgoing =
                                                    Maybe.map (\p -> { p | conditions = [] }) side.active

                                                bench =
                                                    case outgoing of
                                                        Just old ->
                                                            List.indexedMap (\i p -> if i == index then old else p) side.bench

                                                        Nothing ->
                                                            List.take index side.bench ++ List.drop (index + 1) side.bench
                                            in
                                            done { side | active = Just incoming, bench = bench }
                                                (who
                                                    ++ " switches "
                                                    ++ incoming.card.name
                                                    ++ " in"
                                                    ++ (case outgoing of
                                                            Just old ->
                                                                " for " ++ old.card.name

                                                            Nothing ->
                                                                ""
                                                       )
                                                )
                                    )

                        "ko" ->
                            need change "pokemon" change.pokemon
                                |> Result.andThen (findPokemon side)
                                |> Result.andThen
                                    (\( ref, target ) ->
                                        let
                                            without =
                                                if ref == "active" then
                                                    { side | active = Nothing }

                                                else
                                                    { side | bench = List.indexedMap Tuple.pair side.bench |> List.filter (\( i, _ ) -> "bench " ++ String.fromInt (i + 1) /= ref) |> List.map Tuple.second }
                                        in
                                        done
                                            (List.foldl toDiscard without (target.card :: target.evolvedFrom ++ target.attached))
                                            (target.card.name ++ " is Knocked Out")
                                    )

                        "stadium" ->
                            need change "card" change.card
                                |> Result.andThen
                                    (\name ->
                                        if norm name == "none" then
                                            Ok ( { position | stadium = Nothing }, "the Stadium leaves play" )

                                        else
                                            takeFromHand side name isRecorder
                                                |> Result.map
                                                    (\( card, taken ) ->
                                                        ( withSide key taken { position | stadium = Just { player = who, card = card, otherHalves = [] } }
                                                        , who ++ " plays " ++ card.name
                                                        )
                                                    )
                                    )

                        "condition" ->
                            need change "pokemon" change.pokemon
                                |> Result.andThen (findPokemon side)
                                |> Result.andThen
                                    (\( ref, target ) ->
                                        need change "condition" change.condition
                                            |> Result.andThen
                                                (\text ->
                                                    case conditionName text of
                                                        Nothing ->
                                                            Err ("Unknown condition \"" ++ text ++ "\". Use Asleep, Confused, Paralyzed, Burned or Poisoned.")

                                                        Just condition ->
                                                            let
                                                                conditions p =
                                                                    if change.remove then
                                                                        List.filter (\c -> c /= condition) p.conditions

                                                                    else if List.member condition p.conditions then
                                                                        p.conditions

                                                                    else
                                                                        p.conditions ++ [ condition ]
                                                            in
                                                            done (updatePokemon ref (\p -> { p | conditions = conditions p }) side)
                                                                (target.card.name
                                                                    ++ " is "
                                                                    ++ (if change.remove then "no longer " else "")
                                                                    ++ condition
                                                                )
                                                )
                                    )

                        "prize" ->
                            let
                                count =
                                    min (Maybe.withDefault 1 change.count) side.prizesLeft
                            in
                            done { side | prizesLeft = side.prizesLeft - count, hand = { known = side.hand.known, unknown = side.hand.unknown + count } }
                                (who ++ " takes " ++ String.fromInt count ++ " Prize card(s)")

                        _ ->
                            -- draw
                            let
                                unseen =
                                    Maybe.withDefault
                                        (if List.isEmpty change.cards then
                                            1

                                         else
                                            0
                                        )
                                        change.count

                                named =
                                    List.map (\name -> { id = name, name = name }) change.cards
                            in
                            done
                                { side
                                    | hand = { known = side.hand.known ++ named, unknown = side.hand.unknown + unseen }
                                    , deck = max 0 (side.deck - List.length named - unseen)
                                }
                                (who
                                    ++ " draws "
                                    ++ (if List.isEmpty change.cards then
                                            String.fromInt unseen ++ " card(s)"

                                        else
                                            String.join ", " change.cards
                                       )
                                )
                )


{-| The edited position, and one sentence per change. A change that cannot be made stops it: the message says which. -}
apply : List Change -> Position -> Result String ( Position, List String )
apply changes position =
    changes
        |> List.indexedMap Tuple.pair
        |> List.foldl
            (\( i, change ) acc ->
                acc
                    |> Result.andThen
                        (\( current, notes ) ->
                            applyOne change current
                                |> Result.map (\( next, note ) -> ( next, notes ++ [ note ] ))
                                |> Result.mapError (\message -> "Change " ++ String.fromInt (i + 1) ++ " (" ++ change.op ++ "): " ++ message)
                        )
            )
            (Ok ( position, [] ))
