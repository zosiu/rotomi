module PlanCheck exposing (Move, Step, check, remaining)

{-| Checks a PLAN: several moves in a row in one turn. A single `legalActions` answer cannot do this, because what one
move uses up (the one Supporter, the one Energy attachment, the retreat, the attack that ends the turn) changes the
options for the next. Each move is checked against the options of the position the earlier moves led to.

Card effects are not executed: an Item or Supporter only leaves the hand, so after one the real board may differ.

-}

import Dict exposing (Dict)
import LegalActions exposing (Certainty(..), Facts, Played, Turn)
import Position exposing (Position)
import WhatIf


{-| A move of the plan, and what its card effect did to the hand (decided by the one who reads the card text): cards that
entered the hand (a search, a draw) and other cards that left it (a cost). -}
type alias Move =
    { move : Played
    , gains : List String
    , discards : List String
    }


type alias Step =
    { index : Int
    , move : Played
    , ok : Bool
    , certainty : Certainty
    , problem : Maybe String
    , remaining : List String
    , notes : List String
    }


{-| What the player can still do this turn, as plain phrases. -}
remaining : Turn -> List String
remaining turn =
    let
        firstOfGame =
            turn.number == 1
    in
    if turn.attacked then
        [ "nothing: an attack ends the turn" ]

    else
        List.filterMap identity
            [ if turn.energyAttached then Nothing else Just "1 Energy attachment"
            , if turn.supporterPlayed || firstOfGame then Nothing else Just "1 Supporter"
            , if turn.stadiumPlayed then Nothing else Just "1 Stadium"
            , if turn.retreated then Nothing else Just "1 retreat"
            , Just "any number of Items, Tools and Basics (Bench room), evolutions"
            , if firstOfGame then Nothing else Just "1 attack (ends the turn)"
            ]


side : Turn -> Position -> Position.Side
side turn position =
    if turn.player == position.red.player then
        position.red

    else
        position.blue


{-| Run the moves in order. The first move that is not allowed stops the plan; the rest are not checked. -}
check : Dict String Facts -> Turn -> Position -> List Move -> List Step
check facts turn position planned =
    let
        go index remainingMoves currentTurn currentPosition ended acc =
            case remainingMoves of
                [] ->
                    List.reverse acc

                planStep :: rest ->
                    let
                        move =
                            planStep.move

                        options =
                            (LegalActions.legalActions facts currentTurn currentPosition).options

                        found =
                            options
                                |> List.filter
                                    (\o ->
                                        o.kind == move.kind
                                            && (move.card == Nothing || o.card == move.card)
                                            && (case move.target of
                                                    Just name ->
                                                        List.any (\t -> t.name == name) o.targets

                                                    Nothing ->
                                                        True
                                               )
                                    )

                        certainty =
                            if List.all (\o -> o.certainty == CheckCardText) found && not (List.isEmpty found) then
                                CheckCardText

                            else
                                Certain
                    in
                    case ended of
                        Just why ->
                            List.reverse acc ++ [ stopped index move why currentTurn ] ++ List.indexedMap (\i m -> notChecked (index + 1 + i) m.move currentTurn) rest

                        Nothing ->
                            if List.isEmpty found then
                                List.reverse acc
                                    ++ [ stopped index move (whyNot facts currentTurn currentPosition move) currentTurn ]
                                    ++ List.indexedMap (\i m -> notChecked (index + 1 + i) m.move currentTurn) rest

                            else
                                let
                                    ( nextTurn, nextPosition, notes ) =
                                        advance currentTurn currentPosition planStep found

                                    step =
                                        { index = index
                                        , move = move
                                        , ok = True
                                        , certainty = certainty
                                        , problem = Nothing
                                        , remaining = remaining nextTurn
                                        , notes = notes
                                        }
                                in
                                go (index + 1)
                                    rest
                                    nextTurn
                                    nextPosition
                                    (if move.kind == "attack" then Just "the turn already ended with an attack" else if move.kind == "pass" then Just "the turn already ended" else Nothing)
                                    (step :: acc)
    in
    go 1 planned turn position Nothing []


stopped : Int -> Played -> String -> Turn -> Step
stopped index move why turn =
    { index = index, move = move, ok = False, certainty = Certain, problem = Just why, remaining = remaining turn, notes = [] }


notChecked : Int -> Played -> Turn -> Step
notChecked index move turn =
    { index = index, move = move, ok = False, certainty = Certain, problem = Just "not checked: an earlier move of the plan is not allowed", remaining = remaining turn, notes = [] }


whyNot : Dict String Facts -> Turn -> Position -> Played -> String
whyNot _ turn position move =
    let
        inHand =
            case move.card of
                Just name ->
                    List.any (\c -> c.name == name) (side turn position).hand.known

                Nothing ->
                    True
    in
    if turn.attacked then
        "an attack already ended the turn"

    else if move.kind == "attach" && turn.energyAttached then
        "an Energy was already attached this turn"

    else if move.kind == "supporter" && turn.supporterPlayed then
        "a Supporter was already played this turn (one per turn)"

    else if move.kind == "supporter" && turn.number == 1 then
        "no Supporter on the first player's first turn"

    else if move.kind == "stadium" && turn.stadiumPlayed then
        "a Stadium was already played this turn"

    else if move.kind == "retreat" && turn.retreated then
        "already retreated this turn"

    else if move.kind == "attack" && turn.number == 1 then
        "no attack on the first player's first turn"

    else if not inHand && List.member move.kind [ "attach", "bench", "evolve", "item", "supporter", "tool", "stadium" ] then
        "that card is not in the known hand at this point of the plan"

    else
        "not among the legal options at this point of the plan (target, Energy cost, Bench room or a condition)"


{-| The move itself, then what its effect did to the hand, as declared. -}
advance : Turn -> Position -> Move -> List LegalActions.Option -> ( Turn, Position, List String )
advance turn position planStep found =
    let
        ( nextTurn, moved, notes ) =
            advanceMove turn position planStep.move found

        change op names =
            { op = op
            , player = Just turn.player
            , card = Nothing
            , cards = names
            , pokemon = Nothing
            , to = Nothing
            , from = Nothing
            , amount = Nothing
            , count = Nothing
            , condition = Nothing
            , remove = False
            }

        edits =
            (if List.isEmpty planStep.gains then [] else [ change "draw" planStep.gains ])
                ++ List.map (\name -> let c = change "discard" [] in { c | card = Just name }) planStep.discards
    in
    if List.isEmpty edits then
        ( nextTurn, moved, notes )

    else
        case WhatIf.apply edits moved of
            Ok ( edited, _ ) ->
                ( nextTurn, edited, List.filter (\n -> not (String.contains "not simulated" n)) notes ++ [ "hand updated as declared: +" ++ String.join ", " planStep.gains ++ (if List.isEmpty planStep.discards then "" else "; -" ++ String.join ", " planStep.discards) ] )

            Err message ->
                ( nextTurn, moved, notes ++ [ "declared hand changes not applied: " ++ message ] )


advanceMove : Turn -> Position -> Played -> List LegalActions.Option -> ( Turn, Position, List String )
advanceMove turn position move found =
    let
        targetRef =
            found
                |> List.concatMap .targets
                |> List.filter (\t -> Just t.name == move.target)
                |> List.head
                |> Maybe.map .ref

        change op =
            { op = op
            , player = Just turn.player
            , card = move.card
            , cards = []
            , pokemon = Nothing
            , to = targetRef
            , from = Nothing
            , amount = Nothing
            , count = Nothing
            , condition = Nothing
            , remove = False
            }

        applied changes =
            case WhatIf.apply changes position of
                Ok ( moved, _ ) ->
                    ( moved, [] )

                Err message ->
                    ( position, [ "board not updated: " ++ message ] )

        instanceAt ref =
            let
                s =
                    side turn position
            in
            case String.words (Maybe.withDefault "" ref) of
                [ "active" ] ->
                    Maybe.map .instance s.active

                [ "bench", n ] ->
                    String.toInt n |> Maybe.andThen (\i -> List.drop (i - 1) s.bench |> List.head) |> Maybe.map .instance

                _ ->
                    Nothing

        effectsNote =
            "the card's own effect is not simulated: the hand and board may differ from here"
    in
    case move.kind of
        "attach" ->
            applied [ change "attach" ] |> (\( p, n ) -> ( { turn | energyAttached = True }, p, n ))

        "tool" ->
            applied [ change "attach" ] |> (\( p, n ) -> ( turn, p, n ))

        "bench" ->
            applied [ change "bench" ] |> (\( p, n ) -> ( turn, p, n ))

        "evolve" ->
            let
                evolve =
                    change "evolve"
            in
            applied [ { evolve | pokemon = targetRef, to = Nothing } ]
                |> (\( p, n ) -> ( { turn | evolved = Maybe.withDefault [] (Maybe.map List.singleton (instanceAt targetRef)) ++ turn.evolved }, p, n ))

        "retreat" ->
            applied [ change "switch" ] |> (\( p, n ) -> ( { turn | retreated = True }, p, n ))

        "stadium" ->
            applied [ change "stadium" ] |> (\( p, n ) -> ( { turn | stadiumPlayed = True }, p, n ))

        "supporter" ->
            applied [ change "discard" ] |> (\( p, n ) -> ( { turn | supporterPlayed = True }, p, n ++ [ effectsNote ] ))

        "item" ->
            applied [ change "discard" ] |> (\( p, n ) -> ( turn, p, n ++ [ effectsNote ] ))

        "attack" ->
            ( { turn | attacked = True }, position, [ "damage and effects are not simulated" ] )

        "ability" ->
            ( turn, position, [ effectsNote ] )

        _ ->
            ( turn, position, [] )
