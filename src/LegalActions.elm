module LegalActions exposing
    ( Certainty(..)
    , Facts
    , Option
    , Played
    , Target
    , Turn
    , encodeOption
    , encodePlayed
    , factsDecoder
    , isListed
    , legalActions
    , summary
    )

{-| What a player could do at one moment of their turn, as far as the RULES decide it (Tier 1).

Every option is `Certain` (the rules allow it with the cards and board as they are) or
`CheckCardText` (it depends on what a card's own text does, for example how much Energy a
Special Energy provides). Effects of card text are never executed: an Item that needs a target
is listed as playable, and an Ability is not listed at all (Tier 2 will).

What is decided here: one Energy attach per turn; one Supporter per turn, none for the player who
goes first on their first turn; one Stadium per turn, of a different name than the one in play; Basic
Pokémon to the Bench while it has room; evolving (the right Pokémon, not one that came into play or
evolved this turn, never on a player's first turn); retreating (once, not Asleep or Paralyzed, Energy
for the cost); attacking (not on the first player's first turn, not Asleep or Paralyzed, Energy for the cost).

-}

import Dict exposing (Dict)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode exposing (Value)
import Position exposing (Pokemon, Position, Side)



-- WHAT THE CARDS ARE


{-| What the rules need to know about a card. -}
type alias Facts =
    { name : String
    , category : String
    , subtypes : List String
    , evolvesFrom : Maybe String
    , retreatCost : List String
    , attacks : List { name : String, cost : List String, damage : String }
    , abilities : List { name : String, text : String }
    , -- The card's own text (Trainers, Tools, Energy).
      rule : Maybe String
    }


mentionsFirstTurn : Facts -> Bool
mentionsFirstTurn f =
    let
        text =
            String.toLower (Maybe.withDefault "" f.rule)
    in
    List.any (\phrase -> String.contains phrase text) [ "first turn", "going first", "go first", "goes first" ]


{-| Facts of cards by id, from the card API's cards as `StateExport` encodes them. -}
factsDecoder : Decoder (Dict String Facts)
factsDecoder =
    Decode.dict
        (Decode.map8 Facts
            (Decode.field "name" Decode.string)
            (Decode.field "category" Decode.string)
            (Decode.field "subtypes" (Decode.list Decode.string))
            (Decode.oneOf [ Decode.field "evolvesFrom" (Decode.nullable Decode.string), Decode.succeed Nothing ])
            (Decode.field "retreatCost" (Decode.list Decode.string))
            (Decode.field "attacks"
                (Decode.list
                    (Decode.map3 (\n c d -> { name = n, cost = c, damage = d })
                        (Decode.field "name" Decode.string)
                        (Decode.field "cost" (Decode.list Decode.string))
                        (Decode.oneOf [ Decode.field "damage" Decode.string, Decode.succeed "" ])
                    )
                )
            )
            (Decode.oneOf
                [ Decode.field "abilities"
                    (Decode.list
                        (Decode.map2 (\n t -> { name = n, text = t })
                            (Decode.field "name" Decode.string)
                            (Decode.field "text" Decode.string)
                        )
                    )
                , Decode.succeed []
                ]
            )
            (Decode.oneOf [ Decode.field "rule" (Decode.nullable Decode.string), Decode.succeed Nothing ])
        )



-- THE TURN


{-| Where the turn is: whose it is, which turn of the game, and what the player has already used. -}
type alias Turn =
    { player : String
    , number : Int
    , firstPlayer : String
    , energyAttached : Bool
    , supporterPlayed : Bool
    , stadiumPlayed : Bool
    , retreated : Bool
    , attacked : Bool
    , -- Pokémon that evolved this turn.
      evolved : List Int
    , -- Pokémon that were in play when the turn began: the others came into play this turn.
      inPlayAtStart : List Int
    }


type Certainty
    = Certain
    | CheckCardText


type alias Target =
    { ref : String, name : String }


{-| `kind`: attach, bench, evolve, retreat, attack, item, supporter, tool, stadium or pass. -}
type alias Option =
    { kind : String
    , card : Maybe String
    , targets : List Target
    , text : String
    , certainty : Certainty
    }


{-| What was actually played at a step, in the same terms as an option. -}
type alias Played =
    { kind : String
    , card : Maybe String
    , target : Maybe String
    }



-- ENUMERATING


legalActions : Dict String Facts -> Turn -> Position -> { options : List Option, notes : List String }
legalActions facts turn position =
    let
        isRecorder =
            turn.player == position.red.player

        side =
            if isRecorder then
                position.red

            else
                position.blue

        factsOf card =
            Dict.get card.id facts

        pokemon =
            Position.listPokemon side

        target ( ref, p ) =
            { ref = ref, name = p.card.name }

        hand =
            side.hand.known
                |> List.foldl (\c acc -> if List.any (\k -> k.name == c.name) acc then acc else acc ++ [ c ]) []

        handOf test =
            hand |> List.filterMap (\c -> factsOf c |> Maybe.andThen (\f -> if test f then Just ( c, f ) else Nothing))

        isFirstPlayersFirstTurn =
            turn.number == 1

        isFirstTurn =
            turn.number <= 2

        bench =
            handOf (\f -> f.category == "pokemon" && f.evolvesFrom == Nothing)

        evolutions =
            handOf (\f -> f.category == "pokemon" && f.evolvesFrom /= Nothing)

        energy =
            handOf (\f -> f.category == "energy")

        has subtype f =
            List.member subtype f.subtypes

        items =
            handOf (has "Item")

        supporters =
            handOf (has "Supporter")

        tools =
            handOf (has "Tool")

        stadiums =
            handOf (has "Stadium")

        holdsTool ( _, p ) =
            List.any (\c -> factsOf c |> Maybe.map (has "Tool") |> Maybe.withDefault False) p.attached

        unknownHand =
            side.hand.unknown > 0

        -- Each rule that rules something out says so, so the list never looks complete by accident.
        notes =
            List.filterMap identity
                [ if unknownHand then
                    Just (side.player ++ "'s hand has " ++ String.fromInt side.hand.unknown ++ " card(s) the log does not show: options that need one of those are not listed (the known cards of the hand are used).")

                  else
                    Nothing
                , if isFirstPlayersFirstTurn then
                    Just "First player's first turn: no Supporter, no attack, no evolving."

                  else if isFirstTurn then
                    Just "A player's first turn: no evolving."

                  else
                    Nothing
                , if List.any (\c -> factsOf c == Nothing) side.hand.known then
                    Just ("No card data for: " ++ String.join ", " (List.map .name (List.filter (\c -> factsOf c == Nothing) side.hand.known)) ++ " (not listed).")

                  else
                    Nothing
                , Just "Options marked check-card-text depend on card text, which is quoted, not executed (Abilities are listed with their text). Not covered: Rare Candy and other effects that change these rules, cost reductions (Energy for attacks), and what an Item or Supporter needs."
                ]

        attach =
            if turn.energyAttached then
                []

            else
                energy
                    |> List.map
                        (\( c, _ ) ->
                            { kind = "attach"
                            , card = Just c.name
                            , targets = List.map target pokemon
                            , text = "Attach " ++ c.name ++ " (once per turn)"
                            , certainty = Certain
                            }
                        )

        benchOptions =
            let
                full =
                    List.length side.bench >= 5

                certainty =
                    if not full then
                        Just Certain

                    else if position.stadium /= Nothing then
                        -- Some Stadiums change how many Pokémon the Bench holds.
                        Just CheckCardText

                    else
                        Nothing
            in
            case certainty of
                Nothing ->
                    []

                Just c ->
                    bench
                        |> List.map
                            (\( card_, _ ) ->
                                { kind = "bench"
                                , card = Just card_.name
                                , targets = []
                                , text =
                                    "Put "
                                        ++ card_.name
                                        ++ " on the Bench ("
                                        ++ String.fromInt (List.length side.bench)
                                        ++ "/5"
                                        ++ (if full then ", full: only if the Stadium in play allows more" else "")
                                        ++ ")"
                                , certainty = c
                                }
                            )

        evolve =
            if isFirstTurn then
                []

            else
                evolutions
                    |> List.filterMap
                        (\( c, f ) ->
                            let
                                named =
                                    pokemon |> List.filter (\( _, p ) -> Just p.card.name == f.evolvesFrom)

                                allowed ( _, p ) =
                                    List.member p.instance turn.inPlayAtStart && not (List.member p.instance turn.evolved)

                                targets =
                                    named |> List.filter allowed |> List.map target

                                restricted =
                                    named |> List.filter (allowed >> not) |> List.map target
                            in
                            if not (List.isEmpty targets) then
                                Just { kind = "evolve", card = Just c.name, targets = targets, text = "Evolve into " ++ c.name, certainty = Certain }

                            else if not (List.isEmpty restricted) then
                                -- Came into play or evolved this turn: the rules say no, a card effect may say yes.
                                Just { kind = "evolve", card = Just c.name, targets = restricted, text = "Evolve into " ++ c.name ++ " (this Pokémon came into play or evolved this turn: only if a card effect allows it)", certainty = CheckCardText }

                            else
                                Nothing
                        )

        retreat =
            case side.active of
                Just active ->
                    if turn.retreated || List.isEmpty side.bench || hasAny [ "Asleep", "Paralyzed" ] active.conditions then
                        []

                    else
                        case Dict.get active.card.id facts of
                            Just f ->
                                let
                                    cost =
                                        String.fromInt (List.length f.retreatCost)

                                    option certainty text =
                                        [ { kind = "retreat"
                                          , card = Just active.card.name
                                          , targets = List.indexedMap (\i p -> { ref = "bench " ++ String.fromInt (i + 1), name = p.card.name }) side.bench
                                          , text = text
                                          , certainty = certainty
                                          }
                                        ]
                                in
                                case canPay factsOf active.attached f.retreatCost of
                                    Just certainty ->
                                        option certainty ("Retreat " ++ active.card.name ++ " (cost " ++ cost ++ ")")

                                    Nothing ->
                                        -- The Energy attached does not pay the cost, so only a card effect that lowers it makes this possible.
                                        option CheckCardText ("Retreat " ++ active.card.name ++ " (cost " ++ cost ++ ", not enough Energy attached: only if a card effect lowers the cost)")

                            Nothing ->
                                []

                Nothing ->
                    []

        attack =
            case side.active of
                Just active ->
                    if isFirstPlayersFirstTurn || turn.attacked || hasAny [ "Asleep", "Paralyzed" ] active.conditions then
                        []

                    else
                        Dict.get active.card.id facts
                            |> Maybe.map .attacks
                            |> Maybe.withDefault []
                            |> List.filterMap
                                (\a ->
                                    let
                                        describe note =
                                            active.card.name ++ " attacks with " ++ a.name ++ " [" ++ String.join " " a.cost ++ "]" ++ (if a.damage == "" then "" else " " ++ a.damage) ++ note
                                    in
                                    Just
                                        (case canPay factsOf active.attached a.cost of
                                            Just certainty ->
                                                { kind = "attack", card = Just a.name, targets = [], text = describe "", certainty = certainty }

                                            Nothing ->
                                                -- The Energy attached does not pay the cost: an Ability or other effect may lower it.
                                                { kind = "attack", card = Just a.name, targets = [], text = describe " (Energy attached does not pay the cost: only if a card effect lowers it)", certainty = CheckCardText }
                                        )
                                )

                Nothing ->
                    []

        playItems =
            List.map (\( c, _ ) -> { kind = "item", card = Just c.name, targets = [], text = "Play " ++ c.name ++ " (Item; its text may need a target)", certainty = Certain }) items

        -- On the first player's first turn only a Supporter whose own text says it can be played then.
        playSupporters =
            if turn.supporterPlayed then
                []

            else if isFirstPlayersFirstTurn then
                supporters
                    |> List.filter (\( _, f ) -> mentionsFirstTurn f)
                    |> List.map (\( c, f ) -> { kind = "supporter", card = Just c.name, targets = [], text = "Play " ++ c.name ++ " (Supporter; its text mentions the first turn: " ++ Maybe.withDefault "" f.rule ++ ")", certainty = CheckCardText })

            else
                List.map (\( c, _ ) -> { kind = "supporter", card = Just c.name, targets = [], text = "Play " ++ c.name ++ " (Supporter, once per turn)", certainty = Certain }) supporters

        -- Cards in play whose text may add attacks, Abilities or other effects: Tools, Special Energy, the Stadium.
        effects =
            let
                quoted c =
                    factsOf c |> Maybe.andThen .rule |> Maybe.withDefault ""

                fromTool ( ref, p ) =
                    p.attached
                        |> List.filter (\c -> factsOf c |> Maybe.map (\f -> List.member "Tool" f.subtypes || List.member "Special Energy" f.subtypes) |> Maybe.withDefault False)
                        |> List.map (\c -> { kind = "effect", card = Just c.name, targets = [], text = c.name ++ " on " ++ ref ++ " (" ++ p.card.name ++ ") may add an attack, Ability or effect: " ++ quoted c, certainty = CheckCardText })

                fromStadium =
                    case position.stadium of
                        Just st ->
                            [ { kind = "effect", card = Just st.card.name, targets = [], text = "Stadium " ++ st.card.name ++ " may add an effect: " ++ quoted st.card, certainty = CheckCardText } ]

                        Nothing ->
                            []
            in
            List.concatMap fromTool pokemon ++ fromStadium

        playTools =
            tools
                |> List.filterMap
                    (\( c, _ ) ->
                        case List.filter (holdsTool >> not) pokemon |> List.map target of
                            [] ->
                                Nothing

                            targets ->
                                Just { kind = "tool", card = Just c.name, targets = targets, text = "Attach " ++ c.name ++ " (Pokémon Tool, one per Pokémon)", certainty = Certain }
                    )

        playStadiums =
            if turn.stadiumPlayed then
                []

            else
                stadiums
                    |> List.filter (\( c, _ ) -> Maybe.map (\st -> st.card.name /= c.name) position.stadium |> Maybe.withDefault True)
                    |> List.map (\( c, _ ) -> { kind = "stadium", card = Just c.name, targets = [], text = "Play " ++ c.name ++ " (Stadium, once per turn)", certainty = Certain })

        -- Abilities are card text: listed with their text, never judged. Those of Pokémon in play, and of Pokémon in the
        -- hand (some can be used from the hand).
        abilities =
            let
                from place ( card, f ) =
                    f.abilities
                        |> List.map
                            (\a ->
                                { kind = "ability"
                                , card = Just a.name
                                , targets = []
                                , text = "Ability " ++ a.name ++ " of " ++ card.name ++ " (" ++ place ++ "): " ++ a.text
                                , certainty = CheckCardText
                                }
                            )

                inPlay =
                    pokemon |> List.filterMap (\( ref, p ) -> factsOf p.card |> Maybe.map (\f -> from ref ( p.card, f ))) |> List.concat

                inHand =
                    hand |> List.filterMap (\c -> factsOf c |> Maybe.andThen (\f -> if f.category == "pokemon" then Just (from "in hand" ( c, f )) else Nothing)) |> List.concat
            in
            inPlay ++ inHand

        pass =
            [ { kind = "pass", card = Nothing, targets = [], text = "End the turn", certainty = Certain } ]
    in
    { options =
        List.concat [ attach, benchOptions, evolve, retreat, attack, playItems, playSupporters, playTools, playStadiums, abilities, effects, pass ]
    , notes = notes
    }


hasAny : List String -> List String -> Bool
hasAny wanted have =
    List.any (\w -> List.member w have) wanted


{-| The type of a basic Energy card: "Basic Fire Energy" and "Fire Energy" are Fire. -}
energyType : String -> String
energyType name =
    let
        lower =
            String.trim name
                |> (\n -> if String.startsWith "Basic " n then String.dropLeft 6 n else n)
                |> (\n -> if String.endsWith " Energy" n then String.dropRight 7 n else n)
    in
    canonicalType lower


{-| The card API names the same type differently on attack costs and on Energy cards ("Dark" and "Darkness"). -}
canonicalType : String -> String
canonicalType name =
    case String.toLower name of
        "dark" ->
            "Darkness"

        "darkness" ->
            "Darkness"

        "steel" ->
            "Metal"

        "electric" ->
            "Lightning"

        _ ->
            name


{-| Whether the attached cards can pay a cost (a list of types, "Colorless" paying with any Energy).
`Certain` when the basic Energy alone pays it, `CheckCardText` when it would take a Special Energy
providing more than itself, `Nothing` when even that is not enough. -}
canPay : (Position.Card -> Maybe Facts) -> List Position.Card -> List String -> Maybe Certainty
canPay factsOf attached rawCost =
    let
        cost =
            List.map canonicalType rawCost

        energies =
            attached |> List.filterMap (\c -> factsOf c |> Maybe.andThen (\f -> if f.category == "energy" then Just ( c, f ) else Nothing))

        basics =
            energies |> List.filter (\( _, f ) -> List.member "Basic Energy" f.subtypes) |> List.map (\( c, _ ) -> energyType c.name)

        specials =
            List.length energies - List.length basics

        have type_ =
            List.length (List.filter (\t -> t == type_) basics)

        need type_ =
            List.length (List.filter (\t -> t == type_) cost)

        typed =
            cost |> List.filter (\t -> t /= "Colorless") |> unique

        deficit =
            typed |> List.map (\t -> max 0 (need t - have t)) |> List.sum

        spare =
            List.length basics - (typed |> List.map (\t -> min (need t) (have t)) |> List.sum)

        remaining =
            deficit + max 0 (need "Colorless" - spare)
    in
    if remaining == 0 then
        Just Certain

    else if specials > 0 && remaining <= 2 * specials then
        Just CheckCardText

    else
        Nothing


unique : List String -> List String
unique items =
    List.foldl (\i acc -> if List.member i acc then acc else acc ++ [ i ]) [] items



-- WHAT WAS PLAYED


{-| Whether the played move is one of the options (by card, and Pokémon where there is one). -}
isListed : List Option -> Played -> Bool
isListed options played =
    options
        |> List.any
            (\o ->
                o.kind == played.kind
                    && (played.card == Nothing || o.card == played.card)
                    && (case played.target of
                            Just name ->
                                List.any (\t -> t.name == name) o.targets

                            Nothing ->
                                True
                       )
            )



-- JSON


encodeOption : Option -> Value
encodeOption o =
    Encode.object
        (List.filterMap identity
            [ Just ( "kind", Encode.string o.kind )
            , Just ( "text", Encode.string o.text )
            , Maybe.map (\c -> ( "card", Encode.string c )) o.card
            , if List.isEmpty o.targets then
                Nothing

              else
                Just ( "to", Encode.list (\t -> Encode.string (t.ref ++ " (" ++ t.name ++ ")")) o.targets )
            , Just
                ( "certainty"
                , Encode.string
                    (case o.certainty of
                        Certain ->
                            "certain"

                        CheckCardText ->
                            "check-card-text"
                    )
                )
            ]
        )


encodePlayed : Played -> Value
encodePlayed p =
    Encode.object
        (List.filterMap identity
            [ Just ( "kind", Encode.string p.kind )
            , Maybe.map (\c -> ( "card", Encode.string c )) p.card
            , Maybe.map (\t -> ( "target", Encode.string t )) p.target
            ]
        )


{-| One line for a list of options: the kinds in order, each with its cards (and a `?` on those that need the card text checked).
`pass` is left out; it is always there. -}
summary : List Option -> String
summary options =
    let
        label o =
            Maybe.withDefault o.kind o.card
                ++ (if o.certainty == CheckCardText then
                        "?"

                    else
                        ""
                   )

        kinds =
            List.foldl
                (\o acc ->
                    if o.kind == "pass" || List.member o.kind acc then
                        acc

                    else
                        acc ++ [ o.kind ]
                )
                []
                options

        part kind =
            let
                labels =
                    options |> List.filter (\o -> o.kind == kind) |> List.map label |> List.foldl (\l acc -> if List.member l acc then acc else acc ++ [ l ]) []
            in
            kind
                ++ (if List.length labels > 6 then
                        " (" ++ String.fromInt (List.length labels) ++ ")"

                    else
                        " " ++ String.join ", " labels
                   )
    in
    String.join "; " (List.map part kinds)
