module Enrich exposing
    ( Context
    , enrichGroup
    , groupSection
    , preEvolutionsIn
    , isDeckAttachAbilityGroup
    , stadiumAfter
    , unresolvedTargets
    , deckTopAfter
    , isDiscardShuffleGroup
    , isPokemonAbilityGroup
    , pokemonAbilityPlayedCardId
    )

{-| Turns what the log says into explicit card movements.

The raw log rarely states where a card came from or went to (hand? deck?
discard? bench?). This module is the ONE place that works that out and records
it as `Move`s on each `ActionGroup`; the state trackers (hand, piles, discard)
only apply moves and contain no card- or action-specific guesses.

Everything that needs to know how a specific card or ability works lives in
CardKnowledge.elm (one table entry per card). Where a log line states a zone explicitly, that
should win over any guess here.

-}

import Dict exposing (Dict)
import CardKnowledge
import Instances exposing (InstanceId, InstanceState, activeOf, benchOf)
import Replay exposing (ReplayLine)
import Action
    exposing
        ( Action(..)
        , ActionGroup
        , BulletAction
        , CardRef
        , DetailAction
        , Effect(..)
        , Move
        , Position(..)
        , Zone(..)
        )



-- CONTEXT


{-| What Enrich needs to know about the game so far. Supplied by the driver,
which tracks the hand and discard pile as it goes. -}
type alias Context =
    { players : Replay.Players
    , instances : InstanceState
    , attachmentCount : InstanceId -> String -> Int
    , isSetup : Bool
    , handHas : String -> String -> Bool
    , handSize : String -> Int
    , handIdByName : String -> String -> Maybe String
    , discardHas : String -> String -> Bool
    , isPreEvo : String -> Bool
    , stadiumName : Maybe String
    , deckTop : String -> Maybe String
    }


{-| The card (id) the player just put on top of their deck, as far as the log
shows, after this group. Any draw, shuffle or discard from the deck forgets it.
Lets "discarded X" be recognised as that top card leaving the deck, not a copy
of X from the hand. -}
deckTopAfter : Dict String String -> ActionGroup -> Dict String String
deckTopAfter before group =
    List.foldl
        (\action tops ->
            case action of
                PutOnTop { player, card } ->
                    Dict.insert player card.id tops

                DrewCount { player } ->
                    Dict.remove player tops

                DrewCard { player } ->
                    Dict.remove player tops

                Drew { player } ->
                    Dict.remove player tops

                ShuffledDeck { player } ->
                    Dict.remove player tops

                ShuffledInto { player } ->
                    Dict.remove player tops

                DiscardedCard { player } ->
                    Dict.remove player tops

                _ ->
                    tops
        )
        before
        (group.action :: List.map .action group.details)


{-| The name of the Stadium in play after this group, given the one before. -}
stadiumAfter : Maybe String -> ActionGroup -> Maybe String
stadiumAfter before group =
    List.foldl
        (\m current ->
            if m.to == ZStadium then
                List.head m.cards |> Maybe.map .name |> orElse current

            else if m.from == ZStadium && (List.head m.cards |> Maybe.map .name) == current then
                Nothing

            else
                current
        )
        before
        group.moves


{-| How many Pokémon with this card's id the player has in play. -}
copiesInPlay : Context -> String -> String -> Int
copiesInPlay ctx player cardId =
    List.length (List.filterMap identity [ activeOf ctx.instances player cardId ])
        + List.length (benchOf ctx.instances player cardId)


{-| Log lines of an enriched group that name a Pokémon we could not find in play:
the action needed a target (an attach, a hit, a knock out, an evolution...) and
no Pokémon of that name was on the board. Either the log or our picture of the
board is wrong by that point, so this is where to start looking. -}
unresolvedTargets : ActionGroup -> List String
unresolvedTargets group =
    let
        missing ref =
            ref.instance == Nothing

        lineProblem action =
            case action of
                Attached { target } ->
                    missing target

                KnockedOut { pokemon } ->
                    missing pokemon

                TookDamage { pokemon } ->
                    missing pokemon

                PoisonCheckupDamage { pokemon } ->
                    missing pokemon

                HealedDamage { pokemon } ->
                    missing pokemon

                PlacedDamageCounters { pokemon } ->
                    missing pokemon

                MovedDamageCounters { from, to } ->
                    missing from || missing to

                UsedAttack { target } ->
                    case target of
                        Just t ->
                            missing t.defender

                        Nothing ->
                            False

                Evolved { instance } ->
                    instance == Nothing

                Retreated { instance } ->
                    instance == Nothing

                Switched { fromInstance } ->
                    fromInstance == Nothing

                ConditionApplied { pokemon } ->
                    missing pokemon

                ConditionRemoved { pokemon } ->
                    missing pokemon

                _ ->
                    False
    in
    (if lineProblem group.action then
        [ group.raw ]

     else
        []
    )
        ++ (group.details
                |> List.filter (\d -> lineProblem d.action)
                |> List.map .raw
           )


{-| The Pokémon a group's lines (top action and details) concern that carry no
card move of their own (damage, healing, conditions, switching), for the debug
view's hover. -}
pokemonTargets : Context -> ActionGroup -> List Action.PokemonTarget
pokemonTargets ctx group =
    group.action
        :: List.map .action group.details
        |> List.indexedMap
            (\line action ->
                (maybeToList (moveTargetOf ctx action) ++ actionTargets ctx action)
                    |> List.map (\t -> { t | line = line })
            )
        |> List.concat


actionTargets : Context -> Action -> List Action.PokemonTarget
actionTargets ctx action =
    let
        entry player card label i =
            { player = player, instance = i, card = card, label = label, copies = copiesInPlay ctx player card.id, line = 0 }

        at label ref =
            ref.instance
                |> Maybe.map (\i -> [ entry ref.player ref.card label i ])
                |> Maybe.withDefault []

        byInstance player card label instance =
            instance
                |> Maybe.map (\i -> [ entry player card label i ])
                |> Maybe.withDefault []
    in
    case action of
        UsedAttack info ->
            case info.target of
                Just t ->
                    at ("attack target (" ++ String.fromInt t.damage ++ ")") t.defender

                Nothing ->
                    []

        TookDamage { pokemon, amount } ->
            at ("took " ++ String.fromInt amount ++ " damage") pokemon

        PoisonCheckupDamage { pokemon, counters } ->
            at ("poison, " ++ String.fromInt counters ++ " counters") pokemon

        HealedDamage { pokemon, amount } ->
            at ("healed " ++ String.fromInt amount) pokemon

        PlacedDamageCounters { pokemon, count } ->
            at ("placed " ++ String.fromInt count ++ " damage counters") pokemon

        MovedDamageCounters { count, from, to } ->
            at ("counters moved from (" ++ String.fromInt count ++ ")") from
                ++ at ("counters moved to (" ++ String.fromInt count ++ ")") to

        ConditionApplied { pokemon, condition } ->
            at ("now " ++ condition) pokemon

        ConditionRemoved { pokemon, condition } ->
            at ("no longer " ++ condition) pokemon

        MovedToActive { pokemon } ->
            at "moved to active" pokemon

        Retreated { player, card, instance } ->
            byInstance player card "retreated" instance

        Switched { player, from, to, fromInstance, toInstance } ->
            byInstance player from "switched in" fromInstance
                ++ byInstance player to "switched out" toInstance

        _ ->
            []


{-| Enrich a group: fix who did what, then work out where cards moved and what
else follows from the rules. The log is never changed after this point. -}
enrichGroup : Context -> ActionGroup -> ActionGroup
enrichGroup ctx raw =
    let
        group =
            raw
                |> correctStadiumActivation ctx
                |> correctGroupPlayers ctx
                |> correctDiscardOwners ctx
                |> resolveTargets ctx
    in
    let
        moves =
            movesForGroup ctx group

        leftPlay =
            moves
                |> List.filter (\m -> (m.from == ZBench || m.from == ZActive) && m.to == ZDeck)
                |> List.filterMap (\m -> m.target |> Maybe.map (\t -> LeftPlay m.player t.instance))
    in
    { group | moves = moves, effects = effectsForGroup ctx group ++ leftPlay, targets = pokemonTargets ctx group }



-- GROUPING


{-| Split a section's lines into action groups, then stitch back together the
lines the log scatters across top-level entries but that describe one event:

  - a prize taken ("X took N Prize cards.") is followed by one top-level "added to hand" line per card
  - a knock out is followed by top-level discard lines for the cards that were
    attached to (or under) the knocked out Pokémon

Always use this, not `Action.groupLines`, so group numbers agree everywhere.
-}
groupSection : List ReplayLine -> List ActionGroup
groupSection lines =
    Action.groupLines lines
        |> List.foldl
            (\g acc ->
                case acc of
                    prev :: rest ->
                        case absorb prev g of
                            Just merged ->
                                merged :: rest

                            Nothing ->
                                g :: acc

                    [] ->
                        [ g ]
            )
            []
        |> List.reverse


{-| If `g` belongs inside `prev`, `prev` with `g` added as a detail. -}
absorb : ActionGroup -> ActionGroup -> Maybe ActionGroup
absorb prev g =
    case ( prev.action, g.action ) of
        ( TookPrize _, CardAddedToHand _ ) ->
            Just { prev | details = prev.details ++ [ { raw = g.raw, action = g.action, bullets = [] } ] }

        ( KnockedOut { pokemon }, CardDiscardedFrom info ) ->
            if sameCard pokemon info.pokemon then
                Just { prev | details = prev.details ++ [ asDetailWithBullets g ] }

            else
                Nothing

        ( KnockedOut { pokemon }, NCardsDiscardedFrom info ) ->
            if sameCard pokemon info.pokemon then
                Just { prev | details = prev.details ++ [ asDetailWithBullets g ] }

            else
                Nothing

        _ ->
            Nothing


sameCard : Action.PokemonRef -> Action.PokemonRef -> Bool
sameCard a b =
    a.player == b.player && a.card.id == b.card.id


{-| A group's own sub-lines (the card list under it) become the bullets of the
detail it turns into. -}
asDetailWithBullets : ActionGroup -> DetailAction
asDetailWithBullets g =
    { raw = g.raw
    , action = g.action
    , bullets = List.map (\d -> { raw = d.raw, action = d.action }) g.details
    }



-- CARD KNOWLEDGE
--
-- Lives in CardKnowledge.elm (one table, one entry per card). These helpers
-- only ask it which rules apply to a group.


has : CardKnowledge.Rule -> ActionGroup -> Bool
has rule group =
    List.member rule (CardKnowledge.rulesOf group)


{-| Cards shuffled into the deck come from the discard pile, not the hand. -}
isDiscardShuffleGroup : ActionGroup -> Bool
isDiscardShuffleGroup =
    has CardKnowledge.ShufflesFromDiscard


{-| Attached energy comes from the deck rather than the hand. -}
isDeckAttachAbilityGroup : ActionGroup -> Bool
isDeckAttachAbilityGroup =
    has CardKnowledge.AttachesFromDeck


{-| Cards moved to the hand come off the board (a Pokémon and its attachments). -}
isBoardReturnGroup : ActionGroup -> Bool
isBoardReturnGroup =
    has CardKnowledge.ReturnsFromBoardToHand


{-| Evolutions come from the deck rather than the hand. -}
isDeckEvolveGroup : ActionGroup -> Bool
isDeckEvolveGroup =
    has CardKnowledge.EvolvesFromDeck


{-| Attached energy is moved from another of the player's Pokémon. -}
isBoardAttachGroup : ActionGroup -> Bool
isBoardAttachGroup =
    has CardKnowledge.AttachesFromBoard


{-| The cards discarded are the opponent's hand, not the player's. -}
isOpponentHandDiscardGroup : ActionGroup -> Bool
isOpponentHandDiscardGroup =
    has CardKnowledge.DiscardsFromOpponentHand


{-| Attached energy comes from the discard pile rather than the hand. -}
isDiscardAttachGroup : ActionGroup -> Bool
isDiscardAttachGroup =
    has CardKnowledge.AttachesFromDiscard



-- STRUCTURAL RULES (no card names)


{-| True when the group is a Pokémon ability (e.g. Dudunsparce "Run Away Draw")
where the ability card ID appears in a ShuffledInto CardList. Logged as either
PlayedTrainer or UsedAttack depending on game version; in both cases the card
was on the bench (not in hand) and shuffled cards come from bench/evo-buried
rather than hand.

For PlayedTrainer groups we additionally require that the draw comes BEFORE
the shuffle in the details list. Pokémon abilities draw first then shuffle the
Pokémon back (Dudunsparce: "drew 3, shuffled Dudunsparce+Dunsparce"). Trainer
cards like Lillie's Determination do the opposite (shuffle hand first, then
draw), so they are never mistaken for abilities even when a second copy of the
trainer happens to appear in the ShuffledInto CardList.

-}
isPokemonAbilityGroup : ActionGroup -> Bool
isPokemonAbilityGroup group =
    case pokemonAbilityPlayedCardId group of
        Nothing ->
            False

        Just cardId ->
            let
                hasMatchingShuffleBack =
                    List.any
                        (\d ->
                            case d.action of
                                ShuffledInto info ->
                                    info.card
                                        == Nothing
                                        && List.any
                                            (\b ->
                                                case b.action of
                                                    CardList cards ->
                                                        List.any (\c -> c.id == cardId) cards

                                                    _ ->
                                                        False
                                            )
                                            d.bullets

                                _ ->
                                    False
                        )
                        group.details

                orderIsAbility =
                    case group.action of
                        PlayedTrainer _ ->
                            let
                                indexed =
                                    List.indexedMap Tuple.pair group.details

                                firstIndexWhere pred =
                                    indexed
                                        |> List.filterMap
                                            (\( i, d ) ->
                                                if pred d.action then
                                                    Just i

                                                else
                                                    Nothing
                                            )
                                        |> List.head

                                firstDrewIndex =
                                    firstIndexWhere
                                        (\a ->
                                            case a of
                                                DrewCount _ ->
                                                    True

                                                _ ->
                                                    False
                                        )

                                firstShuffleIndex =
                                    firstIndexWhere
                                        (\a ->
                                            case a of
                                                ShuffledInto _ ->
                                                    True

                                                _ ->
                                                    False
                                        )
                            in
                            case ( firstDrewIndex, firstShuffleIndex ) of
                                ( Just di, Just si ) ->
                                    di < si

                                _ ->
                                    True

                        _ ->
                            True
            in
            hasMatchingShuffleBack && orderIsAbility


{-| The card ID of the ability Pokémon for PlayedTrainer or UsedAttack top
actions, Nothing otherwise. -}
pokemonAbilityPlayedCardId : ActionGroup -> Maybe String
pokemonAbilityPlayedCardId group =
    case group.action of
        PlayedTrainer { card } ->
            Just card.id

        UsedAttack { attacker } ->
            Just attacker.card.id

        _ ->
            Nothing



-- MOVES


type alias Flags =
    { ability : Bool
    , discardShuffle : Bool
    , discardAttach : Bool
    , opponentDiscard : Maybe String
    , boardAttach : Bool
    , deckEvolve : Bool
    , boardReturn : Bool
    , deckAttachPlayers : List String
    , isStadium : Bool
    , fromPrizes : Bool
    , abilityCardId : Maybe String
    , attacker : Maybe InstanceId
    }


movesForGroup : Context -> ActionGroup -> List Move
movesForGroup ctx group =
    let
        ability =
            isPokemonAbilityGroup group

        -- Attached items come from the deck when the group is a named
        -- deck-attach ability, or (structurally) contains a ShuffledDeck detail
        -- (a deck-search trainer).
        deckAttachPlayers =
            if isDeckAttachAbilityGroup group then
                group.details
                    |> List.filterMap
                        (\d ->
                            case d.action of
                                Attached { player } ->
                                    Just player

                                _ ->
                                    Nothing
                        )

            else
                group.details
                    |> List.filterMap
                        (\d ->
                            case d.action of
                                ShuffledDeck { player } ->
                                    Just player

                                _ ->
                                    Nothing
                        )

        flags =
            { ability = ability
            , discardShuffle = isDiscardShuffleGroup group
            , discardAttach = isDiscardAttachGroup group
            , boardAttach = isBoardAttachGroup group
            , deckEvolve = isDeckEvolveGroup group
            , boardReturn = isBoardReturnGroup group
            , opponentDiscard =
                if isOpponentHandDiscardGroup group then
                    topPlayer group |> Maybe.map (otherPlayerName ctx)

                else
                    Nothing
            , deckAttachPlayers = deckAttachPlayers
            , isStadium =
                case group.action of
                    PlayedStadium _ ->
                        True

                    _ ->
                        False
            , fromPrizes =
                case group.action of
                    TookPrize _ ->
                        True

                    _ ->
                        False
            , attacker = attackerInstance group
            , abilityCardId =
                if ability then
                    pokemonAbilityPlayedCardId group

                else
                    Nothing
            }

        -- In an ability group the "played" card is on the bench, not a trainer
        -- being played, so the top action moves nothing.
        topMoves =
            if ability then
                []

            else
                case group.action of
                    OpeningDraw _ ->
                        actionMoves ctx flags True (allBulletCards group) group.action

                    TookPrize { player, count } ->
                        let
                            listed =
                                group.details
                                    |> List.filter
                                        (\d ->
                                            case d.action of
                                                CardAddedToHand _ ->
                                                    True

                                                _ ->
                                                    False
                                        )
                                    |> List.length
                        in
                        -- Each prize taken is followed by its own "added to hand"
                        -- line which moves it; only account for any not listed.
                        if count > listed then
                            [ mkMove player [] (count - listed) ZPrizes ZUnknown False ]

                        else
                            []

                    _ ->
                        actionMoves ctx flags True [] group.action

        detailMoves detail =
            actionMoves ctx flags False (detailCards detail) detail.action
    in
    topMoves ++ List.concatMap detailMoves group.details


mkMove : String -> List CardRef -> Int -> Zone -> Zone -> Bool -> Move
mkMove player cards count from to inferred =
    { player = player, cards = cards, count = count, from = from, to = to, inferred = inferred, target = Nothing }


{-| Split out the first element matching `pred`, returning it and the rest. -}
splitFirst : (a -> Bool) -> List a -> ( Maybe a, List a )
splitFirst pred list =
    case list of
        [] ->
            ( Nothing, [] )

        x :: xs ->
            if pred x then
                ( Just x, xs )

            else
                let
                    ( found, rest ) =
                        splitFirst pred xs
                in
                ( found, x :: rest )


{-| A discarded card comes from underneath a Pokémon if it is one that other
Pokémon have evolved from, otherwise from the Pokémon or its attachments. -}
boardOrBuried : Context -> Action.PokemonRef -> CardRef -> Zone
boardOrBuried ctx pokemon card =
    if ctx.isPreEvo card.id then
        ZBuried

    else
        refZone ctx pokemon


{-| Zone of a Pokémon the log names by position. -}
positionZone : Position -> Zone
positionZone position =
    case position of
        ActiveSpot ->
            ZActive

        BenchSpot ->
            ZBench

        StadiumSpot ->
            ZStadium


{-| Where a Pokémon currently is: the Active Spot or the Bench. Uses the
resolved instance when there is one, else the card id. -}
refZone : Context -> Action.PokemonRef -> Zone
refZone ctx ref =
    let
        activeInstance =
            activeOf ctx.instances ref.player ref.card.id
    in
    case ( ref.instance, activeInstance ) of
        ( Just i, Just a ) ->
            if i == a then
                ZActive

            else
                ZBench

        ( Just _, Nothing ) ->
            ZBench

        ( Nothing, Just _ ) ->
            ZActive

        ( Nothing, Nothing ) ->
            ZBench


maybeToList : Maybe a -> List a
maybeToList m =
    case m of
        Just x ->
            [ x ]

        Nothing ->
            []


{-| The moves one action implies. `isTop` is True for a group's top action,
False for a detail; `bullets` are the cards listed under that line. -}
actionMoves : Context -> Flags -> Bool -> List CardRef -> Action -> List Move
actionMoves ctx flags isTop bullets action =
    actionMovesBase ctx flags isTop bullets action
        |> List.map (\m -> { m | target = orElse (moveTargetOf ctx action) m.target })
        |> List.map (nameToHandCards ctx)


{-| Some log lines name a card without its id ("played Academy at Night."; the
parser then uses the name as the id).
When it leaves the hand, take the id from the matching card the player is known
to hold. -}
nameToHandCards : Context -> Move -> Move
nameToHandCards ctx move =
    if move.from /= ZHand then
        move

    else
        { move
            | cards =
                List.map
                    (\c ->
                        if c.id == c.name then
                            ctx.handIdByName move.player c.name
                                |> Maybe.map (\i -> { c | id = i })
                                |> Maybe.withDefault c

                        else
                            c
                    )
                    move.cards
        }


movedToHandMoves : Context -> String -> Maybe CardRef -> Maybe Int -> List CardRef -> List Move
movedToHandMoves ctx player card count bullets =
    case card of
        Just c ->
            if ctx.discardHas player c.id then
                [ mkMove player [ c ] 1 ZDiscard ZHand True ]

            else
                -- Not in the discard pile: a Pokémon bounced off the board.
                [ mkMove player [ c ] 1 (refZone ctx { player = player, card = c, instance = Nothing }) ZHand True ]

        Nothing ->
            [ mkMove player bullets (Maybe.withDefault 1 count) ZDiscard ZHand True ]


{-| Where a card moved off the board to the hand came from. -}
type Returned
    = ReturnedBuried CardRef
    | ReturnedPokemon InstanceId CardRef
    | ReturnedAttached InstanceId CardRef
    | ReturnedUnknown CardRef


{-| Classify cards that left the board for the hand: a buried pre-evolution, a
Pokémon in play, or a card attached to a Pokémon. -}
classifyReturned : Context -> String -> List CardRef -> List Returned
classifyReturned ctx player cards =
    let
        inPlay card =
            activeOf ctx.instances player card.id |> orElse (List.head (benchOf ctx.instances player card.id))

        holder card =
            instancesOf ctx.instances player
                |> List.filter (\iid -> ctx.attachmentCount iid card.id > 0)
                |> List.head

        one card =
            if ctx.isPreEvo card.id then
                ReturnedBuried card

            else
                case inPlay card of
                    Just iid ->
                        ReturnedPokemon iid card

                    Nothing ->
                        case holder card of
                            Just iid ->
                                ReturnedAttached iid card

                            Nothing ->
                                ReturnedUnknown card
    in
    List.map one cards


returnedMoves : Context -> String -> List CardRef -> List Move
returnedMoves ctx player cards =
    classifyReturned ctx player cards
        |> List.map
            (\r ->
                case r of
                    ReturnedBuried c ->
                        mkMove player [ c ] 1 ZBuried ZHand True

                    ReturnedPokemon iid c ->
                        mkMove player [ c ] 1 (instanceZone ctx player iid) ZHand True

                    ReturnedAttached iid c ->
                        mkMove player [ c ] 1 (instanceZone ctx player iid) ZHand True

                    ReturnedUnknown c ->
                        mkMove player [ c ] 1 ZUnknown ZHand True
            )


{-| Pokémon that left play and cards that left Pokémon when cards were moved
from the board to the hand. -}
returnEffects : Context -> ActionGroup -> List Effect
returnEffects ctx group =
    if isBoardReturnGroup group then
        group.details
            |> List.concatMap
                (\d ->
                    case d.action of
                        MovedToHand { player, card } ->
                            classifyReturned ctx player (maybeToList card ++ listedCards d)
                                |> List.filterMap
                                    (\r ->
                                        case r of
                                            ReturnedPokemon iid _ ->
                                                Just (LeftPlay player iid)

                                            ReturnedAttached iid c ->
                                                Just (CardDetached iid c)

                                            _ ->
                                                Nothing
                                    )

                        _ ->
                            []
                )

    else
        []


{-| A Pokémon shuffling itself into its owner's deck with an ability leaves play,
from the Active Spot or the Bench (the ability user: the Active Pokémon if it is
this card, otherwise the first benched copy; a guess when there are several). -}
selfShuffle : Context -> String -> CardRef -> Move
selfShuffle ctx player card =
    let
        user =
            activeOf ctx.instances player card.id
                |> orElse (List.head (benchOf ctx.instances player card.id))

        move =
            mkMove player [ card ] 1 (user |> Maybe.map (instanceZone ctx player) |> Maybe.withDefault ZBench) ZDeck True
    in
    { move
        | target =
            user
                |> Maybe.map (\i -> { player = player, instance = i, card = card, label = "", copies = copiesInPlay ctx player card.id, line = 0 })
    }


{-| The Pokémon a card move belongs to (the one receiving an attachment, evolving,
being discarded from, knocked out, or entering play). -}
moveTargetOf : Context -> Action -> Maybe Action.PokemonTarget
moveTargetOf ctx action =
    case action of
        Attached a ->
            pokemonTarget ctx a.target

        Evolved { player, from, to, instance } ->
            instance |> Maybe.map (\i -> { player = player, instance = i, card = to, label = "", copies = copiesInPlay ctx player from.id, line = 0 })

        CardDiscardedFrom { pokemon } ->
            pokemonTarget ctx pokemon

        NCardsDiscardedFrom { pokemon } ->
            pokemonTarget ctx pokemon

        KnockedOut { pokemon } ->
            pokemonTarget ctx pokemon

        -- A Pokémon entering play gets the next instance id (the first
        -- allocation of its group, which is the usual case).
        PlayedPokemon { player, card } ->
            Just { player = player, instance = ctx.instances.nextId, card = card, label = "", copies = copiesInPlay ctx player card.id + 1, line = 0 }

        DrewCard { player, card, andPlayed } ->
            andPlayed |> Maybe.map (\_ -> { player = player, instance = ctx.instances.nextId, card = card, label = "", copies = copiesInPlay ctx player card.id + 1, line = 0 })

        _ ->
            Nothing


pokemonTarget : Context -> Action.PokemonRef -> Maybe Action.PokemonTarget
pokemonTarget ctx ref =
    ref.instance
        |> Maybe.map
            (\i -> { player = ref.player, instance = i, card = ref.card, label = "", copies = copiesInPlay ctx ref.player ref.card.id, line = 0 })


actionMovesBase : Context -> Flags -> Bool -> List CardRef -> Action -> List Move
actionMovesBase ctx flags isTop bullets action =
    case action of
        OpeningDraw { player, count } ->
            [ mkMove player bullets count ZDeck ZHand False ]

        -- The player shuffles their hand back and silently redraws 7 cards.
        MulliganTaken { player } ->
            [ mkMove player [] (ctx.handSize player) ZHand ZUnknown False
            , mkMove player [] 7 ZUnknown ZHand False
            ]

        Drew { player, card } ->
            [ mkMove player (maybeToList card) 1 ZDeck ZHand False ]

        DrewCount { player, count } ->
            [ mkMove player bullets count ZDeck ZHand False ]

        DrewCard { player, card, andPlayed } ->
            case andPlayed of
                Nothing ->
                    [ mkMove player [ card ] 1 ZDeck ZHand False ]

                Just position ->
                    [ mkMove player [ card ] 1 ZDeck (positionZone position) False ]

        DrewAndPlayed { player, count, position } ->
            [ mkMove player [] count ZDeck (positionZone position) False ]

        CardAddedToHand { card, player } ->
            if flags.fromPrizes && not isTop then
                [ mkMove player (maybeToList card) 1 ZPrizes ZHand False ]

            else
                [ mkMove player (maybeToList card) 1 ZUnknown ZHand True ]

        MovedToHand { player, card, count } ->
            if not isTop && flags.boardReturn then
                returnedMoves ctx player (maybeToList card ++ bullets)

            else
                movedToHandMoves ctx player card count bullets

        PlayedPokemon { player, card, position } ->
            mkMove player [ card ] 1 ZHand (positionZone position) False
                :: -- During setup each player's first Active Spot play also selects
                   -- 6 prize cards from their deck.
                   (if ctx.isSetup && position == ActiveSpot then
                        [ mkMove player [] 6 ZDeck ZPrizes False ]

                    else
                        []
                   )

        PlayedStadium { player, card } ->
            if isTop then
                [ mkMove player [ card ] 1 ZHand ZStadium False ]

            else
                []

        PlayedTrainer { player, card } ->
            -- "played Academy at Night." with no card id, naming the Stadium
            -- already in play, is that Stadium's own effect being used, not a
            -- card leaving the hand.
            if isTop && card.id == card.name && ctx.stadiumName == Just card.name then
                []

            else
                [ mkMove player [ card ] 1 ZHand ZDiscard False ]

        Attached { player, item, position, target } ->
            if not isTop && flags.boardAttach then
                -- Moved from another of the player's Pokémon holding this card.
                [ mkMove player [ item ] 1 (attachHolderZone ctx player item target.instance) (positionZone position) True ]

            else if not isTop && flags.discardAttach then
                [ mkMove player [ item ] 1 ZDiscard (positionZone position) True ]

            else if not isTop && List.member player flags.deckAttachPlayers then
                [ mkMove player [ item ] 1 ZDeck (positionZone position) True ]

            else
                [ mkMove player [ item ] 1 ZHand (positionZone position) False ]

        -- The evolved Pokémon comes from the hand; the card it evolved from goes
        -- underneath it, still in play but buried.
        Evolved { player, from, to, position } ->
            [ if not isTop && flags.deckEvolve then
                mkMove player [ to ] 1 ZDeck (positionZone position) True

              else
                mkMove player [ to ] 1 ZHand (positionZone position) False
            , mkMove player [ from ] 1 (positionZone position) ZBuried False
            ]

        Discarded { player, count } ->
            [ mkMove (Maybe.withDefault player flags.opponentDiscard) bullets count ZHand ZDiscard False ]

        DiscardedCard { player, card } ->
            if isTop then
                [ mkMove player [ card ] 1 ZHand ZDiscard False ]

            else if flags.isStadium || ctx.stadiumName == Just card.name then
                -- A displaced stadium, or the Stadium in play being discarded by an
                -- effect: it leaves the stadium zone, not the hand.
                [ mkMove player [ card ] 1 ZStadium ZDiscard False ]

            else if ctx.deckTop player == Just card.id then
                -- The card just put on top of the deck (e.g. Seek Inspiration
                -- discards the top card): it leaves the deck, not a copy in hand.
                [ mkMove player [ card ] 1 ZDeck ZDiscard False ]

            else if ctx.handHas player card.id then
                [ mkMove player [ card ] 1 ZHand ZDiscard False ]

            else
                -- Not in the (tracked) hand, so it came off the deck.
                [ mkMove player [ card ] 1 ZDeck ZDiscard True ]

        ShuffledInto { player, card, count } ->
            let
                cards =
                    case card of
                        Just c ->
                            [ c ]

                        Nothing ->
                            bullets

                n =
                    case card of
                        Just _ ->
                            1

                        Nothing ->
                            Maybe.withDefault 1 count
            in
            if flags.ability then
                -- The Pokémon using the ability leaves the BENCH; whatever else is
                -- listed (its buried pre-evolutions) was never on the bench.
                case flags.abilityCardId of
                    Just abilityId ->
                        let
                            ( self, rest ) =
                                splitFirst (\c -> c.id == abilityId) cards
                        in
                        let
                            ( buried, other ) =
                                List.partition (\c -> ctx.isPreEvo c.id) rest

                            remaining =
                                n - List.length (maybeToList self)
                        in
                        List.filterMap identity
                            [ Maybe.map (\c -> selfShuffle ctx player c) self
                            , if List.isEmpty buried then
                                Nothing

                              else
                                Just (mkMove player buried (List.length buried) ZBuried ZDeck True)
                            , if remaining - List.length buried > 0 then
                                Just (mkMove player other (remaining - List.length buried) ZBench ZDeck True)

                              else
                                Nothing
                            ]

                    Nothing ->
                        [ mkMove player cards n ZUnknown ZDeck True ]

            else if flags.discardShuffle then
                [ mkMove player cards n ZDiscard ZDeck True ]

            else if card == Nothing && not (List.isEmpty (attachedShuffle ctx flags.attacker player cards)) then
                -- Energy (or tools) the player doesn't hold in hand but has
                -- attached to a Pokémon: an effect shuffled them off it.
                let
                    zone =
                        attachedShuffle ctx flags.attacker player cards
                            |> List.head
                            |> Maybe.map (\( iid, _ ) -> instanceZone ctx player iid)
                            |> Maybe.withDefault ZActive
                in
                [ mkMove player cards n zone ZDeck True ]

            else
                [ mkMove player cards n ZHand ZDeck False ]

        PutOnTop { player, card } ->
            [ mkMove player [ card ] 1 ZHand ZDeck False ]

        PutOnBottom { player, card, count } ->
            case card of
                Just c ->
                    [ mkMove player [ c ] 1 ZHand ZDeck False ]

                Nothing ->
                    [ mkMove player [] (Maybe.withDefault 1 count) ZHand ZDeck False ]

        MovedToDiscard { owner, count } ->
            if isTop then
                [ mkMove owner [] count ZUnknown ZDiscard True ]

            else
                [ mkMove owner bullets count ZHand ZDiscard False ]

        CardDiscardedFrom { card, pokemon } ->
            [ mkMove pokemon.player [ card ] 1 (boardOrBuried ctx pokemon card) ZDiscard False ]

        NCardsDiscardedFrom { pokemon, count } ->
            let
                ( buried, other ) =
                    List.partition (\c -> ctx.isPreEvo c.id) bullets
            in
            List.filterMap identity
                [ if List.isEmpty buried then
                    Nothing

                  else
                    Just (mkMove pokemon.player buried (List.length buried) ZBuried ZDiscard False)
                , if count - List.length buried > 0 || List.isEmpty bullets then
                    Just (mkMove pokemon.player other (count - List.length buried) (refZone ctx pokemon) ZDiscard False)

                  else
                    Nothing
                ]

        KnockedOut { pokemon } ->
            [ mkMove pokemon.player [ pokemon.card ] 1 (refZone ctx pokemon) ZDiscard False ]

        _ ->
            []



-- PRE-EVOLUTIONS


{-| Ids of the cards that were evolved from in this group (they go underneath
the evolved Pokémon, so a later discard of one is a buried card). -}
preEvolutionsIn : ActionGroup -> List String
preEvolutionsIn group =
    (group.action :: List.map .action group.details)
        |> List.filterMap
            (\action ->
                case action of
                    Evolved { from } ->
                        Just from.id

                    _ ->
                        Nothing
            )



-- TARGETS
--
-- A line like "Metang took 60 damage" names a card, not a Pokémon: with two Metang
-- in play the log doesn't say which. Everything that targets a Pokémon is
-- resolved HERE to a concrete instance, written into the action's `instance`
-- field, so the trackers never have to pick. A value that is already set (e.g. by
-- a user's choice) is kept.


onBench : Context -> String -> String -> Bool
onBench ctx player cardId =
    not (List.isEmpty (benchOf ctx.instances player cardId))


isActive : Context -> String -> String -> Bool
isActive ctx player cardId =
    activeOf ctx.instances player cardId /= Nothing


orElse : Maybe a -> Maybe a -> Maybe a
orElse fallback primary =
    case primary of
        Just _ ->
            primary

        Nothing ->
            fallback


{-| Keep an instance that is already set, otherwise use the resolved one. -}
fill : Maybe InstanceId -> Maybe InstanceId -> Maybe InstanceId
fill resolved existing =
    orElse resolved existing


type alias Env =
    { pre : InstanceState
    , post : InstanceState
    , now : InstanceState
    , holds : InstanceId -> String -> Bool
    , players : Replay.Players
    , knockedOut : Maybe ( String, String, InstanceId )
    }


resolveTargets : Context -> ActionGroup -> ActionGroup
resolveTargets ctx group =
    let
        -- Pass 1 finds where everyone ends up after the group. The Pokémon-moving
        -- actions (evolve, retreat, switch, promote, knock out) only look at the
        -- state as it is at that point in the group, so they resolve correctly
        -- with no knowledge of the end state. Pass 2 resolves everything else
        -- (damage, conditions...) against that end state.
        ( _, post ) =
            resolveWith ctx ctx.instances group
    in
    resolveWith ctx post group |> Tuple.first


{-| Resolve every target in a group, stepping through its lines in order.
`post` is the board after the whole group. Returns the resolved group and the
board after applying it. -}
resolveWith : Context -> InstanceState -> ActionGroup -> ( ActionGroup, InstanceState )
resolveWith ctx post group =
    let
        pre =
            ctx.instances

        topEnv =
            { pre = pre, post = post, now = pre, holds = \iid cardId -> ctx.attachmentCount iid cardId > 0, players = ctx.players, knockedOut = Nothing }

        topAction =
            resolveAction topEnv True 0 group.action

        afterTop =
            Instances.applyActionToInstances topAction pre

        -- Discards listed under a knock out belong to the knocked out Pokémon.
        knockedOut =
            case topAction of
                KnockedOut { pokemon } ->
                    pokemon.instance |> Maybe.map (\iid -> ( pokemon.player, pokemon.card.id, iid ))

                _ ->
                    Nothing

        ( details, finalNow, _ ) =
            List.foldl
                (\detail ( acc, now, counts ) ->
                    let
                        key =
                            ordinalKey detail.action

                        n =
                            key |> Maybe.andThen (\k -> Dict.get k counts) |> Maybe.withDefault 0

                        resolved =
                            { detail | action = resolveAction { topEnv | now = now, knockedOut = knockedOut } False n detail.action }

                        nextNow =
                            List.foldl
                                (\bullet st -> Instances.applyActionToInstances bullet.action st)
                                (Instances.applyDetailToInstances resolved now)
                                resolved.bullets

                        nextCounts =
                            case key of
                                Just k ->
                                    Dict.insert k (n + 1) counts

                                Nothing ->
                                    counts
                    in
                    ( acc ++ [ resolved ], nextNow, nextCounts )
                )
                ( [], afterTop, Dict.empty )
                group.details
    in
    ( { group | action = topAction, details = details }, finalNow )


{-| Repeated lines about the same card in one group address successive copies
(the nth line, the nth copy). With fewer copies than lines (one Pokémon hit
twice, as with Psychic Embrace's self-damage) the extra lines hit the last copy
rather than nothing. -}
nthOrLast :
    (String -> String -> Int -> InstanceState -> Maybe InstanceId)
    -> InstanceState
    -> Action.PokemonRef
    -> Int
    -> Maybe InstanceId
nthOrLast pick state ref n =
    case pick ref.player ref.card.id n state of
        Just iid ->
            Just iid

        Nothing ->
            if n > 0 then
                nthOrLast pick state ref (n - 1)

            else
                Nothing


{-| The Pokémon reference with the player who actually has that card in play: the
named player if they do, otherwise the opponent if they do. -}
ownerOf : Env -> Action.PokemonRef -> Action.PokemonRef
ownerOf env ref =
    let
        playerHas player =
            Instances.firstInstance player ref.card.id env.post /= Nothing

        other =
            if ref.player == env.players.red then
                env.players.blue

            else
                env.players.red
    in
    if playerHas ref.player || not (playerHas other) then
        ref

    else
        { ref | player = other }


knockedOutFor : Env -> Action.PokemonRef -> Maybe InstanceId
knockedOutFor env pokemon =
    case env.knockedOut of
        Just ( player, cardId, iid ) ->
            if player == pokemon.player && cardId == pokemon.card.id then
                Just iid

            else
                Nothing

        Nothing ->
            Nothing


{-| Repeated hits on the same card within a group address successive copies. -}
ordinalKey : Action -> Maybe ( String, String )
ordinalKey action =
    case action of
        TookDamage { pokemon } ->
            Just ( pokemon.player, pokemon.card.id )

        PlacedDamageCounters { pokemon } ->
            Just ( pokemon.player, pokemon.card.id )

        _ ->
            Nothing


{-| `n` is how many earlier details in the group hit the same card. -}
resolveAction : Env -> Bool -> Int -> Action -> Action
resolveAction env isTop n action =
    let
        -- The first copy in play (Active, then the bench in order).
        first state ref =
            Instances.firstInstance ref.player ref.card.id state

        set resolved ref =
            { ref | instance = fill resolved ref.instance }
    in
    case action of
        UsedAttack info0 ->
            let
                -- The attacker is the Active Pokémon (an ability can come from the bench).
                info =
                    { info0 | attacker = set (activeOf env.now info0.attacker.player info0.attacker.card.id |> orElse (first env.now info0.attacker)) info0.attacker }
            in
            case info.target of
                Just t ->
                    UsedAttack { info | target = Just { t | defender = set (first env.post t.defender) t.defender } }

                Nothing ->
                    UsedAttack info

        TookDamage { pokemon, amount } ->
            let
                target =
                    if isTop then
                        first env.post pokemon

                    else
                        nthOrLast Instances.nthInstance env.post pokemon n
            in
            TookDamage { pokemon = set target pokemon, amount = amount }

        PoisonCheckupDamage { pokemon, counters } ->
            PoisonCheckupDamage { pokemon = set (first env.post pokemon) pokemon, counters = counters }

        HealedDamage { pokemon, amount } ->
            HealedDamage { pokemon = set (first env.post pokemon) pokemon, amount = amount }

        PlacedDamageCounters info ->
            let
                -- The log writes "A put counters on A's X" even when X is the
                -- opponent's Pokémon; if A has no X in play but the opponent does,
                -- it is theirs.
                pokemon =
                    ownerOf env info.pokemon

                player =
                    info.player

                count =
                    info.count
            in
            PlacedDamageCounters
                { player = player
                , pokemon = set (nthOrLast Instances.nthBenchInstance env.post pokemon n) pokemon
                , count = count
                }

        MovedDamageCounters info ->
            let
                from =
                    ownerOf env info.from

                to =
                    ownerOf env info.to

                player =
                    info.player

                count =
                    info.count
            in
            MovedDamageCounters
                { player = player
                , count = count
                , from = set (first env.post from) from
                , to = set (first env.post to) to
                }

        KnockedOut { pokemon } ->
            KnockedOut { pokemon = set (first env.now pokemon) pokemon }

        ConditionApplied { pokemon, condition } ->
            ConditionApplied { pokemon = set (activeOf env.post pokemon.player pokemon.card.id) pokemon, condition = condition }

        ConditionRemoved { pokemon, condition } ->
            ConditionRemoved { pokemon = set (activeOf env.post pokemon.player pokemon.card.id) pokemon, condition = condition }

        MovedToActive { pokemon } ->
            -- Already active (a preceding switch did it): nothing to promote.
            if activeOf env.now pokemon.player pokemon.card.id /= Nothing then
                action

            else
                MovedToActive { pokemon = set (Instances.benchPromotion env.now pokemon.player pokemon.card.id) pokemon }

        Attached info ->
            let
                target =
                    case info.position of
                        BenchSpot ->
                            Instances.nthBenchInstance info.target.player info.target.card.id 0 env.post

                        _ ->
                            first env.post info.target
            in
            Attached { info | target = set target info.target }

        CardDiscardedFrom { card, pokemon } ->
            -- The knocked out Pokémon if this is part of its knock out, otherwise the
            -- copy that actually holds the card (Active, then the bench in order).
            let
                candidates =
                    List.filterMap identity [ activeOf env.now pokemon.player pokemon.card.id ]
                        ++ benchOf env.now pokemon.player pokemon.card.id

                holder =
                    candidates
                        |> List.filter (\iid -> env.holds iid card.id)
                        |> List.head
                        |> orElse (List.head candidates)
            in
            CardDiscardedFrom { card = card, pokemon = set (knockedOutFor env pokemon |> orElse holder) pokemon }

        NCardsDiscardedFrom { pokemon, count } ->
            -- The knocked out Pokémon if this is part of its knock out, otherwise the
            -- one that was Active.
            NCardsDiscardedFrom
                { pokemon =
                    set
                        (knockedOutFor env pokemon
                            |> orElse (activeOf env.pre pokemon.player pokemon.card.id |> orElse (first env.pre pokemon))
                        )
                        pokemon
                , count = count
                }

        Evolved info ->
            Evolved
                { info
                    | instance =
                        fill
                            (case info.position of
                                BenchSpot ->
                                    List.head (benchOf env.now info.player info.from.id)

                                _ ->
                                    activeOf env.now info.player info.from.id
                            )
                            info.instance
                }

        Retreated info ->
            Retreated { info | instance = fill (activeOf env.now info.player info.card.id) info.instance }

        Switched info ->
            Switched
                { info
                    | fromInstance = fill (List.head (benchOf env.now info.player info.from.id)) info.fromInstance
                    , toInstance =
                        fill
                            (if String.isEmpty info.to.id then
                                Nothing

                             else
                                activeOf env.now info.player info.to.id
                            )
                            info.toInstance
                }

        _ ->
            action



-- EFFECTS


{-| Facts implied by game rules that the log leaves out. Considers the top
action and every detail. -}
effectsForGroup : Context -> ActionGroup -> List Effect
effectsForGroup ctx group =
    List.concatMap effectsOf (group.action :: List.map .action group.details)
        ++ detachments ctx group
        ++ shuffleDetachments ctx group
        ++ boardAttachDetachments ctx group
        ++ returnEffects ctx group


{-| A line like "<card> was discarded from <Pokémon>" says the card left that
Pokémon, but if the instance we resolved doesn't actually hold it (an earlier
attach went to the wrong copy of a same-name Pokémon, which the log can't tell
us), the card must have been on one of the player's other Pokémon in play, so
take it from there. Counts are tracked so listing the same card several times
takes it from as many Pokémon as needed. -}
detachments : Context -> ActionGroup -> List Effect
detachments ctx group =
    let
        discards =
            ( group.action, [] )
                :: List.map (\d -> ( d.action, listedCards d )) group.details

        step ( action, cards ) ( taken, effects ) =
            case action of
                CardDiscardedFrom { card, pokemon } ->
                    detachCards ctx pokemon [ card ] ( taken, effects )

                NCardsDiscardedFrom { pokemon } ->
                    detachCards ctx pokemon cards ( taken, effects )

                _ ->
                    ( taken, effects )
    in
    List.foldl step ( Dict.empty, [] ) discards
        |> Tuple.second
        |> List.reverse


detachCards : Context -> Action.PokemonRef -> List CardRef -> ( Dict ( Int, String ) Int, List Effect ) -> ( Dict ( Int, String ) Int, List Effect )
detachCards ctx pokemon cards state =
    case pokemon.instance of
        Nothing ->
            state

        Just preferred ->
            let
                -- Other copies of the same card first, then the rest of the player's board.
                sameCopies =
                    List.filterMap identity [ activeOf ctx.instances pokemon.player pokemon.card.id ]
                        ++ benchOf ctx.instances pokemon.player pokemon.card.id

                playerInstances =
                    sameCopies ++ List.filter (\iid -> not (List.member iid sameCopies)) (instancesOf ctx.instances pokemon.player)

                available taken iid cardId =
                    ctx.attachmentCount iid cardId - (Dict.get ( iid, cardId ) taken |> Maybe.withDefault 0)

                one card ( taken, effects ) =
                    let
                        holder =
                            if available taken preferred card.id > 0 then
                                Just preferred

                            else
                                playerInstances
                                    |> List.filter (\iid -> available taken iid card.id > 0)
                                    |> List.head
                    in
                    case holder of
                        Just iid ->
                            ( Dict.insert ( iid, card.id ) ((Dict.get ( iid, card.id ) taken |> Maybe.withDefault 0) + 1) taken
                            , CardDetached iid card :: effects
                            )

                        Nothing ->
                            ( taken, effects )
            in
            List.foldl one state cards


{-| The player who played or used the group's top line. -}
topPlayer : ActionGroup -> Maybe String
topPlayer group =
    case group.action of
        PlayedTrainer { player } ->
            Just player

        UsedAttack { attacker } ->
            Just attacker.player

        _ ->
            Nothing


otherPlayerName : Context -> String -> String
otherPlayerName ctx player =
    if player == ctx.players.red then
        ctx.players.blue

    else
        ctx.players.red


{-| The Pokémon that used the group's attack, if the group is an attack. -}
attackerInstance : ActionGroup -> Maybe InstanceId
attackerInstance group =
    case group.action of
        UsedAttack { attacker } ->
            attacker.instance

        _ ->
            Nothing


{-| Where a Pokémon instance is: the Active Spot or the Bench. -}
instanceZone : Context -> String -> InstanceId -> Zone
instanceZone ctx player iid =
    if Instances.activeSlot ctx.instances player |> Maybe.map .instance |> (==) (Just iid) then
        ZActive

    else
        ZBench


{-| When every card in a shuffle is one the player does not hold in hand but
has attached to a Pokémon, the shuffle took them off that Pokémon. Returns which
Pokémon each came from (empty if the rule doesn't apply). -}
attachedShuffle : Context -> Maybe InstanceId -> String -> List CardRef -> List ( InstanceId, CardRef )
attachedShuffle ctx preferred player cards =
    let
        step card ( taken, found ) =
            let
                holder =
                    -- The Pokémon using the effect first, then the rest.
                    (List.filterMap identity [ preferred ]
                        ++ List.filter (\i -> Just i /= preferred) (instancesOf ctx.instances player)
                    )
                        |> List.filter (\iid -> ctx.attachmentCount iid card.id - (Dict.get ( iid, card.id ) taken |> Maybe.withDefault 0) > 0)
                        |> List.head
            in
            case holder of
                Just iid ->
                    ( Dict.insert ( iid, card.id ) ((Dict.get ( iid, card.id ) taken |> Maybe.withDefault 0) + 1) taken
                    , found ++ [ ( iid, card ) ]
                    )

                Nothing ->
                    ( taken, found )

        ( _, result ) =
            List.foldl step ( Dict.empty, [] ) cards
    in
    if not (List.isEmpty cards) && List.length result == List.length cards && not (List.any (\c -> ctx.handHas player c.id) cards) then
        result

    else
        []


{-| The Pokémon (other than the receiving one) that holds this attached card:
where a moved attachment came from. The first holder; with several, which one is
a question for the user to answer. -}
attachHolder : Context -> String -> CardRef -> Maybe InstanceId -> Maybe InstanceId
attachHolder ctx player item receiving =
    instancesOf ctx.instances player
        |> List.filter (\iid -> Just iid /= receiving && ctx.attachmentCount iid item.id > 0)
        |> List.head


attachHolderZone : Context -> String -> CardRef -> Maybe InstanceId -> Zone
attachHolderZone ctx player item receiving =
    attachHolder ctx player item receiving
        |> Maybe.map (instanceZone ctx player)
        |> Maybe.withDefault ZUnknown


{-| Detach effects for attachments moved off one Pokémon onto another. -}
boardAttachDetachments : Context -> ActionGroup -> List Effect
boardAttachDetachments ctx group =
    if isBoardAttachGroup group then
        group.details
            |> List.filterMap
                (\d ->
                    case d.action of
                        Attached { player, item, target } ->
                            attachHolder ctx player item target.instance
                                |> Maybe.map (\iid -> CardDetached iid item)

                        _ ->
                            Nothing
                )

    else
        []


{-| Detach effects for shuffles that took attached cards off a Pokémon. -}
shuffleDetachments : Context -> ActionGroup -> List Effect
shuffleDetachments ctx group =
    if isPokemonAbilityGroup group || isDiscardShuffleGroup group then
        []

    else
        group.details
            |> List.concatMap
                (\d ->
                    case d.action of
                        ShuffledInto { player, card } ->
                            if card == Nothing then
                                attachedShuffle ctx (attackerInstance group) player (listedCards d)
                                    |> List.map (\( iid, c ) -> CardDetached iid c)

                            else
                                []

                        _ ->
                            []
                )


{-| Every instance the player currently has in play. -}
instancesOf : InstanceState -> String -> List InstanceId
instancesOf state player =
    List.sort (Instances.instancesOf state player)


effectsOf : Action -> List Effect
effectsOf action =
    case action of
        Retreated { player, card, instance } ->
            [ LeftActiveSpot { player = player, card = card, instance = instance } ]

        -- "X was switched with Y to become the Active Pokémon": X comes in, Y
        -- (the second card) goes out.
        Switched { player, to, toInstance } ->
            if String.isEmpty to.id then
                []

            else
                [ LeftActiveSpot { player = player, card = to, instance = toInstance } ]

        KnockedOut { pokemon } ->
            [ LeftActiveSpot pokemon ]

        _ ->
            []



-- BULLET HELPERS


{-| The cards listed under a line, including a list of just one card. -}
listedCards : DetailAction -> List CardRef
listedCards detail =
    detail.bullets
        |> List.concatMap (\b -> b.raw |> String.split ", " |> List.filterMap Action.parseCardRef)


bulletCardsOf : List BulletAction -> List CardRef
bulletCardsOf bullets =
    List.concatMap
        (\b ->
            case b.action of
                CardList cards ->
                    cards

                _ ->
                    []
        )
        bullets


detailCards : DetailAction -> List CardRef
detailCards detail =
    case bulletCardsOf detail.bullets of
        [] ->
            -- A single listed card isn't parsed as a card list.
            listedCards detail

        cards ->
            cards


allBulletCards : ActionGroup -> List CardRef
allBulletCards group =
    List.concatMap detailCards group.details


-- PLAYER CORRECTION
--
-- The log sometimes credits a line to the wrong player (the recorder instead of
-- the opponent, or the card's owner instead of the actor). Fixed here, with the
-- raw text rewritten to match.


{-| Fix detail lines where the player is wrongly attributed to the local recorder
(players.red) when no revealed cards exist. Count-only draw/shuffle lines without
a CardList bullet always belong to the opponent (players.blue). This correction is
idempotent: if a future log already has the correct player, nothing changes.
-}
correctDetailPlayer : Replay.Players -> Action.DetailAction -> Action.DetailAction
correctDetailPlayer players detail =
    let
        hasRevealedCards =
            List.any
                (\b ->
                    case b.action of
                        Action.CardList _ ->
                            True

                        _ ->
                            False
                )
                detail.bullets

        -- Lines with revealed cards belong to the local recorder; count-only lines to the opponent.
        correctPlayer =
            if hasRevealedCards then
                players.red

            else
                players.blue

        replacePlayer : String -> String -> String -> String
        replacePlayer from to raw =
            if String.startsWith (from ++ " ") raw then
                to ++ String.dropLeft (String.length from) raw

            else
                raw
    in
    case detail.action of
        Action.DrewCount { player, count } ->
            if player /= correctPlayer then
                { detail
                    | action = Action.DrewCount { player = correctPlayer, count = count }
                    , raw = replacePlayer player correctPlayer detail.raw
                }

            else
                detail

        Action.ShuffledInto { player, card, count } ->
            case card of
                Nothing ->
                    if player /= correctPlayer then
                        { detail
                            | action = Action.ShuffledInto { player = correctPlayer, card = Nothing, count = count }
                            , raw = replacePlayer player correctPlayer detail.raw
                        }

                    else
                        detail

                Just _ ->
                    detail

        Action.PutOnBottom { player, card, count } ->
            case card of
                Nothing ->
                    if player /= correctPlayer then
                        { detail
                            | action = Action.PutOnBottom { player = correctPlayer, card = Nothing, count = count }
                            , raw =
                                detail.raw
                                    |> replacePlayer player correctPlayer
                                    |> String.replace (player ++ "'s") (correctPlayer ++ "'s")
                        }

                    else
                        detail

                Just _ ->
                    detail

        _ ->
            detail


{-| Using the Stadium in play ("played Artazon.") is done by the player who used
it, but some logs credit the draws and plays it causes to the other player.
Whatever the effect does is for whoever used it, so reattribute those lines. -}
correctStadiumActivation : Context -> Action.ActionGroup -> Action.ActionGroup
correctStadiumActivation ctx group =
    case group.action of
        PlayedTrainer { player, card } ->
            if card.id == card.name && ctx.stadiumName == Just card.name then
                { group | details = List.map (reattribute player) group.details }

            else
                group

        _ ->
            group


reattribute : String -> DetailAction -> DetailAction
reattribute user detail =
    let
        swap from =
            if from /= user then
                String.replace (from ++ " ") (user ++ " ") detail.raw

            else
                detail.raw
    in
    case detail.action of
        DrewAndPlayed info ->
            { detail | action = DrewAndPlayed { info | player = user }, raw = swap info.player }

        DrewCard info ->
            { detail | action = DrewCard { info | player = user }, raw = swap info.player }

        DrewCount info ->
            { detail | action = DrewCount { info | player = user }, raw = swap info.player }

        Drew info ->
            { detail | action = Drew { info | player = user }, raw = swap info.player }

        _ ->
            detail


correctGroupPlayers : Context -> Action.ActionGroup -> Action.ActionGroup
correctGroupPlayers ctx group =
    let
        players =
            ctx.players

        shuffleDeckPlayer =
            group.details
                |> List.filterMap
                    (\d ->
                        case d.action of
                            Action.ShuffledDeck { player } ->
                                Just player

                            _ ->
                                Nothing
                    )
                |> List.head

        -- If there is exactly one DrewCount in the group, record its player.
        -- A single-player draw (e.g. Dudunsparce Run Away Draw) means the raw
        -- attribution is trustworthy; a multi-player draw (e.g. Judge) means
        -- both players' actions are logged under the card player's name and
        -- need correctDetailPlayer.
        singleDrewPlayer =
            let
                drewDetails =
                    List.filterMap
                        (\d ->
                            case d.action of
                                Action.DrewCount { player } ->
                                    Just player

                                _ ->
                                    Nothing
                        )
                        group.details
            in
            case drewDetails of
                [ p ] ->
                    Just p

                _ ->
                    Nothing

        -- If the group has exactly one anonymous ShuffledInto detail, its player
        -- is recorded here. A single shuffle is trustworthy as-is (e.g. Energy
        -- Recycler) — only multi-player groups (e.g. Judge) need reattribution.
        singleShuffledIntoPlayer =
            let
                shufflePlayers =
                    List.filterMap
                        (\d ->
                            case d.action of
                                Action.ShuffledInto { player, card } ->
                                    if card == Nothing then
                                        Just player

                                    else
                                        Nothing

                                _ ->
                                    Nothing
                        )
                        group.details
            in
            case shufflePlayers of
                [ p ] ->
                    Just p

                _ ->
                    Nothing

        -- Given a player name, return the other player.
        otherPlayer p =
            if p == players.red then players.blue else players.red

        -- Player attributed by the first Attached detail in this group, if any.
        groupAttachPlayer =
            group.details
                |> List.filterMap
                    (\d ->
                        case d.action of
                            Action.Attached { player } ->
                                Just player

                            _ ->
                                Nothing
                    )
                |> List.head

        playerHasPokemonOnBench p cardId =
            onBench ctx p cardId

        playerHasPokemonActive p cardId =
            isActive ctx p cardId

        -- True when the group has a ShuffledInto with a CardList bullet for
        -- the given player — confirms the player is the recorder (cards visible).
        hasRevealedShuffleFor player =
            List.any
                (\d ->
                    case d.action of
                        Action.ShuffledInto info ->
                            info.player
                                == player
                                && List.any
                                    (\b ->
                                        case b.action of
                                            Action.CardList _ ->
                                                True

                                            _ ->
                                                False
                                    )
                                    d.bullets

                        _ ->
                            False
                )
                group.details

        correctDetail detail =
            case detail.action of
                Action.DrewCount { player, count } ->
                    case shuffleDeckPlayer of
                        Just sp ->
                            if player /= sp then
                                let
                                    raw =
                                        detail.raw
                                            |> String.replace (player ++ " drew") (sp ++ " drew")
                                in
                                { detail | action = Action.DrewCount { player = sp, count = count }, raw = raw }

                            else
                                detail

                        Nothing ->
                            -- Single player drew AND has a revealed shuffle (Dudunsparce
                            -- ability): the raw attribution is correct, don't reassign.
                            if singleDrewPlayer == Just player && hasRevealedShuffleFor player then
                                detail

                            else
                                correctDetailPlayer players detail

                Action.ShuffledInto { player, card } ->
                    if card == Nothing then
                        -- Single-player draw+shuffle (Dudunsparce) or single discard
                        -- shuffle (Energy Recycler): the raw attribution is correct.
                        -- Multi-player groups (e.g. Judge): both shuffles are logged under
                        -- the card player but belong to different players — run
                        -- correctDetailPlayer to fix that.
                        if singleDrewPlayer == Just player && hasRevealedShuffleFor player then
                            detail

                        else if singleShuffledIntoPlayer == Just player then
                            detail

                        else
                            correctDetailPlayer players detail

                    else
                        detail

                Action.PutOnBottom { card } ->
                    if card == Nothing then
                        correctDetailPlayer players detail

                    else
                        detail

                Action.ShuffledDeck { player } ->
                    case groupAttachPlayer of
                        Just ap ->
                            if ap /= player then
                                { detail
                                    | action = Action.ShuffledDeck { player = ap }
                                    , raw = String.replace (player ++ " shuffled") (ap ++ " shuffled") detail.raw
                                }

                            else
                                detail

                        Nothing ->
                            detail

                Action.ShuffledCards { player } ->
                    let
                        correctPlayer =
                            case groupAttachPlayer of
                                Just ap ->
                                    Just ap

                                Nothing ->
                                    if isDeckAttachAbilityGroup group then
                                        case group.action of
                                            Action.UsedAttack { attacker } ->
                                                Just attacker.player

                                            _ ->
                                                Nothing

                                    else
                                        Nothing
                    in
                    case correctPlayer of
                        Just ap ->
                            if ap /= player then
                                { detail
                                    | action = Action.ShuffledCards { player = ap }
                                    , raw = String.replace (player ++ " shuffled") (ap ++ " shuffled") detail.raw
                                }

                            else
                                detail

                        Nothing ->
                            detail

                Action.MovedDamageCounters { player, count, from, to } ->
                    let
                        correctPokemon pokemon =
                            let
                                other =
                                    otherPlayer pokemon.player
                            in
                            if playerHasPokemonOnBench pokemon.player pokemon.card.id then
                                pokemon

                            else if playerHasPokemonActive pokemon.player pokemon.card.id then
                                pokemon

                            else if playerHasPokemonOnBench other pokemon.card.id then
                                { pokemon | player = other }

                            else if playerHasPokemonActive other pokemon.card.id then
                                { pokemon | player = other }

                            else
                                pokemon

                        correctedFrom =
                            correctPokemon from

                        correctedTo =
                            correctPokemon to

                        correctedRaw =
                            detail.raw
                                |> (if correctedFrom.player /= from.player then
                                        String.replace (" from " ++ from.player ++ "'s") (" from " ++ correctedFrom.player ++ "'s")

                                    else
                                        identity
                                   )
                                |> (if correctedTo.player /= to.player then
                                        String.replace (" to " ++ to.player ++ "'s") (" to " ++ correctedTo.player ++ "'s")

                                    else
                                        identity
                                   )
                    in
                    if correctedFrom == from && correctedTo == to then
                        detail

                    else
                        { detail
                            | action = Action.MovedDamageCounters { player = player, count = count, from = correctedFrom, to = correctedTo }
                            , raw = correctedRaw
                        }

                Action.PlacedDamageCounters { player, pokemon, count } ->
                    let
                        other =
                            otherPlayer pokemon.player

                        correctedPlayer =
                            if playerHasPokemonOnBench pokemon.player pokemon.card.id then
                                pokemon.player

                            else if playerHasPokemonActive pokemon.player pokemon.card.id then
                                pokemon.player

                            else if playerHasPokemonOnBench other pokemon.card.id then
                                other

                            else if playerHasPokemonActive other pokemon.card.id then
                                other

                            else
                                pokemon.player
                    in
                    if correctedPlayer == pokemon.player then
                        detail

                    else
                        { detail
                            | action = Action.PlacedDamageCounters { player = player, pokemon = { pokemon | player = correctedPlayer }, count = count }
                            , raw =
                                String.replace
                                    (" on " ++ pokemon.player ++ "'s")
                                    (" on " ++ correctedPlayer ++ "'s")
                                    detail.raw
                        }

                _ ->
                    detail
    in
    { group | details = List.map correctDetail group.details }


{-| A "discarded from <Pokémon>" line sometimes names the wrong player. If that
Pokémon isn't on the stated player's side of the field but is on the other
player's, the line belongs to the other player. Covers the top action and every
detail. -}
correctDiscardOwners : Context -> ActionGroup -> ActionGroup
correctDiscardOwners ctx group =
    let
        onField player cardId =
            onBench ctx player cardId || isActive ctx player cardId

        otherPlayerOf player =
            if player == ctx.players.red then
                ctx.players.blue

            else
                ctx.players.red

        fixedOwner pokemon =
            if onField pokemon.player pokemon.card.id then
                Nothing

            else if onField (otherPlayerOf pokemon.player) pokemon.card.id then
                Just (otherPlayerOf pokemon.player)

            else
                Nothing

        -- " from X's (id) Name." -> " from Y's (id) Name."
        retarget oldPlayer newPlayer raw =
            String.replace (" from " ++ oldPlayer ++ "'s") (" from " ++ newPlayer ++ "'s") raw

        fixAction raw action =
            case action of
                CardDiscardedFrom { card, pokemon } ->
                    case fixedOwner pokemon of
                        Just owner ->
                            ( CardDiscardedFrom { card = card, pokemon = { pokemon | player = owner } }
                            , retarget pokemon.player owner raw
                            )

                        Nothing ->
                            ( action, raw )

                NCardsDiscardedFrom { pokemon, count } ->
                    case fixedOwner pokemon of
                        Just owner ->
                            ( NCardsDiscardedFrom { pokemon = { pokemon | player = owner }, count = count }
                            , retarget pokemon.player owner raw
                            )

                        Nothing ->
                            ( action, raw )

                _ ->
                    ( action, raw )

        ( topAction, topRaw ) =
            fixAction group.raw group.action

        fixDetail detail =
            let
                ( action, raw ) =
                    fixAction detail.raw detail.action
            in
            { detail | action = action, raw = raw }
    in
    { group | action = topAction, raw = topRaw, details = List.map fixDetail group.details }
