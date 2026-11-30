port module CardCountCheck exposing (main)

import Action
import Dict exposing (Dict)
import Set exposing (Set)
import Main
    exposing
        ( ActiveState
        , AttachmentState
        , BenchState
        , DiscardState
        , HandState
        , InstanceId
        , InstanceState
        , PileState
        , StadiumState
        , applyGroupToActive
        , applyGroupToAttachments
        , applyGroupToBench
        , applyGroupToDiscard
        , applyGroupToHand
        , applyGroupToInstances
        , applyGroupToPiles
        , applyGroupToStadium
        , correctGroupPlayers
        , emptyActive
        , emptyAttachments
        , emptyBench
        , emptyDiscard
        , emptyHand
        , emptyInstances
        , emptyPiles
        , firstInstance
        , instanceIdForField
        , isPokemonAbilityGroup
        , lookupAttachments
        , pokemonAbilityPlayedCardId
        , sectionLines
        )
import Platform
import Replay exposing (Section(..))
import Url


port done : { output : String, ok : Bool } -> Cmd msg


type alias FileInput =
    { name : String
    , content : String
    , replayUrl : String
    }


main : Platform.Program FileInput () Never
main =
    Platform.worker
        { init = \flags -> ( (), done (checkFile flags) )
        , update = \_ model -> ( model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }



-- GAME STATE


type alias GameState =
    { piles : PileState
    , hand : HandState
    , bench : BenchState
    , active : ActiveState
    , stadium : Maybe StadiumState
    , instances : InstanceState
    , attachments : AttachmentState
    , evolution : EvolutionState
    , discard : DiscardState
    }


{-| Buried-card depth per physical Pokémon instance (keyed by InstanceId, not
card id — a card id can be shared by multiple simultaneous instances, e.g. two
Metang on the bench at once, each with its own independently buried card).
-}
type alias EvolutionState =
    { red : Dict InstanceId Int
    , blue : Dict InstanceId Int
    , preEvoIds : Set String
    }


emptyEvolution : EvolutionState
emptyEvolution =
    { red = Dict.empty, blue = Dict.empty, preEvoIds = Set.empty }


initialState : GameState
initialState =
    { piles = emptyPiles
    , hand = emptyHand
    , bench = emptyBench
    , active = emptyActive
    , stadium = Nothing
    , instances = emptyInstances
    , attachments = emptyAttachments
    , evolution = emptyEvolution
    , discard = emptyDiscard
    }


{-| Resolve which physical instance a PokemonRef's buried card belongs to,
using the instance state as of just before the current group. When there are
multiple candidate instances for that (player, card id) — e.g. two Metang on
the bench at once — we can't always tell structurally which one an action
refers to, but we DO know a buried card exists somewhere among them: prefer
whichever candidate already has an entry in the buried-depth dict. This keeps
the aggregate buried-card count correct (matching how the raw log always
refers to some specific real card) even when we can't pin down the exact
instance. Falls back to the first candidate (active-priority) as a safe no-op
when none of them currently have anything buried.
-}
resolveBuriedInstance : Action.PokemonRef -> InstanceState -> Dict InstanceId Int -> Maybe InstanceId
resolveBuriedInstance pokemon preInstances dict =
    let
        activeCandidate =
            Dict.get ( pokemon.player, pokemon.card.id ) preInstances.activeSpot
                |> Maybe.andThen identity
                |> Maybe.map List.singleton
                |> Maybe.withDefault []

        benchCandidates =
            Dict.get ( pokemon.player, pokemon.card.id ) preInstances.bench
                |> Maybe.withDefault []

        candidates =
            activeCandidate ++ benchCandidates
    in
    case List.filter (\iid -> Dict.member iid dict) candidates of
        iid :: _ ->
            Just iid

        [] ->
            List.head candidates


applyActionToEvolution : String -> InstanceState -> Action.Action -> EvolutionState -> EvolutionState
applyActionToEvolution red preInstances action evo =
    case action of
        Action.Evolved { player, from, to, position } ->
            -- Evolution reuses the same InstanceId (see Main.transferFirstInstanceBench/
            -- Active) — it's the same physical card, just relabeled. So we don't move a
            -- dict entry from one key to another; we just add one more buried layer under
            -- the SAME instance id. This is what keeps two simultaneous instances of the
            -- same card id (e.g. two Metang on the bench) from being pooled together.
            let
                movedIid =
                    case position of
                        Action.BenchSpot ->
                            Dict.get ( player, from.id ) preInstances.bench |> Maybe.andThen List.head

                        _ ->
                            Dict.get ( player, from.id ) preInstances.activeSpot |> Maybe.andThen identity
            in
            case movedIid of
                Nothing ->
                    evo

                Just iid ->
                    let
                        dict =
                            if player == red then
                                evo.red

                            else
                                evo.blue

                        newDepth =
                            (Dict.get iid dict |> Maybe.withDefault 0) + 1

                        newDict =
                            Dict.insert iid newDepth dict
                    in
                    if player == red then
                        { evo | red = newDict, preEvoIds = Set.insert from.id evo.preEvoIds }

                    else
                        { evo | blue = newDict, preEvoIds = Set.insert from.id evo.preEvoIds }

        Action.KnockedOut _ ->
            evo

        Action.CardDiscardedFrom { card, pokemon } ->
            -- Only decrement evo depth when a pre-evo card is the one being discarded
            -- (i.e. the buried layer beneath the evolved Pokémon).
            -- Energies/tools discarded from a Pokémon must not touch evo depth.
            if not (Set.member card.id evo.preEvoIds) then
                evo

            else
                let
                    dict =
                        if pokemon.player == red then
                            evo.red

                        else
                            evo.blue
                in
                case resolveBuriedInstance pokemon preInstances dict of
                    Nothing ->
                        evo

                    Just iid ->
                        let
                            currentDepth =
                                Dict.get iid dict |> Maybe.withDefault 0

                            newDict =
                                if currentDepth <= 1 then
                                    Dict.remove iid dict

                                else
                                    Dict.insert iid (currentDepth - 1) dict
                        in
                        if pokemon.player == red then
                            { evo | red = newDict }

                        else
                            { evo | blue = newDict }

        _ ->
            evo


applyNCardsDiscardedToEvolution : String -> InstanceState -> Action.PokemonRef -> List Action.BulletAction -> EvolutionState -> EvolutionState
applyNCardsDiscardedToEvolution red preInstances pokemon bullets evo =
    let
        cardListCards =
            bullets
                |> List.concatMap
                    (\b ->
                        case b.action of
                            Action.CardList cards ->
                                cards

                            _ ->
                                []
                    )

        preEvoCount =
            if List.isEmpty cardListCards then
                -- No CardList revealed: fall back to decrementing by full count
                -- (tracked via the old NCardsDiscardedFrom count in the action itself — handled at call site)
                -1

            else
                cardListCards
                    |> List.filter (\card -> Set.member card.id evo.preEvoIds)
                    |> List.length
    in
    if preEvoCount == -1 || preEvoCount == 0 then
        evo

    else
        let
            dict =
                if pokemon.player == red then
                    evo.red

                else
                    evo.blue
        in
        case resolveBuriedInstance pokemon preInstances dict of
            Nothing ->
                evo

            Just iid ->
                let
                    currentDepth =
                        Dict.get iid dict |> Maybe.withDefault 0

                    newDict =
                        if currentDepth <= preEvoCount then
                            Dict.remove iid dict

                        else
                            Dict.insert iid (currentDepth - preEvoCount) dict
                in
                if pokemon.player == red then
                    { evo | red = newDict }

                else
                    { evo | blue = newDict }


applyGroupToEvolution : String -> InstanceState -> EvolutionState -> Action.ActionGroup -> EvolutionState
applyGroupToEvolution red preInstances evo group =
    let
        isPokemonAbility =
            isPokemonAbilityGroup group

        evo1 =
            applyActionToEvolution red preInstances group.action evo
    in
    List.foldl
        (\detail acc ->
            case detail.action of
                Action.NCardsDiscardedFrom { pokemon } ->
                    applyNCardsDiscardedToEvolution red preInstances pokemon detail.bullets acc

                Action.ShuffledInto { player } ->
                    if isPokemonAbility then
                        -- One evolved Pokémon + its single evo-buried pre-evo go to deck.
                        -- Decrement the evolved instance's depth by 1 (don't remove entirely:
                        -- there may be multiple layers if it evolved more than once).
                        let
                            decrementOne dict iid =
                                case Dict.get iid dict of
                                    Nothing ->
                                        dict

                                    Just 1 ->
                                        Dict.remove iid dict

                                    Just n ->
                                        Dict.insert iid (n - 1) dict

                            playerDict =
                                if player == red then
                                    acc.red

                                else
                                    acc.blue
                        in
                        case
                            pokemonAbilityPlayedCardId group
                                |> Maybe.andThen (\cid -> resolveBuriedInstance { player = player, card = { id = cid, name = "" } } preInstances playerDict)
                        of
                            Nothing ->
                                acc

                            Just iid ->
                                if player == red then
                                    { acc | red = decrementOne acc.red iid }

                                else
                                    { acc | blue = decrementOne acc.blue iid }

                    else
                        List.foldl
                            (\bullet a -> applyActionToEvolution red preInstances bullet.action a)
                            (applyActionToEvolution red preInstances detail.action acc)
                            detail.bullets

                _ ->
                    List.foldl
                        (\bullet a -> applyActionToEvolution red preInstances bullet.action a)
                        (applyActionToEvolution red preInstances detail.action acc)
                        detail.bullets
        )
        evo1
        group.details


stepGroup : String -> Bool -> Action.ActionGroup -> GameState -> GameState
stepGroup red isSetup group gs =
    let
        newInstances =
            applyGroupToInstances group gs.instances
    in
    { piles = applyGroupToPiles red isSetup gs.piles group
    , hand = applyGroupToHand red gs.hand group
    , bench = applyGroupToBench red gs.active gs.bench group
    , active = applyGroupToActive red gs.active group
    , stadium = applyGroupToStadium gs.stadium group
    , instances = newInstances
    , attachments = applyGroupToAttachments gs.instances newInstances group gs.attachments
    , evolution = applyGroupToEvolution red gs.instances gs.evolution group
    , discard = applyGroupToDiscard red gs.discard group
    }



-- COUNTING


type alias PlayerBreakdown =
    { deck : Int
    , discard : Int
    , prizes : Int
    , hand : Int
    , active : Int
    , bench : Int
    , attachments : Int
    , stadium : Int
    , evolutionBuried : Int
    , total : Int
    }


attachmentCountForSide :
    String
    -> List Action.CardRef
    -> Maybe Action.CardRef
    -> InstanceState
    -> AttachmentState
    -> Int
attachmentCountForSide player benchCards maybeActive instances state =
    let
        activeCount =
            case maybeActive of
                Just card ->
                    case firstInstance player card.id instances of
                        Just iid ->
                            List.length (lookupAttachments state iid)

                        Nothing ->
                            0

                Nothing ->
                    0

        ( benchCount, _ ) =
            List.foldl
                (\card ( total, counts ) ->
                    let
                        ordinal =
                            Dict.get card.id counts |> Maybe.withDefault 0

                        itemCount =
                            case instanceIdForField instances player card.id ordinal of
                                Just iid ->
                                    List.length (lookupAttachments state iid)

                                Nothing ->
                                    0
                    in
                    ( total + itemCount, Dict.insert card.id (ordinal + 1) counts )
                )
                ( 0, Dict.empty )
                benchCards
    in
    activeCount + benchCount


breakdownForRed : String -> GameState -> PlayerBreakdown
breakdownForRed red gs =
    let
        deckVal =
            gs.piles.deckRed

        discardVal =
            gs.piles.discardRed

        prizesVal =
            gs.piles.prizesRed

        handVal =
            List.length gs.hand.red

        activeVal =
            case gs.active.red of
                Just _ ->
                    1

                Nothing ->
                    0

        benchVal =
            List.length gs.bench.red

        attachmentsVal =
            attachmentCountForSide red gs.bench.red gs.active.red gs.instances gs.attachments

        stadiumVal =
            case gs.stadium of
                Just s ->
                    if s.player == red then
                        1

                    else
                        0

                Nothing ->
                    0

        evolutionBuriedVal =
            Dict.values gs.evolution.red |> List.sum

        totalVal =
            deckVal + discardVal + prizesVal + handVal + activeVal + benchVal + attachmentsVal + stadiumVal + evolutionBuriedVal
    in
    { deck = deckVal
    , discard = discardVal
    , prizes = prizesVal
    , hand = handVal
    , active = activeVal
    , bench = benchVal
    , attachments = attachmentsVal
    , stadium = stadiumVal
    , evolutionBuried = evolutionBuriedVal
    , total = totalVal
    }


breakdownForBlue : String -> String -> GameState -> PlayerBreakdown
breakdownForBlue red blue gs =
    let
        deckVal =
            gs.piles.deckBlue

        discardVal =
            gs.piles.discardBlue

        prizesVal =
            gs.piles.prizesBlue

        handVal =
            List.length gs.hand.blue

        activeVal =
            case gs.active.blue of
                Just _ ->
                    1

                Nothing ->
                    0

        benchVal =
            List.length gs.bench.blue

        attachmentsVal =
            attachmentCountForSide blue gs.bench.blue gs.active.blue gs.instances gs.attachments

        stadiumVal =
            case gs.stadium of
                Just s ->
                    if s.player /= red then
                        1

                    else
                        0

                Nothing ->
                    0

        evolutionBuriedVal =
            Dict.values gs.evolution.blue |> List.sum

        totalVal =
            deckVal + discardVal + prizesVal + handVal + activeVal + benchVal + attachmentsVal + stadiumVal + evolutionBuriedVal
    in
    { deck = deckVal
    , discard = discardVal
    , prizes = prizesVal
    , hand = handVal
    , active = activeVal
    , bench = benchVal
    , attachments = attachmentsVal
    , stadium = stadiumVal
    , evolutionBuried = evolutionBuriedVal
    , total = totalVal
    }



-- GROUP ITERATION


type alias IndexedGroup =
    { sectionIndex : Int
    , groupIndex : Int
    , isSetup : Bool
    , group : Action.ActionGroup
    }


type alias FailInfo =
    { sectionIndex : Int
    , groupIndex : Int
    , groupRaw : String
    , redBreakdown : PlayerBreakdown
    , blueBreakdown : PlayerBreakdown
    , redDuplicates : List ( Action.CardRef, Int )
    , blueDuplicates : List ( Action.CardRef, Int )
    , blueHasUnknowns : Bool
    , warnings : List String
    }


type alias AmbiguousKO =
    { sectionIndex : Int
    , groupIndex : Int
    , player : String
    , cardName : String
    }


{-| Cards whose ID appears more than once across bench + active for a player.
Returns (representative CardRef, count) pairs, sorted by count descending.
-}
duplicatesOnBoard : List Action.CardRef -> Maybe Action.CardRef -> List ( Action.CardRef, Int )
duplicatesOnBoard bench maybeActive =
    let
        all =
            bench ++ (Maybe.map List.singleton maybeActive |> Maybe.withDefault [])

        folder card acc =
            case Dict.get card.id acc of
                Just ( existing, n ) ->
                    Dict.insert card.id ( existing, n + 1 ) acc

                Nothing ->
                    Dict.insert card.id ( card, 1 ) acc
    in
    List.foldl folder Dict.empty all
        |> Dict.values
        |> List.filter (\( _, n ) -> n > 1)
        |> List.sortBy (\( _, n ) -> -n)


allGroupsIndexed : Replay.Players -> Replay.Replay -> List IndexedGroup
allGroupsIndexed players replay =
    replay.sections
        |> List.indexedMap
            (\si section ->
                let
                    isSetup =
                        case section of
                            Replay.SetupSection _ ->
                                True

                            _ ->
                                False

                    groups =
                        Action.groupLines (sectionLines section)
                in
                List.indexedMap
                    (\gi grp ->
                        { sectionIndex = si
                        , groupIndex = gi
                        , isSetup = isSetup
                        , group = grp
                        }
                    )
                    groups
            )
        |> List.concat
        |> List.foldl
            (\indexed ( state, acc ) ->
                let
                    corrected =
                        correctGroupPlayers players state indexed.group

                    newState =
                        applyGroupToInstances corrected state
                in
                ( newState, { indexed | group = corrected } :: acc )
            )
            ( emptyInstances, [] )
        |> Tuple.second
        |> List.reverse


{-| Left fold that stops at the first Err and returns it unchanged.
-}
foldUntilError : (a -> b -> Result e b) -> b -> List a -> Result e b
foldUntilError f acc list =
    case list of
        [] ->
            Ok acc

        x :: rest ->
            case f x acc of
                Err e ->
                    Err e

                Ok newAcc ->
                    foldUntilError f newAcc rest


detectAmbiguousKO : String -> IndexedGroup -> GameState -> Maybe AmbiguousKO
detectAmbiguousKO red indexed gs =
    case indexed.group.action of
        Action.KnockedOut { pokemon } ->
            let
                ( maybeActive, benchList ) =
                    if pokemon.player == red then
                        ( gs.active.red, gs.bench.red )

                    else
                        ( gs.active.blue, gs.bench.blue )

                inActive =
                    maybeActive |> Maybe.map .id |> (==) (Just pokemon.card.id)

                inBench =
                    List.any (\c -> c.id == pokemon.card.id) benchList
            in
            if inActive && inBench then
                Just
                    { sectionIndex = indexed.sectionIndex
                    , groupIndex = indexed.groupIndex
                    , player = pokemon.player
                    , cardName = pokemon.card.name
                    }

            else
                Nothing

        _ ->
            Nothing


isPokemonOnField : String -> String -> String -> GameState -> Bool
isPokemonOnField red player cardId gs =
    let
        ( maybeActive, benchList ) =
            if player == red then
                ( gs.active.red, gs.bench.red )

            else
                ( gs.active.blue, gs.bench.blue )
    in
    (maybeActive |> Maybe.map .id |> (==) (Just cardId))
        || List.any (\c -> c.id == cardId) benchList


{-| Detect pokemon-attribution errors in CardDiscardedFrom / NCardsDiscardedFrom.
If the pokemon is not on the stated player's field but IS on the other player's field,
return a corrected group (with player swapped) and a warning message.
Checks both the top-level action and all detail actions.
-}
detectAndCorrectGroup : String -> String -> IndexedGroup -> GameState -> ( Action.ActionGroup, List String )
detectAndCorrectGroup red blue indexed gs =
    let
        group =
            indexed.group

        location =
            " (section "
                ++ String.fromInt indexed.sectionIndex
                ++ ", group "
                ++ String.fromInt indexed.groupIndex
                ++ ")"

        checkPokemon pokemon =
            if isPokemonOnField red pokemon.player pokemon.card.id gs then
                Nothing

            else
                let
                    otherPlayer =
                        if pokemon.player == red then
                            blue

                        else
                            red
                in
                if isPokemonOnField red otherPlayer pokemon.card.id gs then
                    Just
                        ( { pokemon | player = otherPlayer }
                        , "⚠  "
                            ++ pokemon.card.name
                            ++ " attributed to "
                            ++ pokemon.player
                            ++ " but found on "
                            ++ otherPlayer
                            ++ "'s field — corrected"
                            ++ location
                        )

                else
                    Just
                        ( pokemon
                        , "⚠  "
                            ++ pokemon.card.name
                            ++ " attributed to "
                            ++ pokemon.player
                            ++ " but not found on either player's field"
                            ++ location
                        )

        correctTopAction =
            case group.action of
                Action.CardDiscardedFrom { card, pokemon } ->
                    case checkPokemon pokemon of
                        Just ( newPokemon, warn ) ->
                            ( Action.CardDiscardedFrom { card = card, pokemon = newPokemon }, [ warn ] )

                        Nothing ->
                            ( group.action, [] )

                Action.NCardsDiscardedFrom { pokemon, count } ->
                    case checkPokemon pokemon of
                        Just ( newPokemon, warn ) ->
                            ( Action.NCardsDiscardedFrom { pokemon = newPokemon, count = count }, [ warn ] )

                        Nothing ->
                            ( group.action, [] )

                _ ->
                    ( group.action, [] )

        correctDetail detail =
            case detail.action of
                Action.CardDiscardedFrom { card, pokemon } ->
                    case checkPokemon pokemon of
                        Just ( newPokemon, warn ) ->
                            ( { detail | action = Action.CardDiscardedFrom { card = card, pokemon = newPokemon } }, [ warn ] )

                        Nothing ->
                            ( detail, [] )

                Action.NCardsDiscardedFrom { pokemon, count } ->
                    case checkPokemon pokemon of
                        Just ( newPokemon, warn ) ->
                            ( { detail | action = Action.NCardsDiscardedFrom { pokemon = newPokemon, count = count } }, [ warn ] )

                        Nothing ->
                            ( detail, [] )

                _ ->
                    ( detail, [] )

        ( newTopAction, topWarns ) =
            correctTopAction

        ( newDetails, detailWarnLists ) =
            List.unzip (List.map correctDetail group.details)

        allWarns =
            topWarns ++ List.concat detailWarnLists
    in
    ( { group | action = newTopAction, details = newDetails }, allWarns )


checkGroups : String -> String -> List IndexedGroup -> Result FailInfo ( GameState, List AmbiguousKO, List String )
checkGroups red blue groups =
    foldUntilError
        (\indexed ( gs, kos, warns ) ->
            let
                ambig =
                    detectAmbiguousKO red indexed gs

                ( correctedGroup, newWarnings ) =
                    detectAndCorrectGroup red blue indexed gs

                correctedIndexed =
                    { indexed | group = correctedGroup }

                newGs =
                    stepGroup red correctedIndexed.isSetup correctedIndexed.group gs

                redBD =
                    breakdownForRed red newGs

                blueBD =
                    breakdownForBlue red blue newGs

                -- The discard pile is tracked twice (a count in piles, the actual
                -- cards in discard); they must agree.
                discardMismatch =
                    List.length newGs.discard.red /= newGs.piles.discardRed || List.length newGs.discard.blue /= newGs.piles.discardBlue

                discardWarning =
                    if discardMismatch then
                        [ "  ⚠  discard cards vs count mismatch: red list="
                            ++ String.fromInt (List.length newGs.discard.red)
                            ++ " count="
                            ++ String.fromInt newGs.piles.discardRed
                            ++ ", blue list="
                            ++ String.fromInt (List.length newGs.discard.blue)
                            ++ " count="
                            ++ String.fromInt newGs.piles.discardBlue
                        ]

                    else
                        []

                allWarns =
                    warns ++ newWarnings ++ discardWarning
            in
            if redBD.total /= 60 || blueBD.total /= 60 || discardMismatch then
                Err
                    { sectionIndex = indexed.sectionIndex
                    , groupIndex = indexed.groupIndex
                    , groupRaw = indexed.group.raw
                    , redBreakdown = redBD
                    , blueBreakdown = blueBD
                    , redDuplicates = duplicatesOnBoard gs.bench.red gs.active.red
                    , blueDuplicates = duplicatesOnBoard gs.bench.blue gs.active.blue
                    , blueHasUnknowns = List.any ((==) Nothing) newGs.hand.red
                    , warnings = allWarns
                    }

            else
                Ok
                    ( newGs
                    , kos ++ (ambig |> Maybe.map List.singleton |> Maybe.withDefault [])
                    , allWarns
                    )
        )
        ( initialState, [], [] )
        groups



-- FORMATTING


formatBreakdown : String -> PlayerBreakdown -> String
formatBreakdown label bd =
    let
        wrong =
            if bd.total /= 60 then
                "  ← WRONG (off by " ++ String.fromInt (bd.total - 60) ++ ")"

            else
                ""

        stadiumStr =
            "  stadium=" ++ String.fromInt bd.stadium

        evoStr =
            "  evo-buried=" ++ String.fromInt bd.evolutionBuried
    in
    "  "
        ++ label
        ++ ":"
        ++ "  deck="
        ++ String.fromInt bd.deck
        ++ "  prizes="
        ++ String.fromInt bd.prizes
        ++ "  hand="
        ++ String.fromInt bd.hand
        ++ "  active="
        ++ String.fromInt bd.active
        ++ "  bench="
        ++ String.fromInt bd.bench
        ++ "  attach="
        ++ String.fromInt bd.attachments
        ++ "  discard="
        ++ String.fromInt bd.discard
        ++ stadiumStr
        ++ evoStr
        ++ "  = "
        ++ String.fromInt bd.total
        ++ wrong


formatBlueUnknowns : Bool -> String
formatBlueUnknowns flag =
    if flag then
        "  ⚠  blue hand contains unknown cards — draw attribution may be wrong"

    else
        ""


formatAmbiguousKOs : List AmbiguousKO -> String
formatAmbiguousKOs kos =
    if List.isEmpty kos then
        ""

    else
        kos
            |> List.map
                (\ko ->
                    "  ⚠  Ambiguous KO: "
                        ++ ko.player
                        ++ "'s "
                        ++ ko.cardName
                        ++ " (section "
                        ++ String.fromInt ko.sectionIndex
                        ++ ", group "
                        ++ String.fromInt ko.groupIndex
                        ++ ") — assumed active was knocked out (also on bench)"
                )
            |> String.join "\n"


formatDuplicates :
    String
    -> String
    -> List ( Action.CardRef, Int )
    -> List ( Action.CardRef, Int )
    -> String
formatDuplicates red blue redDups blueDups =
    if List.isEmpty redDups && List.isEmpty blueDups then
        ""

    else
        let
            formatOne ( card, n ) =
                card.name ++ " ×" ++ String.fromInt n

            formatSide label dups =
                if List.isEmpty dups then
                    []

                else
                    [ "  ⚠  " ++ label ++ ": " ++ String.join ", " (List.map formatOne dups) ]
        in
        String.join "\n"
            ([ "  ⚠  Duplicate card IDs in play — attachment placement may be inaccurate:" ]
                ++ formatSide ("red (" ++ red ++ ")") redDups
                ++ formatSide ("blue (" ++ blue ++ ")") blueDups
            )


checkFile : FileInput -> { output : String, ok : Bool }
checkFile flags =
    let
        replay =
            Replay.parse flags.content
    in
    case replay.players of
        Nothing ->
            { output = "ERROR  " ++ flags.name ++ "\n  could not identify players\n"
            , ok = False
            }

        Just players ->
            let
                groups =
                    allGroupsIndexed players replay

                result =
                    checkGroups players.red players.blue groups
            in
            case result of
                Ok ( _, ambigKOs, warns ) ->
                    let
                        ambigStr =
                            formatAmbiguousKOs ambigKOs

                        warnsStr =
                            if List.isEmpty warns then
                                ""

                            else
                                String.join "\n" warns

                        extras =
                            [ ambigStr, warnsStr ]
                                |> List.filter (not << String.isEmpty)
                                |> String.join "\n"
                    in
                    { output =
                        "✓  "
                            ++ flags.name
                            ++ "  ("
                            ++ String.fromInt (List.length groups)
                            ++ " groups)"
                            ++ (if String.isEmpty extras then "\n" else "\n" ++ extras ++ "\n")
                    , ok = True
                    }

                Err fail ->
                    let
                        visualUrl =
                            if String.isEmpty flags.replayUrl then
                                "  (provide --url to get a visual link)"

                            else
                                "  Visual: http://localhost:8000/?replay_url="
                                    ++ Url.percentEncode flags.replayUrl
                                    ++ "&section="
                                    ++ String.fromInt fail.sectionIndex
                                    ++ "&group="
                                    ++ String.fromInt fail.groupIndex

                        warnsStr =
                            if List.isEmpty fail.warnings then
                                ""

                            else
                                String.join "\n" fail.warnings
                    in
                    { output =
                        String.join "\n"
                            [ "✗  " ++ flags.name
                            , "  Failed at section "
                                ++ String.fromInt fail.sectionIndex
                                ++ ", group "
                                ++ String.fromInt fail.groupIndex
                            , "  Action: " ++ fail.groupRaw
                            , formatBreakdown ("red (" ++ players.blue ++ ")") fail.blueBreakdown
                            , formatBreakdown ("blue (" ++ players.red ++ ")") fail.redBreakdown
                            , formatDuplicates players.blue players.red fail.blueDuplicates fail.redDuplicates
                            , formatBlueUnknowns fail.blueHasUnknowns
                            , warnsStr
                            , visualUrl
                            , ""
                            ]
                    , ok = False
                    }
