module Instances exposing
    ( InstanceId
    , InstanceState
    , Slot
    , activeOf
    , activeSlot
    , applyActionToInstances
    , applyDetailToInstances
    , applyGroupToInstances
    , benchIds
    , benchOf
    , benchPromotion
    , benchSlots
    , cardOf
    , emptyInstances
    , firstInstance
    , instancesOf
    , nthBenchInstance
    , nthInstance
    , preEvolutions
    )

{-| Which physical Pokémon is which, and where each one is. The log names
Pokémon by card id, but several copies of the same card can be in play, so each
Pokémon that enters play gets an InstanceId that stays with it (through
evolution, retreat, and so on).

This is the single source of truth for the board: the Active Spot and the Bench
(in display order) are read from here. Every action that moves a Pokémon names
the instance explicitly (Enrich resolves it), so nothing here guesses.

-}

import Action
import Dict exposing (Dict)


-- INSTANCE STATE


type alias InstanceId =
    Int


type alias Slot =
    { instance : InstanceId, card : Action.CardRef }


type alias InstanceState =
    { nextId : InstanceId
    , -- The card each instance currently is (changes when it evolves).
      cards : Dict InstanceId Action.CardRef
    , -- The cards each instance evolved from, most recent first (underneath it).
      evolvedFrom : Dict InstanceId (List Action.CardRef)
    , -- Per player: the benched instances, in display order.
      bench : Dict String (List InstanceId)
    , -- Per player: the instance in the Active Spot, if any.
      active : Dict String InstanceId
    , -- The copy that most recently retreated or switched out, per card id, so a
      -- promotion of the same card doesn't pick it straight back up.
      lastMoved : Dict ( String, String ) InstanceId
    }


emptyInstances : InstanceState
emptyInstances =
    { nextId = 0, cards = Dict.empty, evolvedFrom = Dict.empty, bench = Dict.empty, active = Dict.empty, lastMoved = Dict.empty }



-- READING


benchIds : InstanceState -> String -> List InstanceId
benchIds state player =
    Dict.get player state.bench |> Maybe.withDefault []


cardIs : InstanceState -> String -> InstanceId -> Bool
cardIs state cardId iid =
    Dict.get iid state.cards |> Maybe.map (\c -> c.id == cardId) |> Maybe.withDefault False


{-| The cards an instance evolved from, nearest first (empty if it never evolved
or the log never showed it). -}
preEvolutions : InstanceState -> InstanceId -> List Action.CardRef
preEvolutions state iid =
    Dict.get iid state.evolvedFrom |> Maybe.withDefault []


{-| The player's benched copies of a card, in bench order. -}
benchOf : InstanceState -> String -> String -> List InstanceId
benchOf state player cardId =
    List.filter (cardIs state cardId) (benchIds state player)


{-| The player's Active Pokémon if it is this card. -}
activeOf : InstanceState -> String -> String -> Maybe InstanceId
activeOf state player cardId =
    Dict.get player state.active
        |> Maybe.andThen
            (\iid ->
                if cardIs state cardId iid then
                    Just iid

                else
                    Nothing
            )


{-| The card an instance currently is. -}
cardOf : InstanceState -> InstanceId -> Maybe Action.CardRef
cardOf state iid =
    Dict.get iid state.cards


slotOf : InstanceState -> InstanceId -> Maybe Slot
slotOf state iid =
    Dict.get iid state.cards |> Maybe.map (\c -> { instance = iid, card = c })


benchSlots : InstanceState -> String -> List Slot
benchSlots state player =
    List.filterMap (slotOf state) (benchIds state player)


activeSlot : InstanceState -> String -> Maybe Slot
activeSlot state player =
    Dict.get player state.active |> Maybe.andThen (slotOf state)


{-| Every instance the player has in play: Active first, then the bench. -}
instancesOf : InstanceState -> String -> List InstanceId
instancesOf state player =
    (Dict.get player state.active |> Maybe.map List.singleton |> Maybe.withDefault [])
        ++ benchIds state player


firstInstance : String -> String -> InstanceState -> Maybe InstanceId
firstInstance player cardId state =
    nthInstance player cardId 0 state


{-| The nth copy in play: the Active Spot first, then the bench in order. -}
nthInstance : String -> String -> Int -> InstanceState -> Maybe InstanceId
nthInstance player cardId n state =
    List.drop n (List.filterMap identity [ activeOf state player cardId ] ++ benchOf state player cardId)
        |> List.head


{-| The nth copy counting the bench first, then the Active Spot. -}
nthBenchInstance : String -> String -> Int -> InstanceState -> Maybe InstanceId
nthBenchInstance player cardId n state =
    List.drop n (benchOf state player cardId ++ List.filterMap identity [ activeOf state player cardId ])
        |> List.head


{-| The bench copy that comes to the Active Spot when a Pokémon of this card id
is promoted: the first one, skipping the copy that just retreated or switched
out so it isn't immediately promoted back. -}
benchPromotion : InstanceState -> String -> String -> Maybe InstanceId
benchPromotion state player cardId =
    let
        benchList =
            benchOf state player cardId
    in
    case Dict.get ( player, cardId ) state.lastMoved of
        Just rid ->
            case List.filter (\iid -> iid /= rid) benchList of
                first :: _ ->
                    Just first

                [] ->
                    List.head benchList

        Nothing ->
            List.head benchList



-- LIFECYCLE


{-| A promotion is done: the Pokémon that went to the Bench with it (a retreat, a
switching effect) is no longer special. -}
forgetMoved : String -> InstanceState -> InstanceState
forgetMoved player state =
    { state | lastMoved = Dict.filter (\( owner, _ ) _ -> owner /= player) state.lastMoved }


removeFromBench : String -> InstanceId -> InstanceState -> InstanceState
removeFromBench player iid state =
    { state | bench = Dict.update player (Maybe.map (List.filter (\i -> i /= iid))) state.bench }


{-| Put an instance at the front of the bench (where a retreated or switched
out Pokémon goes), removing any earlier entry. -}
prependToBench : String -> InstanceId -> InstanceState -> InstanceState
prependToBench player iid state =
    let
        withoutIid =
            removeFromBench player iid state
    in
    { withoutIid | bench = Dict.update player (\ex -> Just (iid :: Maybe.withDefault [] ex)) withoutIid.bench }


appendToBench : String -> InstanceId -> InstanceState -> InstanceState
appendToBench player iid state =
    { state | bench = Dict.update player (\ex -> Just (Maybe.withDefault [] ex ++ [ iid ])) state.bench }


setActive : String -> InstanceId -> InstanceState -> InstanceState
setActive player iid state =
    { state | active = Dict.insert player iid state.active }


clearActiveIf : String -> InstanceId -> InstanceState -> InstanceState
clearActiveIf player iid state =
    if Dict.get player state.active == Just iid then
        { state | active = Dict.remove player state.active }

    else
        state


{-| An instance leaves play (knocked out, shuffled away). -}
retireInstance : String -> InstanceId -> InstanceState -> InstanceState
retireInstance player iid state =
    state |> clearActiveIf player iid |> removeFromBench player iid


{-| A new Pokémon enters play and gets the next instance id. -}
enterPlay : String -> Action.CardRef -> Action.Position -> InstanceState -> InstanceState
enterPlay player card position state =
    let
        iid =
            state.nextId

        s1 =
            { state | nextId = iid + 1, cards = Dict.insert iid card state.cards }
    in
    case position of
        Action.BenchSpot ->
            appendToBench player iid s1

        _ ->
            setActive player iid s1


applyActionToInstances : Action.Action -> InstanceState -> InstanceState
applyActionToInstances action state =
    case action of
        Action.PlayedPokemon { player, card, position } ->
            enterPlay player card position state

        Action.DrewCard { player, card, andPlayed } ->
            case andPlayed of
                Just pos ->
                    enterPlay player card pos state

                Nothing ->
                    state

        Action.KnockedOut { pokemon } ->
            case pokemon.instance of
                Just iid ->
                    retireInstance pokemon.player iid state

                Nothing ->
                    state

        -- The Pokémon keeps its place and instance; only its card changes.
        Action.Evolved { from, to, instance } ->
            case instance of
                Just iid ->
                    { state
                        | cards = Dict.insert iid to state.cards
                        , evolvedFrom = Dict.insert iid (from :: preEvolutions state iid) state.evolvedFrom
                    }

                Nothing ->
                    state

        -- The top card comes off: the Pokémon is now the card below it.
        Action.Devolved { to, instance } ->
            case instance of
                Just iid ->
                    { state
                        | cards = Dict.insert iid to state.cards
                        , evolvedFrom = Dict.insert iid (List.drop 1 (preEvolutions state iid)) state.evolvedFrom
                    }

                Nothing ->
                    state

        -- A swap in place: same instance, slot and attached cards; only the card
        -- changes (and nothing is buried under it).
        Action.Transformed { to, instance } ->
            case instance of
                Just iid ->
                    { state
                        | cards = Dict.insert iid to state.cards
                        , evolvedFrom = Dict.remove iid state.evolvedFrom
                    }

                Nothing ->
                    state

        Action.MovedToActive { pokemon } ->
            case pokemon.instance of
                Just iid ->
                    if Dict.get pokemon.player state.active == Just iid then
                        state

                    else
                        forgetMoved pokemon.player state
                            |> removeFromBench pokemon.player iid
                            |> setActive pokemon.player iid

                Nothing ->
                    state

        -- `from` (fromInstance) comes in from the bench; `to` (toInstance) goes out.
        Action.Switched { player, to, fromInstance, toInstance } ->
            let
                incoming s =
                    case fromInstance of
                        Just f ->
                            forgetMoved player s |> removeFromBench player f |> setActive player f

                        Nothing ->
                            s

                outgoing s =
                    case toInstance of
                        Just t ->
                            if String.isEmpty to.id then
                                s

                            else
                                { s | lastMoved = Dict.insert ( player, to.id ) t s.lastMoved }
                                    |> clearActiveIf player t
                                    |> prependToBench player t

                        Nothing ->
                            s
            in
            state |> incoming |> outgoing

        Action.Retreated { player, card, instance } ->
            case instance of
                Just iid ->
                    { state | lastMoved = Dict.insert ( player, card.id ) iid state.lastMoved }
                        |> clearActiveIf player iid
                        |> prependToBench player iid

                Nothing ->
                    state

        _ ->
            state


applyDetailToInstances : Action.DetailAction -> InstanceState -> InstanceState
applyDetailToInstances detail state =
    case detail.action of
        Action.DrewAndPlayed { player, position } ->
            case position of
                Action.BenchSpot ->
                    List.foldl (\card s -> enterPlay player card position s) state (detailCardList detail)

                _ ->
                    state

        _ ->
            applyActionToInstances detail.action state


applyEffectToInstances : Action.Effect -> InstanceState -> InstanceState
applyEffectToInstances effect state =
    case effect of
        Action.LeftPlay player iid ->
            retireInstance player iid state

        _ ->
            state


applyGroupToInstances : Action.ActionGroup -> InstanceState -> InstanceState
applyGroupToInstances group state =
    let
        s1 =
            applyActionToInstances group.action state

        s2 =
            List.foldl
                (\detail s ->
                    List.foldl (\bullet bs -> applyActionToInstances bullet.action bs)
                        (applyDetailToInstances detail s)
                        detail.bullets
                )
                s1
                group.details
    in
    List.foldl applyEffectToInstances s2 group.effects


detailCardList : Action.DetailAction -> List Action.CardRef
detailCardList detail =
    detail.bullets
        |> List.filterMap
            (\b ->
                case b.action of
                    Action.CardList cards ->
                        Just cards

                    _ ->
                        Nothing
            )
        |> List.concat
