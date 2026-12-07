module Enrich exposing
    ( Context
    , enrichGroup
    , groupSection
    , preEvolutionsIn
    , normalizePairedStadiums
    , stadiumAfter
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
    , attachmentCount : InstanceId -> String -> Int -- by card name
    , isSetup : Bool
    , handHas : String -> String -> Bool
    , handHasHidden : String -> Bool -- the player's hand has cards the log never showed
    , handSize : String -> Int
    , handIdByName : String -> String -> Maybe String
    , discardHas : String -> String -> Bool
    , isPreEvo : String -> Bool
    , stadiumName : Maybe String
    , deckTop : String -> Maybe String
    , groupChoices : Dict ( Int, Int ) Int
    , attachedCards : InstanceId -> List CardRef
    , damageOf : InstanceId -> Int
    , -- The group right after this one (not yet enriched), when the driver has it: some effects are worded there.
      nextGroup : Maybe ActionGroup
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


{-| Where the log and our picture of the board disagree, line by line:

  - a line needs a Pokémon (an attach, a hit, a knock out, an evolution...) and
    none of that name is in play;
  - a knock out lists discards that are not what the Pokémon holds: it discards
    everything attached to it and under it, so the list should be exactly that;
  - a discard from a Pokémon of cards it is not recorded as holding.

`lineStates` is the board before each line. A knock out the user has chosen
the target of is taken as settled. -}
problemsOf : Context -> ActionGroup -> List InstanceState -> List Action.Problem
problemsOf ctx group lineStates =
    let
        lines =
            ( 0, group.action, [] ) :: List.indexedMap (\i d -> ( i + 1, d.action, listedCards d )) group.details

        names cards =
            if List.isEmpty cards then
                "nothing"

            else
                -- With the card id: two cards of the same name are not always the
                -- same card, and the mismatch can be exactly that.
                String.join ", " (List.map (\c -> c.name ++ " (" ++ c.id ++ ")") cards)

        problem line message =
            { line = line, message = message }

        missing line card ref =
            if ref.instance == Nothing then
                [ problem line ("No " ++ card.name ++ " of " ++ ref.player ++ "'s is in play to apply this to.") ]

            else
                []

        holdings state iid =
            ( ctx.attachedCards iid, Instances.preEvolutions state iid )

        koMismatch line state pokemon =
            case pokemon.instance of
                Just iid ->
                    let
                        ( allAttached, under ) =
                            holdings state iid

                        -- what the next group says was kept (Huntail) is not expected in the list
                        kept =
                            keptAfterKnockOut ctx group

                        attached =
                            List.foldl (\c rest -> removeFirstWhere (\a -> a.id == c.id) rest) allAttached kept

                        listed =
                            listedInGroup group
                    in
                    if Dict.member ( line, 0 ) ctx.groupChoices || (subsetOf attached listed && subsetOf listed (attached ++ under)) then
                        []

                    else
                        [ problem line
                            ("The discards listed with this knock out don't match what we think this "
                                ++ pokemon.card.name
                                ++ " holds. Listed: "
                                ++ names listed
                                ++ ". Attached: "
                                ++ names attached
                                ++ ". Underneath: "
                                ++ names under
                                ++ "."
                            )
                        ]

                Nothing ->
                    []

        discardMismatch line state pokemon listed =
            case ( pokemon.instance, group.action ) of
                ( _, KnockedOut _ ) ->
                    []

                ( _, Retreated _ ) ->
                    []

                ( Just iid, _ ) ->
                    let
                        ( attached, under ) =
                            holdings state iid
                    in
                    if List.isEmpty listed || subsetOf listed (attached ++ under) then
                        []

                    else
                        [ problem line
                            (names listed
                                ++ " "
                                ++ (if List.length listed == 1 then
                                        "isn't"

                                    else
                                        "aren't"
                                   )
                                ++ " recorded as attached to or under this "
                                ++ pokemon.card.name
                                ++ ". Attached: "
                                ++ names attached
                                ++ ". Underneath: "
                                ++ names under
                                ++ "."
                            )
                        ]

                _ ->
                    []

        forLine ( line, action, listed ) =
            let
                state =
                    lineStates |> List.drop line |> List.head |> Maybe.withDefault ctx.instances
            in
            case action of
                Attached a ->
                    missing line a.target.card a.target

                KnockedOut { pokemon } ->
                    missing line pokemon.card pokemon ++ koMismatch line state pokemon

                TookDamage { pokemon } ->
                    missing line pokemon.card pokemon

                PoisonCheckupDamage { pokemon } ->
                    missing line pokemon.card pokemon

                HealedDamage { pokemon } ->
                    missing line pokemon.card pokemon

                PlacedDamageCounters { pokemon } ->
                    missing line pokemon.card pokemon

                MovedDamageCounters { from, to } ->
                    missing line from.card from ++ missing line to.card to

                UsedAttack { target } ->
                    case target of
                        Just t ->
                            missing line t.defender.card t.defender

                        Nothing ->
                            []

                Evolved e ->
                    if e.instance == Nothing then
                        [ problem line ("No " ++ e.from.name ++ " of " ++ e.player ++ "'s is in play to evolve.") ]

                    else
                        []

                Devolved d ->
                    if d.instance == Nothing then
                        [ problem line ("No " ++ d.from.name ++ " of " ++ d.owner ++ "'s is in play to devolve.") ]

                    else
                        []

                Transformed t ->
                    if t.instance == Nothing then
                        [ problem line ("No " ++ t.from.name ++ " of " ++ t.player ++ "'s is in play to swap with " ++ t.to.name ++ ".") ]

                    else
                        []

                Retreated r ->
                    if r.instance == Nothing then
                        [ problem line ("No " ++ r.card.name ++ " of " ++ r.player ++ "'s is Active to retreat.") ]

                    else
                        []

                Switched sw ->
                    if sw.fromInstance == Nothing then
                        [ problem line ("No " ++ sw.from.name ++ " of " ++ sw.player ++ "'s is on the Bench to switch in.") ]

                    else
                        []

                ConditionApplied { pokemon } ->
                    missing line pokemon.card pokemon

                ConditionRemoved { pokemon } ->
                    missing line pokemon.card pokemon

                CardDiscardedFrom d ->
                    discardMismatch line state d.pokemon [ d.card ]

                NCardsDiscardedFrom d ->
                    discardMismatch line state d.pokemon listed

                _ ->
                    []
    in
    List.concatMap forLine lines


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

        Devolved { owner, from, instance } ->
            byInstance owner from "devolved" instance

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
        corrected =
            raw
                |> normalizePairedStadiums
                |> normalizeBothHandsShuffle ctx
                |> normalizeOpponentShuffle ctx
                |> correctStadiumActivation ctx
                |> pairSwaps
                |> correctDevolutionOwners
                |> correctGroupPlayers ctx
                |> correctDiscardOwners ctx

        -- What Enrich would pick with no help, then what it picks given the
        -- user's choices (the same, when there are none).
        guessed =
            resolveTargets ctx corrected

        ( group, postState, lineStates ) =
            if Dict.isEmpty ctx.groupChoices then
                ( Tuple.first guessed, Tuple.second guessed |> Tuple.first, Tuple.second guessed |> Tuple.second )

            else
                let
                    ( g, ( p, ls ) ) =
                        resolveTargets ctx (applyChoices ctx corrected)
                in
                ( g, p, ls )

        moves =
            movesForGroup ctx group

        leftPlay =
            moves
                |> List.filter (\m -> m.from == ZBench || m.from == ZActive)
                |> List.filterMap
                    (\m ->
                        m.target
                            |> Maybe.andThen
                                (\t ->
                                    -- To the deck, or the Pokémon itself discarded (not an Energy taken off it).
                                    if m.to == ZDeck || (m.to == ZDiscard && List.any (\c -> c.id == t.card.id) m.cards) then
                                        Just (LeftPlay m.player t.instance)

                                    else
                                        Nothing
                                )
                    )
    in
    { group
        | moves = moves
        , effects = effectsForGroup ctx group ++ leftPlay
        , targets = pokemonTargets ctx group
        , -- Where an energy came from is asked before where it went.
          choicePoints = attachSourceChoices ctx group ++ choicePointsOf ctx (Tuple.first guessed) group postState lineStates
        , problems = problemsOf ctx group lineStates ++ unknownCardsInHand ctx moves
    }


{-| The recorder sees their own cards, so a card of theirs going into their hand
without a name means the log or our reading of it is wrong (usually a line credited
to the wrong player). -}
unknownCardsInHand : Context -> List Move -> List Action.Problem
unknownCardsInHand ctx moves =
    let
        unknownCount =
            moves
                |> List.filter (\m -> m.to == ZHand && m.player == ctx.players.red && List.isEmpty m.cards)
                |> List.map .count
                |> List.sum
    in
    -- Not in the Setup: a mulligan's redraw is logged without its cards, and that
    -- clears up as the game goes on.
    if unknownCount > 0 && not ctx.isSetup then
        [ { line = 0
          , message =
                String.fromInt unknownCount
                    ++ " unknown card(s) went into "
                    ++ ctx.players.red
                    ++ "'s hand, but their own cards are always shown: a line is probably credited to the wrong player."
          }
        ]

    else
        []


-- CHOICES: WHICH COPY OF A SAME-NAME POKÉMON A LINE MEANS
--
-- "X took 60 damage" names a card, not a Pokémon. With two copies of X in play
-- the log doesn't say which; Enrich picks one (its guess) and records the
-- ambiguity as a ChoicePoint so the user can pick the other.


type TargetKind
    = -- Looks at the board as it is at that line (evolve, knock out, switch in...).
      AtLine
    | -- Looks at the board after the whole group (damage, attach...).
      AfterGroup


{-| The Pokémon a line names that could be one of several same-name copies:
(role, player, card, kind, bench-only). -}
type alias RoleInfo =
    { role : Int
    , player : String
    , card : CardRef
    , kind : TargetKind
    , where_ : Where
    , -- The cards the Pokémon must hold (attached or underneath) for the line to
      -- make sense, e.g. what a discard line says was discarded from it.
      mustHold : List CardRef
    , -- For a knock out: the cards listed as discarded. Everything attached to the
      -- Pokémon that was knocked out must be among them.
      coveredBy : Maybe (List CardRef)
    , -- Damage the Pokémon must carry for the line to make sense (counters moved
      -- off it).
      minDamage : Int
    , -- A copy it cannot be: counters are moved to a different Pokémon.
      exclude : Maybe InstanceId
    , -- A promotion: not the copy that just retreated or switched out (retreat and
      -- promote are one unit).
      notJustMoved : Bool
    , -- For a devolve: the card it devolves to, which must be right under the
      -- Pokémon's top card.
      devolvesTo : Maybe CardRef
    }


{-| Where on the board the line says the Pokémon is. -}
type Where
    = Anywhere
    | ActiveOnly
    | BenchOnly


{-| The lines' Pokémon that could be one of several same-name copies, and what
the line itself tells us about which copy it can be. `listed` is the cards listed
under the line. Only the copies that fit are real candidates: an attach "in the
Active Spot" can only be the Active copy, a discard of a card can only be from a
copy that holds it. -}
roleInfos : Maybe String -> Where -> List CardRef -> List CardRef -> Action -> List RoleInfo
roleInfos defenderOwner countersAt groupListed listed action =
    let
        info role ref kind where__ =
            { role = role, player = ref.player, card = ref.card, kind = kind, where_ = where__, mustHold = [], coveredBy = Nothing, minDamage = 0, exclude = Nothing, notJustMoved = False, devolvesTo = Nothing }

        holding cards i =
            { i | mustHold = cards }

        positional position =
            case position of
                ActiveSpot ->
                    ActiveOnly

                BenchSpot ->
                    BenchOnly

                StadiumSpot ->
                    Anywhere
    in
    case action of
        Attached a ->
            [ info 0 a.target AfterGroup (positional a.position) ]

        Evolved e ->
            [ info 0 { player = e.player, card = e.from, instance = Nothing } AtLine (positional e.position) ]

        -- The Pokémon being swapped out (the old card names it).
        Transformed t ->
            [ info 0 { player = t.player, card = t.from, instance = Nothing } AtLine (positional t.position) ]

        -- The attack's main damage hits the Defending (Active) Pokémon.
        Devolved d ->
            [ (\i -> { i | devolvesTo = Just d.to }) (info 0 { player = d.owner, card = d.from, instance = Nothing } AtLine (positional d.position)) ]

        UsedAttack u ->
            case u.target of
                Just t ->
                    [ info 1 t.defender AfterGroup ActiveOnly ]

                Nothing ->
                    []

        KnockedOut k ->
            [ (\i -> { i | coveredBy = Just groupListed }) (info 0 k.pokemon AtLine Anywhere) ]

        -- Under an attack that names its (Active) defender, the defender's damage is
        -- already in the attack line, so a further "took N damage" on the
        -- defender's side is an extra hit: on a Benched Pokémon.
        TookDamage d ->
            [ info 0
                d.pokemon
                AfterGroup
                (if defenderOwner == Just d.pokemon.player then
                    BenchOnly

                 else
                    Anywhere
                )
            ]

        PoisonCheckupDamage d ->
            [ info 0 d.pokemon AfterGroup ActiveOnly ]

        HealedDamage d ->
            -- only a copy that has that much damage can be healed
            [ (\i -> { i | minDamage = d.amount }) (info 0 d.pokemon AfterGroup Anywhere) ]

        PlacedDamageCounters d ->
            [ info 0 d.pokemon AfterGroup countersAt ]

        MovedDamageCounters d ->
            [ (\i -> { i | minDamage = d.count * 10 }) (info 0 d.from AfterGroup Anywhere)
            , (\i -> { i | exclude = d.from.instance }) (info 1 d.to AfterGroup Anywhere)
            ]

        MovedToActive m ->
            [ (\i -> { i | notJustMoved = True }) (info 0 m.pokemon AtLine BenchOnly) ]

        Switched sw ->
            [ (\i -> { i | notJustMoved = True }) (info 0 { player = sw.player, card = sw.from, instance = Nothing } AtLine BenchOnly) ]

        CardDiscardedFrom d ->
            [ holding [ d.card ] (info 0 d.pokemon AtLine Anywhere) ]

        NCardsDiscardedFrom d ->
            [ holding listed (info 0 d.pokemon AtLine Anywhere) ]

        _ ->
            []


roleInstance : Int -> Action -> Maybe InstanceId
roleInstance role action =
    case ( role, action ) of
        ( 0, Attached a ) ->
            a.target.instance

        ( 0, Evolved e ) ->
            e.instance

        ( 0, Devolved d ) ->
            d.instance

        ( 0, Transformed t ) ->
            t.instance

        ( 1, UsedAttack u ) ->
            u.target |> Maybe.andThen (\t -> t.defender.instance)

        ( 0, KnockedOut k ) ->
            k.pokemon.instance

        ( 0, TookDamage d ) ->
            d.pokemon.instance

        ( 0, PoisonCheckupDamage d ) ->
            d.pokemon.instance

        ( 0, HealedDamage d ) ->
            d.pokemon.instance

        ( 0, PlacedDamageCounters d ) ->
            d.pokemon.instance

        ( 0, MovedDamageCounters d ) ->
            d.from.instance

        ( 1, MovedDamageCounters d ) ->
            d.to.instance

        ( 0, MovedToActive m ) ->
            m.pokemon.instance

        ( 0, Switched sw ) ->
            sw.fromInstance

        ( 0, CardDiscardedFrom d ) ->
            d.pokemon.instance

        ( 0, NCardsDiscardedFrom d ) ->
            d.pokemon.instance

        _ ->
            Nothing


setRoleInstance : Int -> InstanceId -> Action -> Action
setRoleInstance role iid action =
    let
        set ref =
            { ref | instance = Just iid }
    in
    case ( role, action ) of
        ( 0, Attached a ) ->
            Attached { a | target = set a.target }

        ( 0, Evolved e ) ->
            Evolved { e | instance = Just iid }

        ( 0, Devolved d ) ->
            Devolved { d | instance = Just iid }

        ( 0, Transformed t ) ->
            Transformed { t | instance = Just iid }

        ( 1, UsedAttack u ) ->
            UsedAttack { u | target = u.target |> Maybe.map (\t -> { t | defender = set t.defender }) }

        ( 0, KnockedOut k ) ->
            KnockedOut { pokemon = set k.pokemon }

        ( 0, TookDamage d ) ->
            TookDamage { d | pokemon = set d.pokemon }

        ( 0, PoisonCheckupDamage d ) ->
            PoisonCheckupDamage { d | pokemon = set d.pokemon }

        ( 0, HealedDamage d ) ->
            HealedDamage { d | pokemon = set d.pokemon }

        ( 0, PlacedDamageCounters d ) ->
            PlacedDamageCounters { d | pokemon = set d.pokemon }

        ( 0, MovedDamageCounters d ) ->
            MovedDamageCounters { d | from = set d.from }

        ( 1, MovedDamageCounters d ) ->
            MovedDamageCounters { d | to = set d.to }

        ( 0, MovedToActive m ) ->
            MovedToActive { pokemon = set m.pokemon }

        ( 0, Switched sw ) ->
            Switched { sw | fromInstance = Just iid }

        ( 0, CardDiscardedFrom d ) ->
            CardDiscardedFrom { d | pokemon = set d.pokemon }

        ( 0, NCardsDiscardedFrom d ) ->
            NCardsDiscardedFrom { d | pokemon = set d.pokemon }

        _ ->
            action


{-| Write the user's choices into the group's lines, so resolution keeps them
(an instance that is already set is never overwritten). Keys are (line, role). -}
applyChoices : Context -> ActionGroup -> ActionGroup
applyChoices ctx group =
    let
        choices =
            ctx.groupChoices

        -- A saved choice for a Pokémon that is no longer in play (the log was read
        -- differently when it was made) means nothing now: the guess stands.
        inPlay iid =
            List.member iid (Instances.instancesOf ctx.instances ctx.players.red)
                || List.member iid (Instances.instancesOf ctx.instances ctx.players.blue)

        applyAt line action =
            Dict.foldl
                (\( l, role ) iid acc ->
                    if l == line && inPlay iid then
                        setRoleInstance role iid acc

                    else
                        acc
                )
                action
                choices
    in
    { group
        | action = applyAt 0 group.action
        , details = List.indexedMap (\i d -> { d | action = applyAt (i + 1) d.action }) group.details
    }


{-| The ambiguous targets of an enriched group. `guessed` is the group resolved
without the user's choices, `group` with them; `lineStates` is the board before
each line and `post` after the whole group. -}
choicePointsOf : Context -> ActionGroup -> ActionGroup -> InstanceState -> List InstanceState -> List Action.ChoicePoint
choicePointsOf ctx guessed group post lineStates =
    let
        actionsOf g =
            g.action :: List.map .action g.details

        listedOf g =
            [] :: List.map listedCards g.details

        pairs =
            List.map3 (\a b l -> ( a, b, l )) (actionsOf guessed) (actionsOf group) (listedOf group)
    in
    let
        soleHolders =
            soleHoldersOf ctx group

        newestCopy =
            hasTarget CardKnowledge.NewestCopy group

        onePokemon =
            hasTarget CardKnowledge.OnePokemon group

        -- "X took 110 damage" / "put 4 damage counters on X" lines as many as there
        -- are copies of X in play, all for the same amount: every copy is hit exactly once, so which line is
        -- which copy changes nothing (unless the user already chose).
        -- The copies a hit can land on: only the Bench when the attack says "your
        -- opponent's Benched Pokémon" (Phantom Dive), only the Active Spot for an
        -- Active-only effect, otherwise every copy in play.
        hittableCopies line info =
            let
                state =
                    lineStates |> List.drop line |> List.head |> Maybe.withDefault ctx.instances
            in
            case countersWhereOf group of
                BenchOnly ->
                    List.length (benchOf state info.player info.card.id)

                ActiveOnly ->
                    activeOf state info.player info.card.id |> Maybe.map (\_ -> 1) |> Maybe.withDefault 0

                Anywhere ->
                    copiesInPlay ctx info.player info.card.id

        identicalHitsOnAllCopies line info action =
            case action of
                TookDamage { pokemon, amount } ->
                    let
                        sameHit a =
                            case a of
                                TookDamage h ->
                                    h.pokemon.player == pokemon.player && h.pokemon.card.id == pokemon.card.id && h.amount == amount

                                _ ->
                                    False

                        hits =
                            List.length (List.filter (\( _, a, _ ) -> sameHit a) pairs)
                    in
                    not (Dict.member ( line, info.role ) ctx.groupChoices)
                        && copiesInPlay ctx pokemon.player pokemon.card.id >= 2
                        && hits >= copiesInPlay ctx pokemon.player pokemon.card.id

                PlacedDamageCounters { pokemon, count } ->
                    let
                        sameHit a =
                            case a of
                                PlacedDamageCounters h ->
                                    h.pokemon.player == pokemon.player && h.pokemon.card.id == pokemon.card.id && h.count == count

                                _ ->
                                    False

                        hits =
                            List.length (List.filter (\( _, a, _ ) -> sameHit a) pairs)
                    in
                    not (Dict.member ( line, info.role ) ctx.groupChoices)
                        && hittableCopies line info >= 2
                        && hits >= hittableCopies line info

                _ ->
                    False

        -- An attach to a Pokémon that an earlier line of the group was attached to.
        laterAttachToSame line action =
            case action of
                Attached { target } ->
                    pairs
                        |> List.take line
                        |> List.any
                            (\( _, earlier, _ ) ->
                                case earlier of
                                    Attached e ->
                                        e.target.player == target.player && e.target.card.id == target.card.id

                                    _ ->
                                        False
                            )

                _ ->
                    False

        isAttach action =
            case action of
                Attached _ ->
                    True

                _ ->
                    False
    in
    let
        -- Cards attached by earlier lines of this same group: a Pokémon that has
        -- just been given one is no longer the same as its identical twin.
        earlierAttachments line iid =
            pairs
                |> List.take line
                |> List.filterMap
                    (\( _, finalAction, _ ) ->
                        case finalAction of
                            Attached { item, target } ->
                                if target.instance == Just iid then
                                    Just item

                                else
                                    Nothing

                            _ ->
                                Nothing
                    )

        ctxAfterEarlierLines line =
            { ctx | attachedCards = \iid -> ctx.attachedCards iid ++ earlierAttachments line iid }
    in
    pairs
        |> List.indexedMap
            (\line ( guessAction, finalAction, listed ) ->
                let
                    now =
                        lineStates |> List.drop line |> List.head |> Maybe.withDefault ctx.instances
                in
                roleInfos (defenderOwnerOf group.action) (countersWhereOf group) (listedInGroup group) listed finalAction
                    |> List.map (notOnItsHolder soleHolders line finalAction)
                    |> List.filter (\info -> not (line > 0 && isOwnDiscard group.action finalAction info))
                    |> List.filter (\_ -> not (newestCopy && isAttach finalAction))
                    |> List.filter (\_ -> not (onePokemon && laterAttachToSame line finalAction))
                    |> List.filter (\info -> not (identicalHitsOnAllCopies line info finalAction))
                    |> List.filterMap (choicePoint (ctxAfterEarlierLines line) line now post guessAction finalAction)
            )
        |> List.concat


{-| Where the damage counters an attack places go, when the card table knows
(Alakazam's Powerful Hand: the Active Pokémon; Dragapult ex's Phantom Dive: the
Bench); otherwise anywhere. -}
countersWhereOf : ActionGroup -> Where
countersWhereOf group =
    if hasTarget CardKnowledge.CountersOnActive group then
        ActiveOnly

    else if hasTarget CardKnowledge.CountersOnBench group then
        BenchOnly

    else
        Anywhere


{-| The player whose Active Pokémon an attack names as its defender. -}
defenderOwnerOf : Action -> Maybe String
defenderOwnerOf action =
    case action of
        UsedAttack { target } ->
            target |> Maybe.map (\t -> t.defender.player)

        _ ->
            Nothing


{-| The receiving Pokémon of a moved energy cannot be the only one that holds it. -}
notOnItsHolder : Dict Int InstanceId -> Int -> Action -> RoleInfo -> RoleInfo
notOnItsHolder soleHolders line action info =
    case ( action, info.role ) of
        ( Attached _, 0 ) ->
            case Dict.get line soleHolders of
                Just holder ->
                    { info | exclude = Just holder }

                Nothing ->
                    info

        _ ->
            info


{-| A discard listed under a knock out or a retreat is that Pokémon's own (its
attachments, or its retreat cost): the line itself says which copy, so there is
nothing to choose. -}
isOwnDiscard : Action -> Action -> RoleInfo -> Bool
isOwnDiscard topAction lineAction info =
    let
        isDiscard =
            case lineAction of
                CardDiscardedFrom _ ->
                    True

                NCardsDiscardedFrom _ ->
                    True

                _ ->
                    False

        sameAs player card =
            player == info.player && card.id == info.card.id
    in
    isDiscard
        && (case topAction of
                KnockedOut { pokemon } ->
                    sameAs pokemon.player pokemon.card

                Retreated { player, card } ->
                    sameAs player card

                _ ->
                    False
           )


choicePoint : Context -> Int -> InstanceState -> InstanceState -> Action -> Action -> RoleInfo -> Maybe Action.ChoicePoint
choicePoint ctx line now post guessAction finalAction info =
    let
        state =
            case info.kind of
                AtLine ->
                    now

                AfterGroup ->
                    post

        activeId =
            activeOf state info.player info.card.id

        benchIds =
            Instances.benchIds state info.player

        positioned =
            case info.where_ of
                Anywhere ->
                    List.filterMap identity [ activeId ] ++ benchOf state info.player info.card.id

                ActiveOnly ->
                    List.filterMap identity [ activeId ]

                BenchOnly ->
                    benchOf state info.player info.card.id

        holdsAny iid =
            List.any
                (\c ->
                    List.any (\a -> a.name == c.name) (ctx.attachedCards iid)
                        || List.any (\p -> p.id == c.id) (Instances.preEvolutions state iid)
                )
                info.mustHold

        -- Every card the line says was discarded must have come from the copy.
        holdsAll iid =
            subsetOf info.mustHold (ctx.attachedCards iid ++ Instances.preEvolutions state iid)

        -- Only the copies that can fit what the line says are candidates.
        holdingCopies =
            if List.isEmpty info.mustHold then
                positioned

            else
                case List.filter holdsAll positioned of
                    _ :: _ as fitting ->
                        fitting

                    [] ->
                        case List.filter holdsAny positioned of
                            [] ->
                                positioned

                            fitting ->
                                fitting

        damaged =
            if info.minDamage <= 0 then
                holdingCopies

            else
                case List.filter (\iid -> ctx.damageOf iid >= info.minDamage) holdingCopies of
                    [] ->
                        holdingCopies

                    enough ->
                        enough

        devolvable =
            case info.devolvesTo of
                Nothing ->
                    damaged

                Just toCard ->
                    case List.filter (\iid -> (Instances.preEvolutions state iid |> List.head |> Maybe.map .id) == Just toCard.id) damaged of
                        [] ->
                            damaged

                        matching ->
                            matching

        notExcluded =
            (case info.exclude of
                Nothing ->
                    devolvable

                Just other ->
                    List.filter (\iid -> iid /= other) devolvable
            )
                |> notJustMoved

        -- The copy that just retreated or switched out is not the one promoted
        -- (unless it is the only one there is).
        notJustMoved copies_ =
            case ( info.notJustMoved, Dict.get ( info.player, info.card.id ) state.lastMoved ) of
                ( True, Just moved ) ->
                    case List.filter (\iid -> iid /= moved) copies_ of
                        [] ->
                            copies_

                        others ->
                            others

                _ ->
                    copies_

        copies =
            case info.coveredBy of
                Nothing ->
                    notExcluded

                Just listedCards_ ->
                    fittingKnockOut ctx.attachedCards (Instances.preEvolutions state) listedCards_ holdingCopies

        slotOf iid =
            if Just iid == activeId then
                "Active"

            else
                "Bench "
                    ++ String.fromInt
                        (1
                            + (benchIds
                                |> List.indexedMap Tuple.pair
                                |> List.filter (\( _, i ) -> i == iid)
                                |> List.head
                                |> Maybe.map Tuple.first
                                |> Maybe.withDefault 0
                              )
                        )

        decided =
            Dict.member ( line, info.role ) ctx.groupChoices
    in
    case ( copies, roleInstance info.role finalAction ) of
        ( _ :: _ :: _, Just chosen ) ->
            let
                guess =
                    roleInstance info.role guessAction |> Maybe.withDefault chosen

                -- Copies that are interchangeable (both benched, evolved from the
                -- same cards, holding the same cards, with the same damage) are one
                -- option: it makes no difference which is meant.
                signature iid =
                    ( iid == Maybe.withDefault -1 activeId
                    , ( List.map .name (Instances.preEvolutions state iid)
                      , List.sort (List.map .name (ctx.attachedCards iid))
                      , ctx.damageOf iid
                      )
                    )

                distinct =
                    List.foldl
                        (\iid acc ->
                            if List.any (\kept -> signature kept == signature iid) acc then
                                -- Keep showing whichever of the equal ones is in effect.
                                if iid == chosen || iid == guess then
                                    List.map (\kept -> if signature kept == signature iid then iid else kept) acc

                                else
                                    acc

                            else
                                acc ++ [ iid ]
                        )
                        []
                        copies
            in
            case distinct of
                _ :: _ :: _ ->
                    Just
                        { line = line
                        , role = info.role
                        , player = info.player
                        , card = info.card
                        , candidates = List.map (\iid -> { instance = iid, slot = slotOf iid, attached = List.length (ctx.attachedCards iid) }) distinct
                        , guess = guess
                        , chosen = chosen
                        , decided = decided
                        , label = "Which " ++ info.card.name ++ "?"
                        }

                _ ->
                    Nothing

        _ ->
            Nothing



-- GROUPING


{-| Split a section's lines into action groups, then stitch back together the
lines the log scatters across top-level entries but that describe one event:

  - the two halves of a Legendary Stadium are one placement
  - a prize taken ("X took N Prize cards.") is followed by one top-level "added to hand" line per card
  - a knock out is followed by top-level discard lines for the cards that were
    attached to (or under) the knocked out Pokémon
  - an attack that also hits a Benched Pokémon (see CardKnowledge) is followed by
    a top-level "took N damage" line for that hit

Always use this, not `Action.groupLines`, so group numbers agree everywhere.
-}
groupSection : List ReplayLine -> List ActionGroup
groupSection lines =
    Action.groupLines lines
        |> List.foldl
            (\g acc ->
                case g.action of
                    TookPrize _ ->
                        -- "added to hand" lines that came BEFORE the prize line
                        let
                            ( withEarlier, rest ) =
                                pullEarlierPrizeLines g acc
                        in
                        withEarlier :: rest

                    _ ->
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
        |> gatherLatePrizeCards


{-| Some logs put the "added to hand" lines of a prize before its "took N Prize
cards" line. Take the run of them directly before it (same player, at most the
number taken) back into the prize group. `acc` is the groups so far, latest first. -}
pullEarlierPrizeLines : ActionGroup -> List ActionGroup -> ( ActionGroup, List ActionGroup )
pullEarlierPrizeLines prize acc =
    case prize.action of
        TookPrize { player, count } ->
            let
                isEarlierLine g =
                    case g.action of
                        CardAddedToHand a ->
                            a.player == player && List.isEmpty g.details

                        _ ->
                            False

                taken =
                    acc |> List.take count |> takeWhileList isEarlierLine

                asDetail g =
                    { raw = g.raw, action = g.action, bullets = [] }
            in
            ( { prize | details = List.map asDetail (List.reverse taken) ++ prize.details }
            , List.drop (List.length taken) acc
            )

        _ ->
            ( prize, acc )


takeWhileList : (a -> Bool) -> List a -> List a
takeWhileList pred list =
    case list of
        x :: rest ->
            if pred x then
                x :: takeWhileList pred rest

            else
                []

        [] ->
            []


{-| A prize taken ("took 3 Prize cards") is sometimes followed, after other
events (a knock out, say), by its remaining "added to hand" lines. Each such line
goes back into the group that took the prize. -}
gatherLatePrizeCards : List ActionGroup -> List ActionGroup
gatherLatePrizeCards groups =
    let
        addedCount g =
            g.details
                |> List.filter
                    (\d ->
                        case d.action of
                            CardAddedToHand _ ->
                                True

                            _ ->
                                False
                    )
                |> List.length

        -- ( prize group index, player, how many lines it still waits for )
        ( _, moved ) =
            List.foldl
                (\( i, g ) ( open, assigned ) ->
                    case g.action of
                        TookPrize { player, count } ->
                            ( if count - addedCount g > 0 then
                                open ++ [ ( i, player, count - addedCount g ) ]

                              else
                                open
                            , assigned
                            )

                        CardAddedToHand { player } ->
                            if List.isEmpty g.details then
                                case List.filter (\( _, p, n ) -> p == player && n > 0) open of
                                    ( target, _, _ ) :: _ ->
                                        ( List.map
                                            (\( j, p, n ) ->
                                                if j == target then
                                                    ( j, p, n - 1 )

                                                else
                                                    ( j, p, n )
                                            )
                                            open
                                        , assigned ++ [ ( i, target ) ]
                                        )

                                    [] ->
                                        ( open, assigned )

                            else
                                ( open, assigned )

                        _ ->
                            ( open, assigned )
                )
                ( [], [] )
                (List.indexedMap Tuple.pair groups)

        movedIndexes =
            List.map Tuple.first moved

        asDetail g =
            { raw = g.raw, action = g.action, bullets = [] }

        lateLinesFor target =
            moved
                |> List.filter (\( _, t ) -> t == target)
                |> List.filterMap (\( i, _ ) -> groups |> List.drop i |> List.head |> Maybe.map asDetail)
    in
    groups
        |> List.indexedMap Tuple.pair
        |> List.filter (\( i, _ ) -> not (List.member i movedIndexes))
        |> List.map (\( i, g ) -> { g | details = g.details ++ lateLinesFor i })


{-| If `g` belongs inside `prev`, `prev` with `g` added as a detail. -}
absorb : ActionGroup -> ActionGroup -> Maybe ActionGroup
absorb prev g =
    case ( prev.action, g.action ) of
        -- The extra hit of an attack that also damages another Pokémon of the opponent
        -- (Shadow Bullet, Cruel Arrow, Night Joker) is logged as a line of its own right
        -- after the attack. The defender's own damage and weakness are on the attack line
        -- itself, so a separate "took N damage" on the opponent's side is that extra hit.
        -- (Recoil is on the attacker's own side, and Poison and Burn come at the checkup.)
        ( UsedAttack { attacker }, TookDamage { pokemon } ) ->
            if pokemon.player /= attacker.player then
                Just { prev | details = prev.details ++ [ { raw = g.raw, action = g.action, bullets = [] } ] }

            else
                Nothing

        -- The two halves of a Legendary Stadium: "attached (half 2) to (half 1)"
        -- is followed by "played (half 1) to the Stadium spot", and whatever that
        -- replaces is discarded after. One event.
        ( PlayedStadium a, PlayedStadium b ) ->
            if CardKnowledge.isPairedStadium a.card.name && a.card.name == b.card.name && a.player == b.player && List.isEmpty prev.details then
                Just { prev | details = { raw = g.raw, action = g.action, bullets = [] } :: g.details }

            else
                Nothing

        ( TookPrize taker, CardAddedToHand added ) ->
            if taker.player /= added.player then
                -- Credited to the other player: it belongs to that player's own
                -- prize group; the prize pairing pass moves it there.
                Nothing

            else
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


hasTarget : CardKnowledge.Target -> ActionGroup -> Bool
hasTarget target group =
    List.member target (CardKnowledge.targetsOf group)


has : CardKnowledge.Rule -> ActionGroup -> Bool
has rule group =
    List.member rule (CardKnowledge.rulesOf group)


{-| Cards shuffled into the deck come from the discard pile, not the hand. -}
isDiscardShuffleGroup : ActionGroup -> Bool
isDiscardShuffleGroup =
    has CardKnowledge.ShufflesFromDiscard


{-| Cards moved to the hand come off the board (a Pokémon and its attachments). -}
isBoardReturnGroup : ActionGroup -> Bool
isBoardReturnGroup =
    has CardKnowledge.ReturnsFromBoardToHand


{-| Attached energy is moved from another of the player's Pokémon. -}
isBoardAttachGroup : ActionGroup -> Bool
isBoardAttachGroup group =
    has CardKnowledge.AttachesFromBoard group


{-| ...and specifically from the Active Pokémon (the attacker a Handheld Fan
reacts to). -}
isActiveAttachGroup : ActionGroup -> Bool
isActiveAttachGroup =
    hasTarget CardKnowledge.FromActive


{-| The cards discarded come off the deck, not the hand. -}
isDeckDiscardGroup : ActionGroup -> Bool
isDeckDiscardGroup =
    has CardKnowledge.DiscardsFromDeck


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
                                    -- The Pokémon shuffling itself away (Abra's
                                    -- Teleporter): named on the line itself.
                                    (info.card |> Maybe.map (\c -> c.id == cardId) |> Maybe.withDefault False)
                                        || (info.card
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
                                           )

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
    , deckDiscard : Bool
    , benchShuffle : Bool
    , boardAttach : Bool
    , activeAttach : Bool
    , line : Int
    , attachSources : Dict Int InstanceId
    , boardReturn : Bool
    , deckShufflePlayers : List String
    , -- The Pokémon in play that discards itself (DiscardsFromBoard), when it is the one using the ability.
      boardDiscard : Maybe String
    , deckFromDiscard : Bool
    , -- the Pokémon "drawn and played" into play come from the discard pile (PlaysFromDiscard)
      playFromDiscard : Bool
    , -- the discards come from the player's own hand (DiscardsFromHand), whatever else is known
      handDiscard : Bool
    , -- playing the card also discards a second copy from the hand (PlaysTwoCopies)
      playsTwoCopies : Bool
    , isStadium : Bool
    , fromPrizes : Bool
    , abilityCardId : Maybe String
    , attacker : Maybe InstanceId
    }


movesForGroup : Context -> ActionGroup -> List Move
movesForGroup ctx group =
    let
        ability =
            -- a card known to shuffle itself in from the discard pile (Caretaker) is a Trainer, not a Pokémon's ability
            isPokemonAbilityGroup group && not (isDiscardShuffleGroup group)

        -- Attached items and evolution cards come from the deck when the group shuffles the deck (a search effect:
        -- Joltik, Crispin) or "their cards" (the revealed cards put back or on the bottom: Ruler's
        -- Roar, Metal Maker). No card list is needed: the log's own shuffle line says it.
        deckShufflePlayers =
            group.details
                |> List.filterMap
                    (\d ->
                        case d.action of
                            ShuffledDeck { player } ->
                                Just player

                            ShuffledCards { player } ->
                                Just player

                            _ ->
                                Nothing
                    )

        flags =
            { ability = ability
            , discardShuffle = isDiscardShuffleGroup group
            , discardAttach = isDiscardAttachGroup group
            , boardAttach = isBoardAttachGroup group
            , activeAttach = isActiveAttachGroup group
            , line = 0
            , attachSources = attachSourcesOf ctx group
            , boardReturn = isBoardReturnGroup group
            , deckDiscard = isDeckDiscardGroup group
            , benchShuffle = has CardKnowledge.ShufflesOpponentBench group
            , opponentDiscard =
                if isOpponentHandDiscardGroup group then
                    topPlayer group |> Maybe.map (otherPlayerName ctx)

                else
                    Nothing
            , deckShufflePlayers = deckShufflePlayers
            , boardDiscard =
                if has CardKnowledge.DiscardsFromBoard group then
                    pokemonAbilityPlayedCardId group

                else
                    Nothing
            , deckFromDiscard = has CardKnowledge.PutsOnDeckFromDiscard group
            , playFromDiscard = has CardKnowledge.PlaysFromDiscard group
            , handDiscard = has CardKnowledge.DiscardsFromHand group
            , playsTwoCopies = has CardKnowledge.PlaysTwoCopies group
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

        comboParts =
            CardKnowledge.comboPartsOf group

        detailMoves i detail =
            actionMoves ctx (comboLineFlags comboParts group.details i { flags | line = i + 1 }) False (detailCards detail) detail.action
    in
    topMoves ++ List.concat (List.indexedMap detailMoves group.details) ++ unlistedKnockOutCards ctx group


{-| A knock out discards everything attached, and the log lists it all. When it
lists less, the rest was kept back by an effect the log words in the NEXT group
(Huntail's Diver's Catch puts the Energy into the hand "instead of the discard
pile": "moved N cards to their hand", listing them). Those cards do leave the
Pokémon, so they go to the discard pile for now and that next line moves them
on. Only cards the next group names count: any other shortfall is a copy mix-up
in what we think is attached, not something the log omitted. -}
unlistedKnockOutCards : Context -> ActionGroup -> List Move
unlistedKnockOutCards ctx group =
    case group.action of
        KnockedOut { pokemon } ->
            case keptAfterKnockOut ctx group of
                [] ->
                    []

                kept ->
                    [ mkMove pokemon.player kept (List.length kept) (refZone ctx pokemon) ZDiscard True ]

        _ ->
            []


{-| The cards attached to the Pokémon of a knock out group that the knock out does
not list but the next group moves to the hand (matched by card id, one for one). -}
keptAfterKnockOut : Context -> ActionGroup -> List CardRef
keptAfterKnockOut ctx group =
    case ( group.action, ctx.nextGroup ) of
        ( KnockedOut { pokemon }, Just next ) ->
            case pokemon.instance of
                Just iid ->
                    let
                        takeListed listed attached =
                            case listed of
                                [] ->
                                    attached

                                c :: rest ->
                                    takeListed rest (removeFirstWhere (\a -> a.id == c.id) attached)

                        unlisted =
                            takeListed (listedInGroup group) (ctx.attachedCards iid)

                        movedToHandNext =
                            next.details
                                |> List.concatMap
                                    (\d ->
                                        case d.action of
                                            MovedToHand { player, card } ->
                                                if player == pokemon.player then
                                                    maybeToList card ++ listedCards d

                                                else
                                                    []

                                            _ ->
                                                []
                                    )
                    in
                    List.foldl
                        (\c ( pool, acc ) ->
                            case splitFirst (\p -> p.id == c.id) pool of
                                ( Just _, rest ) ->
                                    ( rest, acc ++ [ c ] )

                                ( Nothing, _ ) ->
                                    ( pool, acc )
                        )
                        ( movedToHandNext, [] )
                        unlisted
                        |> Tuple.second

                Nothing ->
                    []

        _ ->
            []


removeFirstWhere : (a -> Bool) -> List a -> List a
removeFirstWhere pred list =
    case list of
        [] ->
            []

        x :: xs ->
            if pred x then
                xs

            else
                x :: removeFirstWhere pred xs



{-| Whether a detail line is one of the discards a combo hands out rule by rule. -}
isDiscardLine : DetailAction -> Bool
isDiscardLine detail =
    case detail.action of
        DiscardedCard _ ->
            True

        Discarded _ ->
            True

        _ ->
            False


{-| A combo is read line by line: the n-th discard line of the group follows the n-th discarding rule of the combo
(the last rule covers any further lines), so one group can discard from the hand and then from the deck. Without a
combo the group's rules apply to every line, as before. -}
comboLineFlags : List CardKnowledge.Rule -> List DetailAction -> Int -> Flags -> Flags
comboLineFlags parts details i flags =
    let
        discarding =
            List.filter (\r -> List.member r [ CardKnowledge.DiscardsFromHand, CardKnowledge.DiscardsFromOpponentHand, CardKnowledge.DiscardsFromDeck, CardKnowledge.DiscardsFromBoard ]) parts

        nth =
            details |> List.take i |> List.filter isDiscardLine |> List.length

        thisIsDiscard =
            details |> List.drop i |> List.head |> Maybe.map isDiscardLine |> Maybe.withDefault False

        rule =
            case List.drop nth discarding of
                r :: _ ->
                    Just r

                [] ->
                    List.head (List.reverse discarding)

        cleared =
            { flags | deckDiscard = False, handDiscard = False, boardDiscard = Nothing, opponentDiscard = Nothing }
    in
    if List.isEmpty discarding || not thisIsDiscard then
        flags

    else
        case rule of
            Just CardKnowledge.DiscardsFromDeck ->
                { cleared | deckDiscard = True }

            Just CardKnowledge.DiscardsFromBoard ->
                { cleared | boardDiscard = flags.boardDiscard }

            Just CardKnowledge.DiscardsFromOpponentHand ->
                { cleared | handDiscard = True, opponentDiscard = flags.opponentDiscard }

            _ ->
                { cleared | handDiscard = True }


{-| Where cards "drawn and played" into play come from: the deck, unless the card puts them there from the discard pile. -}
drawnFrom : Flags -> Zone
drawnFrom flags =
    if flags.playFromDiscard then
        ZDiscard

    else
        ZDeck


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
                |> List.filter (\iid -> ctx.attachmentCount iid card.name > 0)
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


{-| A Pokémon sending itself to the deck or discard pile with an ability leaves play,
from the Active Spot or the Bench (the ability user: the Active Pokémon if it is
this card, otherwise the first benched copy; a guess when there are several). -}
leavePlay : Context -> String -> CardRef -> Zone -> Move
leavePlay ctx player card to =
    let
        user =
            activeOf ctx.instances player card.id
                |> orElse (List.head (benchOf ctx.instances player card.id))

        move =
            mkMove player [ card ] 1 (user |> Maybe.map (instanceZone ctx player) |> Maybe.withDefault ZBench) to True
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
                    [ mkMove player [ card ] 1 (drawnFrom flags) (positionZone position) False ]

        DrewAndPlayed { player, count, position } ->
            [ mkMove player (if List.length bullets == count then bullets else []) count (drawnFrom flags) (positionZone position) False ]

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
            -- Not the top line: the second half of a Legendary Stadium.
            if isTop || CardKnowledge.isPairedStadium card.name then
                [ mkMove player [ card ] 1 ZHand ZStadium False ]

            else
                []

        PlayedTrainer { player, card } ->
            -- "played Academy at Night." with no card id, naming the Stadium
            -- already in play, is that Stadium's own effect being used, not a
            -- card leaving the hand.
            if isTop && card.id == card.name && ctx.stadiumName == Just card.name then
                []

            else if isTop && flags.boardDiscard == Just card.id then
                -- A Pokémon on the Bench using its own ability (logged as "played"): nothing leaves the hand.
                []

            else if isTop && flags.playsTwoCopies then
                -- "You must play 2 ... at once": the log shows one card, the other copy is discarded too.
                [ mkMove player [ card, card ] 2 ZHand ZDiscard False ]

            else
                [ mkMove player [ card ] 1 ZHand ZDiscard False ]

        Attached { player, item, position, target } ->
            if not isTop && flags.boardAttach then
                -- Moved from another of the player's Pokémon holding this card.
                [ mkMove player [ item ] 1 (attachSourceZone ctx flags player) (positionZone position) True ]

            else if not isTop && flags.discardAttach then
                [ mkMove player [ item ] 1 ZDiscard (positionZone position) True ]

            else if not isTop && List.member player flags.deckShufflePlayers then
                [ mkMove player [ item ] 1 ZDeck (positionZone position) True ]

            else
                [ mkMove player [ item ] 1 ZHand (positionZone position) False ]

        -- The evolved Pokémon comes from the hand; the card it evolved from goes
        -- underneath it, still in play but buried.
        Evolved { player, from, to, position } ->
            [ if not isTop && List.member player flags.deckShufflePlayers then
                mkMove player [ to ] 1 ZDeck (positionZone position) True

              else
                mkMove player [ to ] 1 ZHand (positionZone position) False
            , mkMove player [ from ] 1 (positionZone position) ZBuried False
            ]

        -- The top card comes off the Pokémon (the "moved to their hand" line that
        -- follows says where it goes): the card that was underneath is now the
        -- Pokémon, so it is no longer one of the buried cards.
        Devolved { owner, to } ->
            [ mkMove owner [ to ] 1 ZBuried ZUnknown False ]

        -- A swap in place: the new card comes from the deck or the discard pile
        -- into the slot, the old one goes back there. The Pokémon (instance, with
        -- its attached cards and damage) stays, so this is not a LeftPlay.
        Transformed { player, from, to, position, toDeck } ->
            let
                pile =
                    if toDeck then
                        ZDeck

                    else
                        ZDiscard
            in
            [ mkMove player [ to ] 1 pile (positionZone position) False
            , mkMove player [ from ] 1 (positionZone position) pile False
            ]

        Discarded { player, count } ->
            [ mkMove (Maybe.withDefault player flags.opponentDiscard)
                bullets
                count
                (if flags.deckDiscard then
                    ZDeck

                 else
                    ZHand
                )
                ZDiscard
                flags.deckDiscard
            ]

        DiscardedCard { player, card } ->
            if flags.boardDiscard == Just card.id && not isTop then
                -- The Pokémon in play itself: it leaves the board, not the hand.
                [ leavePlay ctx player card ZDiscard ]

            else if isTop then
                [ mkMove player [ card ] 1 ZHand ZDiscard False ]

            else if flags.handDiscard then
                [ mkMove player [ card ] 1 ZHand ZDiscard False ]

            else if flags.deckDiscard then
                -- Discarded off the top of the deck (Seek Inspiration).
                [ mkMove player [ card ] 1 ZDeck ZDiscard False ]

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

            else if ctx.handHasHidden player then
                -- A card of a hand we cannot see (an opponent's draws, a card of another
                -- printing): it may be one of the hidden cards. A discard is far more often
                -- from the hand than off the deck, and the deck-discarding cards are
                -- flagged (DiscardsFromDeck), so assume the hand.
                [ mkMove player [ card ] 1 ZHand ZDiscard False ]

            else
                -- The whole hand is known and the card is not in it, so it came off the deck.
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
            if flags.benchShuffle && not isTop then
                benchShuffleMoves ctx player cards

            else if flags.ability then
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
                            [ Maybe.map (\c -> leavePlay ctx player c ZDeck) self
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
            if flags.deckFromDiscard && not isTop then
                [ mkMove player [ card ] 1 ZDiscard ZDeck True ]

            else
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
    , retreated : Maybe ( String, String, InstanceId )
    , defenderOwner : Maybe String
    , listed : List CardRef
    , lineListed : List CardRef
    , attached : InstanceId -> List CardRef
    , damageOf : InstanceId -> Int
    , countersAt : Where
    , line : Int
    , soleHolders : Dict Int InstanceId
    , -- Energy attached in this group goes to the newest copy of the Pokémon.
      newestCopy : Bool
    , -- Every attach in this group goes to the same Pokémon.
      onePokemon : Bool
    }


resolveTargets : Context -> ActionGroup -> ( ActionGroup, ( InstanceState, List InstanceState ) )
resolveTargets ctx group =
    let
        -- Pass 1 finds where everyone ends up after the group. The Pokémon-moving
        -- actions (evolve, retreat, switch, promote, knock out) only look at the
        -- state as it is at that point in the group, so they resolve correctly
        -- with no knowledge of the end state. Pass 2 resolves everything else
        -- (damage, conditions...) against that end state.
        ( _, post, _ ) =
            resolveWith ctx ctx.instances group
    in
    let
        ( resolved, _, lineStates ) =
            resolveWith ctx post group
    in
    ( resolved, ( post, lineStates ) )


{-| Resolve every target in a group, stepping through its lines in order.
`post` is the board after the whole group. Returns the resolved group and the
board after applying it. -}
resolveWith : Context -> InstanceState -> ActionGroup -> ( ActionGroup, InstanceState, List InstanceState )
resolveWith ctx post group =
    let
        pre =
            ctx.instances

        topEnv =
            { pre = pre, post = post, now = pre, holds = \iid cardId -> ctx.attachmentCount iid cardId > 0, players = ctx.players, knockedOut = Nothing, retreated = Nothing, defenderOwner = defenderOwnerOf group.action, listed = listedInGroup group, lineListed = [], attached = ctx.attachedCards, damageOf = ctx.damageOf, countersAt = countersWhereOf group, line = 0, soleHolders = soleHoldersOf ctx group, newestCopy = hasTarget CardKnowledge.NewestCopy group, onePokemon = hasTarget CardKnowledge.OnePokemon group }

        topAction =
            resolveAction topEnv True 0 group.action

        afterTop =
            Instances.applyActionToInstances topAction pre

        -- Cards discarded under a retreat are its retreat cost, paid by the Pokémon
        -- that retreated.
        retreated =
            case topAction of
                Retreated { player, card, instance } ->
                    instance |> Maybe.map (\iid -> ( player, card.id, iid ))

                _ ->
                    Nothing

        -- Discards listed under a knock out belong to the knocked out Pokémon.
        knockedOut =
            case topAction of
                KnockedOut { pokemon } ->
                    pokemon.instance |> Maybe.map (\iid -> ( pokemon.player, pokemon.card.id, iid ))

                _ ->
                    Nothing

        folded =
            List.foldl
                (\detail { acc, now, counts, states } ->
                    let
                        key =
                            ordinalKey detail.action

                        n =
                            key |> Maybe.andThen (\k -> Dict.get k counts) |> Maybe.withDefault 0

                        -- With a group that gives everything to one Pokémon, a later attach
                        -- to the same card goes where the first one went.
                        linked =
                            case ( topEnv.onePokemon, detail.action ) of
                                ( True, Attached info ) ->
                                    if info.target.instance == Nothing then
                                        acc
                                            |> List.filterMap
                                                (\d ->
                                                    case d.action of
                                                        Attached earlier ->
                                                            if earlier.target.player == info.target.player && earlier.target.card.id == info.target.card.id then
                                                                earlier.target.instance

                                                            else
                                                                Nothing

                                                        _ ->
                                                            Nothing
                                                )
                                            |> List.head
                                            |> Maybe.map (\iid -> { detail | action = Attached { info | target = (\t -> { t | instance = Just iid }) info.target } })
                                            |> Maybe.withDefault detail

                                    else
                                        detail

                                _ ->
                                    detail

                        resolved =
                            { linked | action = resolveAction { topEnv | now = now, knockedOut = knockedOut, retreated = retreated, lineListed = listedCards detail, line = List.length acc + 1 } False n linked.action }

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
                    { acc = acc ++ [ resolved ], now = nextNow, counts = nextCounts, states = states ++ [ now ] }
                )
                { acc = [], now = afterTop, counts = Dict.empty, states = [ pre ] }
                group.details
    in
    ( { group | action = topAction, details = folded.acc }, folded.now, folded.states )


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


retreatedFor : Env -> Action.PokemonRef -> Maybe InstanceId
retreatedFor env pokemon =
    case env.retreated of
        Just ( player, cardId, iid ) ->
            if player == pokemon.player && cardId == pokemon.card.id then
                Just iid

            else
                Nothing

        Nothing ->
            Nothing


{-| Which copy was knocked out (the suggestion; the board is never rearranged to
fit it). Everything attached to a Pokémon is discarded with it, and the log
lists the discards, so a copy holding cards that aren't listed is unlikely to be
the one. The Active copy if it fits, else a benched one that does; if none fits
the Active copy. -}
knockedOutCopy : Env -> Action.PokemonRef -> Maybe InstanceId
knockedOutCopy env pokemon =
    let
        copies =
            List.filterMap identity [ activeOf env.now pokemon.player pokemon.card.id ]
                ++ benchOf env.now pokemon.player pokemon.card.id
    in
    case fittingKnockOut env.attached (Instances.preEvolutions env.now) env.listed copies of
        fitting :: _ ->
            Just fitting

        [] ->
            List.head copies


{-| The copies a knock out's discard list fits, best match first. A knocked out
Pokémon discards everything attached to it and everything under it, so the list
should be exactly that: the copies whose attached and underneath cards are all
listed and which hold everything listed are the match. Failing that (our idea of
what is under it can be incomplete), copies whose attached cards are all listed;
failing that, all copies. -}
fittingKnockOut : (InstanceId -> List CardRef) -> (InstanceId -> List CardRef) -> List CardRef -> List InstanceId -> List InstanceId
fittingKnockOut attachedOf underOf listed copies =
    let
        covered iid =
            subsetOf (attachedOf iid) listed

        exact iid =
            covered iid && subsetOf listed (attachedOf iid ++ underOf iid)
    in
    case List.filter exact copies of
        _ :: _ as matching ->
            matching

        [] ->
            case List.filter covered copies of
                _ :: _ as matching ->
                    matching

                [] ->
                    copies


{-| Is every card in `small` accounted for in `big` (counting copies)? -}
subsetOf : List CardRef -> List CardRef -> Bool
subsetOf small big =
    case small of
        [] ->
            True

        c :: rest ->
            case removeOne c big of
                Just remaining ->
                    subsetOf rest remaining

                Nothing ->
                    False


removeOne : CardRef -> List CardRef -> Maybe (List CardRef)
removeOne card list =
    case list of
        [] ->
            Nothing

        x :: rest ->
            if x.name == card.name then
                Just rest

            else
                removeOne card rest |> Maybe.map (\r -> x :: r)


{-| Every card the group's lines say were discarded. -}
listedInGroup : ActionGroup -> List CardRef
listedInGroup group =
    List.concatMap
        (\d ->
            case d.action of
                CardDiscardedFrom { card } ->
                    [ card ]

                NCardsDiscardedFrom _ ->
                    listedCards d

                _ ->
                    []
        )
        group.details
        ++ (case group.action of
                CardDiscardedFrom { card } ->
                    [ card ]

                _ ->
                    []
           )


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

                    else if env.defenderOwner == Just pokemon.player && not (List.isEmpty (benchOf env.post pokemon.player pokemon.card.id)) then
                        -- The defender's own damage is in the attack line, so this
                        -- is an extra hit on a Benched copy.
                        nthOrLast Instances.nthBenchInstance env.post pokemon n

                    else
                        nthOrLast Instances.nthInstance env.post pokemon n
            in
            TookDamage { pokemon = set target pokemon, amount = amount }

        PoisonCheckupDamage { pokemon, counters } ->
            PoisonCheckupDamage { pokemon = set (first env.post pokemon) pokemon, counters = counters }

        HealedDamage { pokemon, amount } ->
            let
                copies =
                    List.filterMap identity [ activeOf env.post pokemon.player pokemon.card.id ]
                        ++ benchOf env.post pokemon.player pokemon.card.id

                -- the copy that has the damage being healed
                damaged =
                    List.filter (\iid -> env.damageOf iid >= amount) copies
            in
            HealedDamage { pokemon = set (List.head damaged |> orElse (first env.post pokemon)) pokemon, amount = amount }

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
            let
                target =
                    case env.countersAt of
                        -- The Active Pokémon (Alakazam's Powerful Hand).
                        ActiveOnly ->
                            activeOf env.post pokemon.player pokemon.card.id
                                |> orElse (nthOrLast Instances.nthInstance env.post pokemon n)

                        -- The Benched Pokémon (Phantom Dive), the n-th copy for the
                        -- n-th line; the Active one only if none is benched.
                        BenchOnly ->
                            if List.isEmpty (benchOf env.post pokemon.player pokemon.card.id) then
                                nthOrLast Instances.nthBenchInstance env.post pokemon n

                            else
                                List.drop n (benchOf env.post pokemon.player pokemon.card.id)
                                    |> List.head
                                    |> orElse (List.head (List.reverse (benchOf env.post pokemon.player pokemon.card.id)))

                        Anywhere ->
                            nthOrLast Instances.nthBenchInstance env.post pokemon n
            in
            PlacedDamageCounters
                { player = player
                , pokemon = set target pokemon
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
            let
                copiesOf ref =
                    List.filterMap identity [ activeOf env.post ref.player ref.card.id ]
                        ++ benchOf env.post ref.player ref.card.id

                -- Counters can only be moved off a Pokémon that has that much
                -- damage; and they go to a different Pokémon than they came from.
                fromInstance =
                    case ref_fromPick of
                        Just iid ->
                            Just iid

                        Nothing ->
                            first env.post from

                ref_fromPick =
                    copiesOf from
                        |> List.filter (\iid -> env.damageOf iid >= count * 10)
                        |> List.head

                toInstance =
                    copiesOf to
                        |> List.filter (\iid -> Just iid /= (info.from.instance |> orElse fromInstance))
                        |> List.head
                        |> orElse (first env.post to)
            in
            MovedDamageCounters
                { player = player
                , count = count
                , from = set fromInstance from
                , to = set toInstance to
                }

        KnockedOut { pokemon } ->
            KnockedOut { pokemon = set (knockedOutCopy env pokemon) pokemon }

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
                activeCopy =
                    List.filterMap identity [ activeOf env.post info.target.player info.target.card.id ]

                benchCopies =
                    benchOf env.post info.target.player info.target.card.id

                ordered =
                    case info.position of
                        BenchSpot ->
                            benchCopies ++ activeCopy

                        _ ->
                            activeCopy ++ benchCopies

                -- A moved energy cannot be moved onto the one Pokémon that holds it.
                allowed =
                    case Dict.get env.line env.soleHolders of
                        Just holder ->
                            case List.filter (\iid -> iid /= holder) ordered of
                                [] ->
                                    ordered

                                others ->
                                    others

                        Nothing ->
                            ordered
            in
            Attached
                { info
                    | target =
                        set
                            (if env.newestCopy then
                                List.maximum allowed

                             else
                                List.head allowed
                            )
                            info.target
                }

        CardDiscardedFrom { card, pokemon } ->
            -- The knocked out Pokémon if this is part of its knock out, otherwise the
            -- copy that actually holds the card (Active, then the bench in order).
            let
                candidates =
                    List.filterMap identity [ activeOf env.now pokemon.player pokemon.card.id ]
                        ++ benchOf env.now pokemon.player pokemon.card.id

                holder =
                    candidates
                        |> List.filter (\iid -> env.holds iid card.name)
                        |> List.head
                        |> orElse (List.head candidates)
            in
            CardDiscardedFrom { card = card, pokemon = set (knockedOutFor env pokemon |> orElse (retreatedFor env pokemon) |> orElse holder) pokemon }

        NCardsDiscardedFrom { pokemon, count } ->
            -- The knocked out (or retreating) Pokémon if this is part of that,
            -- otherwise a copy that holds every card listed, Active first, and
            -- failing that the one that was Active.
            let
                copies =
                    List.filterMap identity [ activeOf env.pre pokemon.player pokemon.card.id ]
                        ++ benchOf env.pre pokemon.player pokemon.card.id

                holdsAll iid =
                    not (List.isEmpty env.lineListed)
                        && subsetOf env.lineListed (env.attached iid ++ Instances.preEvolutions env.pre iid)
            in
            NCardsDiscardedFrom
                { pokemon =
                    set
                        (knockedOutFor env pokemon
                            |> orElse (retreatedFor env pokemon)
                            |> orElse (copies |> List.filter holdsAll |> List.head)
                            |> orElse (activeOf env.pre pokemon.player pokemon.card.id |> orElse (first env.pre pokemon))
                        )
                        pokemon
                , count = count
                }

        -- Devolution devolves every evolved Pokémon of the opponent. Which copy a
        -- line is about is told by the card it devolves to: the one that has that
        -- card right below its top card. Copies already devolved earlier in the
        -- group are no longer the `from` card, so each is used once.
        Devolved info ->
            let
                copies =
                    case info.position of
                        BenchSpot ->
                            benchOf env.now info.owner info.from.id

                        _ ->
                            List.filterMap identity [ activeOf env.now info.owner info.from.id ]

                devolvesTo iid =
                    (Instances.preEvolutions env.now iid |> List.head |> Maybe.map .id) == Just info.to.id
            in
            Devolved
                { info
                    | instance =
                        fill
                            (List.filter devolvesTo copies |> List.head |> orElse (List.head copies))
                            info.instance
                }

        Transformed info ->
            Transformed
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
                    | fromInstance = fill (Instances.benchPromotion env.now info.player info.from.id) info.fromInstance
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
        ++ benchShuffleDetachments ctx group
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
                            if available taken preferred card.name > 0 then
                                Just preferred

                            else
                                playerInstances
                                    |> List.filter (\iid -> available taken iid card.name > 0)
                                    |> List.head
                    in
                    case holder of
                        Just iid ->
                            ( Dict.insert ( iid, card.name ) ((Dict.get ( iid, card.name ) taken |> Maybe.withDefault 0) + 1) taken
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
                        |> List.filter (\iid -> ctx.attachmentCount iid card.name - (Dict.get ( iid, card.name ) taken |> Maybe.withDefault 0) > 0)
                        |> List.head
            in
            case holder of
                Just iid ->
                    ( Dict.insert ( iid, card.name ) ((Dict.get ( iid, card.name ) taken |> Maybe.withDefault 0) + 1) taken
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


{-| The Pokémon (other than the receiving one) that could hold this attached card
and so be where a moved attachment came from, Active first when it's known to
come from the Active Pokémon. `taken` are cards already moved off earlier in the
same group. -}
attachHolders : Context -> Bool -> Dict ( Int, String ) Int -> String -> CardRef -> Maybe InstanceId -> List InstanceId
attachHolders ctx fromActive taken player item receiving =
    let
        left iid =
            ctx.attachmentCount iid item.name - (Dict.get ( iid, item.name ) taken |> Maybe.withDefault 0)

        holders =
            instancesOf ctx.instances player
                |> List.filter (\iid -> Just iid /= receiving && left iid > 0)

        activeInstance =
            Instances.activeSlot ctx.instances player |> Maybe.map .instance
    in
    if fromActive then
        List.filter (\iid -> Just iid == activeInstance) holders ++ List.filter (\iid -> Just iid /= activeInstance) holders

    else
        holders


type alias SourceStep =
    { line : Int
    , player : String
    , item : CardRef
    , holders : List InstanceId
    , allHolders : List InstanceId
    , -- The Pokémon the card goes to, when only one Pokémon fits the log's words for it.
      receiver : Maybe InstanceId
    , source : Maybe InstanceId
    }


{-| Step through a group's moved attachments in order. For each one: the Pokémon
that could have held it, and the one it came from: the one in `choices` for that
line (role 1) if it is still a holder, otherwise the first (Active first for
Handheld Fan). Each card moved is counted off its holder, so several of the same
energy don't all come from the same Pokémon. -}
attachSourceRun : Context -> Dict ( Int, Int ) Int -> ActionGroup -> List SourceStep
attachSourceRun ctx choices group =
    if not (isBoardAttachGroup group) then
        []

    else
        let
            step ( line, detail ) ( taken, steps ) =
                case detail.action of
                    Attached { player, item, target } ->
                        let
                            holders =
                                attachHolders ctx (isActiveAttachGroup group) taken player item target.instance

                            chosen =
                                Dict.get ( line, 1 ) choices
                                    |> Maybe.andThen (\iid -> if List.member iid holders then Just iid else Nothing)

                            -- Everything that holds the card, whichever Pokémon receives it.
                            allHolders =
                                attachHolders ctx (isActiveAttachGroup group) taken player item Nothing

                            receiver =
                                if copiesInPlay ctx target.player target.card.id == 1 then
                                    target.instance

                                else
                                    Nothing

                            source =
                                chosen |> orElse (List.head holders)

                            taken2 =
                                case source of
                                    Just iid ->
                                        Dict.insert ( iid, item.name ) ((Dict.get ( iid, item.name ) taken |> Maybe.withDefault 0) + 1) taken

                                    Nothing ->
                                        taken
                        in
                        ( taken2, steps ++ [ { line = line, player = player, item = item, holders = holders, allHolders = allHolders, receiver = receiver, source = source } ] )

                    _ ->
                        ( taken, steps )
        in
        List.indexedMap (\i d -> ( i + 1, d )) group.details
            |> List.foldl step ( Dict.empty, [] )
            |> Tuple.second


{-| For each moved attachment, the Pokémon the energy comes off (the user's
choice, else the first that holds it), worked out first and without looking at
which Pokémon receives it. The receiving Pokémon must be a different one, so
this is what the target's suggestion avoids: decide the source and the target
follows. -}
soleHoldersOf : Context -> ActionGroup -> Dict Int InstanceId
soleHoldersOf ctx group =
    let
        withoutTargets action =
            case action of
                Attached a ->
                    let
                        target =
                            a.target
                    in
                    Attached { a | target = { target | instance = Nothing } }

                _ ->
                    action

        blind =
            { group | details = List.map (\d -> { d | action = withoutTargets d.action }) group.details }
    in
    attachSourceRun ctx ctx.groupChoices blind
        |> List.filterMap (\st -> st.source |> Maybe.map (\iid -> ( st.line, iid )))
        |> Dict.fromList


{-| Where each moved attachment came from, by detail line. -}
attachSourcesOf : Context -> ActionGroup -> Dict Int InstanceId
attachSourcesOf ctx group =
    attachSourceRun ctx ctx.groupChoices group
        |> List.filterMap (\st -> st.source |> Maybe.map (\iid -> ( st.line, iid )))
        |> Dict.fromList


{-| "Moved from which Pokémon?" for each moved attachment that more than one
Pokémon could have supplied (interchangeable ones don't count). -}
attachSourceChoices : Context -> ActionGroup -> List Action.ChoicePoint
attachSourceChoices ctx group =
    let
        guessed =
            attachSourceRun ctx Dict.empty group
                |> List.map (\st -> ( st.line, st.source ))
                |> Dict.fromList

        state =
            ctx.instances

        signature player iid =
            ( Instances.cardOf state iid |> Maybe.map .id
            , ( Instances.activeSlot state player |> Maybe.map .instance |> (==) (Just iid)
              , ( List.sort (List.map .id (ctx.attachedCards iid)), ctx.damageOf iid )
              )
            )

        distinct player holders =
            List.foldl
                (\iid acc ->
                    if List.any (\kept -> signature player kept == signature player iid) acc then
                        acc

                    else
                        acc ++ [ iid ]
                )
                []
                holders

        activeHolder st =
            Instances.activeSlot state st.player
                |> Maybe.map .instance
                |> Maybe.andThen (\iid -> if List.member iid st.allHolders then Just iid else Nothing)

        slotText player iid =
            (if Instances.activeSlot state player |> Maybe.map .instance |> (==) (Just iid) then
                "Active"

             else
                "Bench "
                    ++ String.fromInt
                        (1
                            + (Instances.benchIds state player
                                |> List.indexedMap Tuple.pair
                                |> List.filter (\( _, i ) -> i == iid)
                                |> List.head
                                |> Maybe.map Tuple.first
                                |> Maybe.withDefault 0
                              )
                        )
            )
                ++ " · "
                ++ (Instances.cardOf state iid |> Maybe.map .name |> Maybe.withDefault "?")
    in
    attachSourceRun ctx ctx.groupChoices group
        |> List.filterMap
            (\st ->
                let
                    -- Every Pokémon that holds the card is on offer, whichever one is
                    -- the target at the moment: picking the one that is the target
                    -- just moves the target elsewhere.
                    offered =
                        -- ...except for an effect that always moves it off the
                        -- Active Pokémon (Volt Cyclone, Handheld Fan): no question.
                        case activeHolder st of
                            Just active ->
                                if isActiveAttachGroup group then
                                    [ active ]

                                else
                                    fromOthers st.allHolders

                            Nothing ->
                                fromOthers st.allHolders

                    -- A Pokémon the log names without doubt as the receiver cannot
                    -- be where the card came from.
                    fromOthers holders =
                        List.filter (\iid -> Just iid /= st.receiver) holders
                in
                case ( distinct st.player offered, st.source ) of
                    ( _ :: _ :: _ as options, Just chosen ) ->
                        Just
                            { line = st.line
                            , role = 1
                            , player = st.player
                            , card = st.item
                            , candidates = List.map (\iid -> { instance = iid, slot = slotText st.player iid, attached = List.length (ctx.attachedCards iid) }) options
                            , guess = Dict.get st.line guessed |> Maybe.andThen identity |> Maybe.withDefault chosen
                            , chosen = chosen
                            , decided = Dict.member ( st.line, 1 ) ctx.groupChoices
                            , label = "Moved " ++ st.item.name ++ " from which Pokémon?"
                            }

                    _ ->
                        Nothing
            )


attachSourceZone : Context -> Flags -> String -> Zone
attachSourceZone ctx flags player =
    Dict.get flags.line flags.attachSources
        |> Maybe.map (instanceZone ctx player)
        |> Maybe.withDefault ZUnknown


{-| Detach effects for attachments moved off one Pokémon onto another. -}
boardAttachDetachments : Context -> ActionGroup -> List Effect
boardAttachDetachments ctx group =
    let
        sources =
            attachSourcesOf ctx group
    in
    List.indexedMap Tuple.pair group.details
        |> List.filterMap
            (\( i, d ) ->
                case d.action of
                    Attached { item } ->
                        Dict.get (i + 1) sources |> Maybe.map (\iid -> CardDetached iid item)

                    _ ->
                        Nothing
            )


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


{-| A swap in place logs two lines: "moved (new) X to the Active Spot / the Bench"
and then "moved (old) Y to their deck / the discard pile". The first becomes one
Transformed action (new card from the deck when the old goes back to the deck,
from the discard pile when the old is discarded), the second only marks that the
old card left (its moves are on the first). -}
pairSwaps : Action.ActionGroup -> Action.ActionGroup
pairSwaps group =
    let
        go details =
            case details of
                first :: second :: rest ->
                    case ( first.action, second.action ) of
                        ( SwapIn s, MovedCardToDeck old ) ->
                            if s.player == old.player then
                                swapped s old True first second rest

                            else
                                first :: go (second :: rest)

                        ( SwapIn s, DiscardedCard old ) ->
                            if s.player == old.player then
                                swapped s old False first second rest

                            else
                                first :: go (second :: rest)

                        _ ->
                            first :: go (second :: rest)

                _ ->
                    details

        swapped s old toDeck first second rest =
            { first | action = Transformed { player = s.player, from = old.card, to = s.card, position = s.position, toDeck = toDeck, instance = Nothing } }
                :: { second | action = TransformedAway { player = old.player, card = old.card } }
                :: go rest
    in
    { group | details = go group.details }


{-| "A devolved B's X to Y" followed by "A moved A's X to their hand": the card
goes to the hand of the Pokémon's owner (B), though the log names the player who
devolved it. Reattribute those hand moves. -}
correctDevolutionOwners : Action.ActionGroup -> Action.ActionGroup
correctDevolutionOwners group =
    let
        step detail ( owners, acc ) =
            case detail.action of
                Devolved d ->
                    ( Dict.insert d.from.id d.owner owners, acc ++ [ detail ] )

                MovedToHand ({ card } as info) ->
                    case card |> Maybe.andThen (\c -> Dict.get c.id owners) of
                        Just owner ->
                            if owner /= info.player then
                                ( owners
                                , acc
                                    ++ [ { detail
                                            | action = MovedToHand { info | player = owner }
                                            , raw = String.replace info.player owner detail.raw
                                         }
                                       ]
                                )

                            else
                                ( owners, acc ++ [ detail ] )

                        Nothing ->
                            ( owners, acc ++ [ detail ] )

                _ ->
                    ( owners, acc ++ [ detail ] )
    in
    { group | details = List.foldl step ( Dict.empty, [] ) group.details |> Tuple.second }


{-| Both players shuffle their hands away and draw again (Iono): the log has a
"shuffled their hand" line for each player, but credits the draws to one of them.
A draw that shows its cards is the recorder's; one that doesn't is the opponent's. -}
isBothHandsShuffleGroup : ActionGroup -> Bool
isBothHandsShuffleGroup group =
    let
        shufflers =
            group.details
                |> List.filter (\d -> String.endsWith " shuffled their hand." d.raw)
                |> List.map (\d -> String.replace " shuffled their hand." "" d.raw)
    in
    List.length (List.foldl (\p acc -> if List.member p acc then acc else p :: acc) [] shufflers) >= 2


{-| Iono: both players draw, but the log credits the draws to one player. A draw
that shows its cards is the recorder's; one that doesn't is the opponent's. -}
normalizeBothHandsShuffle : Context -> Action.ActionGroup -> Action.ActionGroup
normalizeBothHandsShuffle ctx group =
    if not (isBothHandsShuffleGroup group) then
        group

    else
        let
            fix detail =
                case detail.action of
                    DrewCount _ ->
                        reattribute
                            (if List.isEmpty detail.bullets then
                                ctx.players.blue

                             else
                                ctx.players.red
                            )
                            detail

                    Drew { card } ->
                        reattribute
                            (if card == Nothing && List.isEmpty detail.bullets then
                                ctx.players.blue

                             else
                                ctx.players.red
                            )
                            detail

                    _ ->
                        detail
        in
        { group | details = List.map fix group.details }


{-| Angelite: the cards shuffled into the deck are the opponent's, but the log
credits the line to the attacker. -}
normalizeOpponentShuffle : Context -> Action.ActionGroup -> Action.ActionGroup
normalizeOpponentShuffle ctx group =
    case ( has CardKnowledge.ShufflesOpponentBench group, group.action ) of
        ( True, UsedAttack { attacker } ) ->
            let
                owner =
                    if attacker.player == ctx.players.red then
                        ctx.players.blue

                    else
                        ctx.players.red

                fix detail =
                    case detail.action of
                        ShuffledInto info ->
                            { detail
                                | action = ShuffledInto { info | player = owner }
                                , raw = String.replace (info.player ++ " ") (owner ++ " ") detail.raw
                            }

                        _ ->
                            detail
            in
            { group | details = List.map fix group.details }

        _ ->
            group


{-| The Pokémon an Angelite-style shuffle takes off the Bench: for each Pokémon
listed, the first benched copy not already taken. -}
benchShuffleTargets : Context -> String -> List CardRef -> List ( InstanceId, CardRef )
benchShuffleTargets ctx owner listed =
    List.foldl
        (\card ( taken, found ) ->
            case List.filter (\iid -> not (List.member iid taken)) (benchOf ctx.instances owner card.id) of
                iid :: _ ->
                    ( iid :: taken, found ++ [ ( iid, card ) ] )

                [] ->
                    ( taken, found )
        )
        ( [], [] )
        listed
        |> Tuple.second


{-| The moves of such a shuffle: each Pokémon, and every card attached to it or
under it, goes from the Bench into the deck. -}
benchShuffleMoves : Context -> String -> List CardRef -> List Move
benchShuffleMoves ctx owner listed =
    benchShuffleTargets ctx owner listed
        |> List.concatMap
            (\( iid, card ) ->
                let
                    pokemon =
                        mkMove owner [ card ] 1 ZBench ZDeck True
                in
                { pokemon
                    | target = Just { player = owner, instance = iid, card = card, label = "", copies = copiesInPlay ctx owner card.id, line = 0 }
                }
                    :: List.map (\a -> mkMove owner [ a ] 1 ZBench ZDeck True) (ctx.attachedCards iid)
                    ++ List.map (\c -> mkMove owner [ c ] 1 ZBuried ZDeck True) (Instances.preEvolutions ctx.instances iid)
            )


benchShuffleDetachments : Context -> ActionGroup -> List Effect
benchShuffleDetachments ctx group =
    if has CardKnowledge.ShufflesOpponentBench group then
        group.details
            |> List.concatMap
                (\d ->
                    case d.action of
                        ShuffledInto { player } ->
                            benchShuffleTargets ctx player (listedCards d)
                                |> List.concatMap (\( iid, _ ) -> List.map (CardDetached iid) (ctx.attachedCards iid))

                        _ ->
                            []
                )

    else
        []


{-| The two halves of a Legendary Stadium are discarded as a pair, but the log
words the second half as discarded from a Pokémon. It is discarded from the
Stadium spot. -}
normalizePairedStadiums : Action.ActionGroup -> Action.ActionGroup
normalizePairedStadiums group =
    let
        fix action =
            case action of
                CardDiscardedFrom { card, pokemon } ->
                    if CardKnowledge.isPairedStadium card.name && card.name == pokemon.card.name then
                        DiscardedCard { player = pokemon.player, card = card }

                    else
                        action

                _ ->
                    action
    in
    { group
        | action = fix group.action
        , details = List.map (\d -> { d | action = fix d.action }) group.details
    }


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
                -- Every shuffle into the deck counts, whether it names a card or
                -- just a number: both players shuffling (Unfair Stamp) shows up
                -- as a named-card shuffle next to a count-only one.
                shufflePlayers =
                    List.filterMap
                        (\d ->
                            case d.action of
                                Action.ShuffledInto { player } ->
                                    Just player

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
                            groupAttachPlayer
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
