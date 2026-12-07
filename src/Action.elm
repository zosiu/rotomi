module Action exposing
    ( Action(..)
    , ActionGroup
    , BulletAction
    , CardRef
    , ChoiceCandidate
    , ChoicePoint
    , DamageModifier(..)
    , DetailAction
    , Effect(..)
    , Move
    , PokemonRef
    , PokemonTarget
    , Position(..)
    , Problem
    , Zone(..)
    , groupLines
    , parseAction
    , parseCardRef
    )

import Replay exposing (ReplayLine(..))



-- SUPPORTING TYPES


type alias CardRef =
    { id : String
    , name : String
    }


{-| `instance` says WHICH copy is meant when several Pokémon with this card id
are in play. The log never says, so the parser leaves it Nothing and Enrich
fills it in (and a user's choice can override it).
-}
type alias PokemonRef =
    { player : String
    , card : CardRef
    , instance : Maybe Int
    }


type Position
    = ActiveSpot
    | BenchSpot
    | StadiumSpot


type DamageModifier
    = Weakness String Int
    | Resistance String Int



-- GROUPED STRUCTURE


type alias BulletAction =
    { raw : String
    , action : Action
    }


type alias DetailAction =
    { raw : String
    , action : Action
    , bullets : List BulletAction
    }


type alias ActionGroup =
    { raw : String
    , action : Action
    , details : List DetailAction
    , moves : List Move
    , effects : List Effect
    , targets : List PokemonTarget
    , choicePoints : List ChoicePoint
    , problems : List Problem
    }


{-| Something about a line that doesn't add up: the log and our picture of the
board disagree (no Pokémon of that name in play, a knock out whose discard list
doesn't match what the Pokémon holds). `line` is 0 for the group's top line, then
the 1-based detail line. Where to start looking when counts go wrong.
-}
type alias Problem =
    { line : Int
    , message : String
    }


{-| A line that names a Pokémon of which the player has several copies in play,
so the log does not say which one is meant. Enrich picks one (`guess`); the user
can choose another (`decided`). `line` is 0 for the group's top line, then the
1-based detail line; `role` says which Pokémon on that line (0 first, 1 second,
as in "moved counters from X to Y").
-}
type alias ChoicePoint =
    { line : Int
    , role : Int
    , player : String
    , card : CardRef
    , candidates : List ChoiceCandidate
    , guess : Int
    , chosen : Int
    , decided : Bool
    , -- The question asked: "Which Drakloak?", "Moved from which Pokémon?"
      label : String
    }


type alias ChoiceCandidate =
    { instance : Int
    , slot : String
    , attached : Int
    }


{-| Where a card can be. The log rarely says where a card came from or went
to; the Enrich module works that out and records it as explicit Moves, so the
state trackers never have to guess. ZUnknown is for a leg the log never
identifies (it affects no tracked zone).
-}
type Zone
    = ZHand
    | ZDeck
    | ZDiscard
    | ZPrizes
    | ZActive
    | ZBench
    | ZBuried
    | ZStadium
    | ZUnknown


{-| Something that is true after a group but that the log never states, worked
out by Enrich (from game rules) so the trackers don't have to.
-}
type Effect
    = -- The Pokémon is no longer in the Active Spot (retreated, switched out,
      -- or knocked out), so every special condition it had is gone.
      LeftActiveSpot PokemonRef
    | -- This specific Pokémon instance no longer has this attached card (it was
      -- discarded). Enrich works out which instance really held it.
      CardDetached Int CardRef
    | -- This Pokémon instance left play without being knocked out (it shuffled
      -- itself into its owner's deck with an ability).
      LeftPlay String Int


{-| An explicit card movement for `player`. `count` is how many cards move;
`cards` names them when the log does (it can be shorter than `count`, or empty
for hidden cards). `inferred` is True when Enrich had to guess the zone rather
than read it from the log.
-}
type alias Move =
    { player : String
    , cards : List CardRef
    , count : Int
    , from : Zone
    , to : Zone
    , inferred : Bool
    , target : Maybe PokemonTarget
    }


{-| A Pokémon instance a log line concerns, for the debug view. `copies` is how
many Pokémon with that name the player has in play (the id only matters when
there is more than one). `line` is 0 for the group's top line, then the
1-based detail line it came from. `label` is empty for card-move targets.
-}
type alias PokemonTarget =
    { player : String, instance : Int, card : CardRef, label : String, copies : Int, line : Int }



-- ACTION TYPE


type
    Action
    -- Setup
    = CoinFlipChoice { player : String, choice : String }
    | CoinTossWon { player : String }
    | GoDecision { player : String, first : Bool }
    | OpeningDraw { player : String, count : Int }
    | MulliganTaken { player : String, count : Int }
    | MulliganBonus { player : String, count : Int, because : String }
      -- Playing cards
    | PlayedPokemon { player : String, card : CardRef, position : Position }
    | PlayedStadium { player : String, card : CardRef }
    | PlayedTrainer { player : String, card : CardRef }
      -- Drawing / searching
    | Drew { player : String, card : Maybe CardRef }
    | DrewCount { player : String, count : Int }
    | DrewCard { player : String, card : CardRef, andPlayed : Maybe Position }
    | DrewAndPlayed { player : String, count : Int, position : Position }
      -- Attachment
    | Attached { player : String, item : CardRef, target : PokemonRef, position : Position }
      -- Evolution
    | Evolved { player : String, from : CardRef, to : CardRef, position : Position, instance : Maybe Int }
    | -- "A devolved B's (id) Grimmsnarl to (id) Morgrem on the Bench." `player` is who
      -- did it, `owner` whose Pokémon it is.
      Devolved { player : String, owner : String, from : CardRef, to : CardRef, position : Position, instance : Maybe Int }
    | -- "A moved A's (id) X to the Active Spot / the Bench." The first half of a swap in
      -- place (Surprisingly Transform, Transformation Tome); Enrich pairs it with the
      -- line that sends the old Pokémon away and rewrites both.
      SwapIn { player : String, card : CardRef, position : Position }
    | -- "A moved A's (id) Y to their deck." The second half of a swap, or a Pokémon
      -- going back to the deck on its own.
      MovedCardToDeck { player : String, card : CardRef }
    | -- A swap in place: `to` takes the place of `from` (same slot, same attached
      -- cards, damage and conditions). `to` comes from the deck when `from` goes back
      -- to the deck (Ditto), from the discard pile when `from` is discarded (Tome).
      Transformed { player : String, from : CardRef, to : CardRef, position : Position, toDeck : Bool, instance : Maybe Int }
    | -- The line that sent the old Pokémon away; its moves are on the Transformed line.
      TransformedAway { player : String, card : CardRef }
      -- Attacking
    | UsedAttack
        { attacker : PokemonRef
        , move : String
        , target : Maybe { defender : PokemonRef, damage : Int }
        , modifier : Maybe DamageModifier
        }
      -- Pokémon state
    | KnockedOut { pokemon : PokemonRef }
    | TookDamage { pokemon : PokemonRef, amount : Int }
    | ConditionApplied { pokemon : PokemonRef, condition : String }
    | ConditionRemoved { pokemon : PokemonRef, condition : String }
      -- Position changes
    | MovedToActive { pokemon : PokemonRef }
    | Retreated { player : String, card : CardRef, instance : Maybe Int }
    | Switched { player : String, from : CardRef, to : CardRef, fromInstance : Maybe Int, toInstance : Maybe Int }
      -- Card movement
    | CardActivated { card : CardRef }
    | CardDiscardedFrom { card : CardRef, pokemon : PokemonRef }
    | NCardsDiscardedFrom { pokemon : PokemonRef, count : Int }
    | CardAddedToHand { card : Maybe CardRef, player : String }
    | MovedToHand { player : String, card : Maybe CardRef, count : Maybe Int }
    | MovedToDiscard { mover : String, owner : String, count : Int }
    | PutOnTop { player : String, card : CardRef }
    | PutOnBottom { player : String, card : Maybe CardRef, count : Maybe Int }
    | ShuffledInto { player : String, card : Maybe CardRef, count : Maybe Int }
    | ShuffledDeck { player : String }
    | ShuffledCards { player : String }
    | Discarded { player : String, count : Int }
    | DiscardedCard { player : String, card : CardRef }
      -- Prizes
    | TookPrize { player : String, count : Int }
      -- Damage counters
    | PoisonCheckupDamage { pokemon : PokemonRef, counters : Int }
    | PlacedDamageCounters { player : String, pokemon : PokemonRef, count : Int }
    | MovedDamageCounters { player : String, count : Int, from : PokemonRef, to : PokemonRef }
    | HealedDamage { pokemon : PokemonRef, amount : Int }
      -- Effect negation
    | DamagePrevented { pokemon : CardRef }
    | EffectBlocked { move : String, pokemon : CardRef }
    | SpecialConditionImmune { pokemon : CardRef }
      -- Turn / misc
    | TurnEnded { player : String }
    | Timeout { player : String }
    | ChoseOption { player : String, option : String }
    | CoinFlipResult { player : String, flipped : Int, heads : Int }
    | CardList (List CardRef)
    | UnknownAction String



-- GROUPING


groupLines : List ReplayLine -> List ActionGroup
groupLines lines =
    groupHelp lines []


groupHelp : List ReplayLine -> List ActionGroup -> List ActionGroup
groupHelp lines acc =
    case lines of
        [] ->
            List.reverse acc

        (TopLine raw) :: rest ->
            let
                action =
                    parseAction raw

                ( details, remaining ) =
                    collectDetails rest []
            in
            groupHelp remaining
                ({ raw = raw
                 , action = action
                 , details = details
                 , moves = []
                 , effects = []
                 , targets = []
                 , choicePoints = []
                 , problems = []
                 }
                    :: acc
                )

        _ :: rest ->
            -- DetailLine or BulletLine without a preceding TopLine — skip
            groupHelp rest acc


collectDetails : List ReplayLine -> List DetailAction -> ( List DetailAction, List ReplayLine )
collectDetails lines acc =
    case lines of
        [] ->
            ( List.reverse acc, [] )

        (TopLine _) :: _ ->
            ( List.reverse acc, lines )

        (DetailLine raw) :: rest ->
            let
                ( bullets, remaining ) =
                    collectBullets rest []

                detail =
                    { raw = raw, action = parseAction raw, bullets = bullets }
            in
            collectDetails remaining (detail :: acc)

        (BulletLine raw) :: rest ->
            -- Bullet without a preceding DetailLine — attach as a detail with no bullets
            let
                detail =
                    { raw = raw, action = parseAction raw, bullets = [] }
            in
            collectDetails rest (detail :: acc)


collectBullets : List ReplayLine -> List BulletAction -> ( List BulletAction, List ReplayLine )
collectBullets lines acc =
    case lines of
        (BulletLine raw) :: rest ->
            collectBullets rest ({ raw = raw, action = parseAction raw } :: acc)

        _ ->
            ( List.reverse acc, lines )



-- PARSING


parseAction : String -> Action
parseAction raw =
    -- Try each matcher in priority order
    tryKnockedOut raw
        |> orTry (tryTurnEnded raw)
        |> orTry (tryUsedAttack raw)
        |> orTry (tryPlayedPokemon raw)
        |> orTry (tryPlayedStadium raw)
        |> orTry (tryStadiumHalfAttached raw)
        |> orTry (tryPlayedTrainer raw)
        |> orTry (tryEvolved raw)
        |> orTry (tryDevolved raw)
        |> orTry (tryAttached raw)
        |> orTry (tryRetreated raw)
        |> orTry (trySwitched raw)
        |> orTry (tryMovedToActive raw)
        |> orTry (trySwapIn raw)
        |> orTry (tryMovedCardToDeck raw)
        |> orTry (tryConditionApplied raw)
        |> orTry (tryConditionRemoved raw)
        |> orTry (tryTookDamage raw)
        |> orTry (tryHealedDamage raw)
        |> orTry (tryCardActivated raw)
        |> orTry (tryCardDiscardedFrom raw)
        |> orTry (tryNCardsDiscardedFrom raw)
        |> orTry (tryCardAddedToHandNamed raw)
        |> orTry (tryCardAddedToHandHidden raw)
        |> orTry (trySpecialConditionImmune raw)
        |> orTry (tryOpeningDraw raw)
        |> orTry (tryCoinFlipChoice raw)
        |> orTry (tryCoinTossWon raw)
        |> orTry (tryGoDecision raw)
        |> orTry (tryMulliganBonus raw)
        |> orTry (tryMulliganTaken raw)
        |> orTry (tryTookPrize raw)
        |> orTry (tryPoisonCheckupDamage raw)
        |> orTry (tryDamagePrevented raw)
        |> orTry (tryEffectBlocked raw)
        |> orTry (tryDrew raw)
        |> orTry (tryDrewCard raw)
        |> orTry (tryDrewAndPlayed raw)
        |> orTry (tryDrewCount raw)
        |> orTry (tryDiscarded raw)
        |> orTry (tryDiscardedCard raw)
        |> orTry (tryShuffledDeck raw)
        |> orTry (tryShuffledCards raw)
        |> orTry (tryShuffledInto raw)
        |> orTry (tryPutOnTop raw)
        |> orTry (tryPutOnBottom raw)
        |> orTry (tryMovedToDeck raw)
        |> orTry (tryPlacedDamageCounters raw)
        |> orTry (tryMovedDamageCounters raw)
        |> orTry (tryMovedToHand raw)
        |> orTry (tryMovedToDiscard raw)
        |> orTry (tryMovedCardToDiscard raw)
        |> orTry (tryCoinFlipResult raw)
        |> orTry (tryChoseOption raw)
        |> orTry (tryTimeout raw)
        |> orTry (tryCardList raw)
        |> Maybe.withDefault (UnknownAction raw)


orTry : Maybe a -> Maybe a -> Maybe a
orTry second first =
    case first of
        Just _ ->
            first

        Nothing ->
            second



-- MATCHERS
-- Each returns Maybe Action, Nothing = no match


tryKnockedOut : String -> Maybe Action
tryKnockedOut raw =
    -- "PLAYER's (id) Name was Knocked Out!"
    if String.endsWith " was Knocked Out!" raw then
        case parsePokemonRef (String.dropRight 17 raw) of
            Just pokemon ->
                Just (KnockedOut { pokemon = pokemon })

            Nothing ->
                Nothing

    else
        Nothing


tryTurnEnded : String -> Maybe Action
tryTurnEnded raw =
    -- "PLAYER ended their turn."
    if String.endsWith " ended their turn." raw then
        let
            player =
                String.dropRight 18 raw
        in
        if String.isEmpty player then
            Nothing

        else
            Just (TurnEnded { player = player })

    else
        Nothing


tryUsedAttack : String -> Maybe Action
tryUsedAttack raw =
    -- "PLAYER's (id) Name used Move [on PLAYER's (id) Name for N damage[. modifier]]"
    let
        stripTrailingDot s =
            if String.endsWith "." s then
                String.dropRight 1 s

            else
                s
    in
    case String.split " used " raw of
        [ attackerPart, rest ] ->
            case parsePokemonRef attackerPart of
                Just attacker ->
                    case String.split " on " rest of
                        [ move, targetAndDamage ] ->
                            case String.split " for " targetAndDamage of
                                [ targetPart, damageAndMore ] ->
                                    case parsePokemonRef targetPart of
                                        Just defender ->
                                            let
                                                ( damage, modifier ) =
                                                    parseDamageAndModifier damageAndMore
                                            in
                                            Just
                                                (UsedAttack
                                                    { attacker = attacker
                                                    , move = move
                                                    , target = Just { defender = defender, damage = damage }
                                                    , modifier = modifier
                                                    }
                                                )

                                        Nothing ->
                                            -- "on" was part of the move name, not a separator
                                            Just
                                                (UsedAttack
                                                    { attacker = attacker
                                                    , move = stripTrailingDot rest
                                                    , target = Nothing
                                                    , modifier = Nothing
                                                    }
                                                )

                                _ ->
                                    Nothing

                        _ ->
                            -- No target
                            Just
                                (UsedAttack
                                    { attacker = attacker
                                    , move = rest |> String.trimRight |> stripTrailingDot
                                    , target = Nothing
                                    , modifier = Nothing
                                    }
                                )

                Nothing ->
                    Nothing

        _ ->
            Nothing


parseDamageAndModifier : String -> ( Int, Maybe DamageModifier )
parseDamageAndModifier str =
    -- e.g. "260 damage." or "360 damage. Defender took 180 more damage because of Darkness Weakness."
    --      "0 damage. Defender took -30 less damage because of Fighting Resistance."
    let
        parts =
            String.split "." str

        damageStr =
            parts
                |> List.head
                |> Maybe.withDefault ""
                |> String.replace " damage" ""
                |> String.trim

        damage =
            String.toInt damageStr |> Maybe.withDefault 0

        modifier =
            parts
                |> List.tail
                |> Maybe.andThen List.head
                |> Maybe.andThen parseModifierSentence
    in
    ( damage, modifier )


parseModifierSentence : String -> Maybe DamageModifier
parseModifierSentence sentence =
    -- " Defender took 180 more damage because of Darkness Weakness."
    -- " Defender took -30 less damage because of Fighting Resistance."
    if String.contains " because of " sentence then
        let
            afterBecause =
                sentence
                    |> String.split " because of "
                    |> List.reverse
                    |> List.head
                    |> Maybe.withDefault ""
                    |> String.trimRight
                    |> String.replace "." ""
                    |> String.trim

            amount =
                if String.contains " more damage" sentence then
                    sentence
                        |> String.split " more damage"
                        |> List.head
                        |> Maybe.withDefault ""
                        |> String.words
                        |> List.reverse
                        |> List.head
                        |> Maybe.andThen String.toInt

                else if String.contains " less damage" sentence then
                    sentence
                        |> String.split " less damage"
                        |> List.head
                        |> Maybe.withDefault ""
                        |> String.words
                        |> List.reverse
                        |> List.head
                        |> Maybe.andThen (\s -> String.toInt (String.replace "-" "" s))

                else
                    Nothing
        in
        case amount of
            Just n ->
                if String.contains "Weakness" afterBecause then
                    let
                        typeName =
                            String.replace " Weakness" "" afterBecause
                    in
                    Just (Weakness typeName n)

                else if String.contains "Resistance" afterBecause then
                    let
                        typeName =
                            String.replace " Resistance" "" afterBecause
                    in
                    Just (Resistance typeName n)

                else
                    Nothing

            Nothing ->
                Nothing

    else
        Nothing


tryPlayedPokemon : String -> Maybe Action
tryPlayedPokemon raw =
    -- "PLAYER played (id) Name to the Active Spot." / "…to the Bench."
    if String.contains " played " raw then
        if String.contains " to the Active Spot." raw then
            case String.split " played " raw of
                [ player, rest ] ->
                    parseCardRef rest
                        |> Maybe.map (\card -> PlayedPokemon { player = player, card = card, position = ActiveSpot })

                _ ->
                    Nothing

        else if String.contains " to the Bench." raw then
            case String.split " played " raw of
                [ player, rest ] ->
                    parseCardRef rest
                        |> Maybe.map (\card -> PlayedPokemon { player = player, card = card, position = BenchSpot })

                _ ->
                    Nothing

        else
            Nothing

    else
        Nothing


tryPlayedStadium : String -> Maybe Action
tryPlayedStadium raw =
    -- "PLAYER played (id) Name to the Stadium spot."
    if String.contains " played " raw && String.contains " to the Stadium spot." raw then
        case String.split " played " raw of
            [ player, rest ] ->
                parseCardRef rest
                    |> Maybe.map (\card -> PlayedStadium { player = player, card = card })

            _ ->
                Nothing

    else
        Nothing


tryPlayedTrainer : String -> Maybe Action
tryPlayedTrainer raw =
    -- "PLAYER played (id) Name."  /  "PLAYER played Name."  (no-ID)
    if
        String.contains " played " raw
            && not (String.contains " to the Active Spot." raw)
            && not (String.contains " to the Bench." raw)
            && not (String.contains " to the Stadium spot." raw)
            && not (String.contains " played it " raw)
            && not (String.contains " and played " raw)
    then
        case String.split " played " raw of
            [ player, rest ] ->
                parseCardRef rest
                    |> Maybe.map (\card -> PlayedTrainer { player = player, card = card })

            _ ->
                Nothing

    else
        Nothing


tryDevolved : String -> Maybe Action
tryDevolved raw =
    -- "PLAYER devolved OWNER's (id) From to (id) To on the Bench."
    if String.contains " devolved " raw then
        let
            position =
                if String.contains " in the Active Spot." raw then
                    ActiveSpot

                else
                    BenchSpot
        in
        case String.split " devolved " raw of
            [ player, rest ] ->
                case String.split "'s (" rest of
                    [ owner, afterOwner ] ->
                        case String.split " to " ("(" ++ afterOwner) of
                            [ fromPart, toPart ] ->
                                case ( parseCardRef fromPart, parseCardRef toPart ) of
                                    ( Just from, Just to ) ->
                                        Just (Devolved { player = player, owner = owner, from = from, to = to, position = position, instance = Nothing })

                                    _ ->
                                        Nothing

                            _ ->
                                Nothing

                    _ ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryEvolved : String -> Maybe Action
tryEvolved raw =
    -- "PLAYER evolved (from-id) From to (to-id) To on the Bench."
    -- "PLAYER evolved (from-id) From to (to-id) To in the Active Spot."
    -- Also handles no-ID: "PLAYER evolved From to To on the Bench."
    if String.contains " evolved " raw then
        let
            position =
                if String.contains " on the Bench." raw then
                    Just BenchSpot

                else if String.contains " in the Active Spot." raw then
                    Just ActiveSpot

                else
                    Nothing
        in
        case position of
            Nothing ->
                Nothing

            Just pos ->
                case String.split " evolved " raw of
                    [ player, rest ] ->
                        -- Split on " to " to separate from-card and to-card.
                        -- Works for both "(id) From to (id) To …" and "From to To …".
                        case String.split " to " rest of
                            [ fromPart, toPart ] ->
                                let
                                    fromCard =
                                        parseCardRef fromPart

                                    toCard =
                                        parseCardRef toPart
                                in
                                case ( fromCard, toCard ) of
                                    ( Just from, Just to ) ->
                                        Just (Evolved { player = player, from = from, to = to, position = pos, instance = Nothing })

                                    _ ->
                                        Nothing

                            _ ->
                                Nothing

                    _ ->
                        Nothing

    else
        Nothing


{-| "PLAYER attached (id2) Name to (id1) Name." with no position: the other half
of a two-part Stadium joining the half that is then played to the Stadium spot.
Treated as that half being played to the Stadium spot.
-}
tryStadiumHalfAttached : String -> Maybe Action
tryStadiumHalfAttached raw =
    if String.contains " attached " raw && String.endsWith "." raw && not (String.contains " on the Bench." raw) && not (String.contains " in the Active Spot." raw) then
        case String.split " attached " raw of
            [ player, rest ] ->
                case String.split " to " rest of
                    [ itemPart, targetPart ] ->
                        case ( parseCardRef itemPart, parseCardRef targetPart ) of
                            ( Just item, Just target ) ->
                                if item.name == target.name && item.id /= target.id then
                                    Just (PlayedStadium { player = player, card = item })

                                else
                                    Nothing

                            _ ->
                                Nothing

                    _ ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryAttached : String -> Maybe Action
tryAttached raw =
    -- "PLAYER attached (item-id) Item to (pokemon-id) Pokemon on the Bench."
    -- "PLAYER attached (item-id) Item to (pokemon-id) Pokemon in the Active Spot."
    if String.contains " attached " raw then
        let
            position =
                if String.contains " on the Bench." raw then
                    Just BenchSpot

                else if String.contains " in the Active Spot." raw then
                    Just ActiveSpot

                else
                    Nothing
        in
        case position of
            Nothing ->
                Nothing

            Just pos ->
                case String.split " attached " raw of
                    [ player, rest ] ->
                        -- rest = "(item-id) Item to (pokemon-id) Pokemon on the Bench."
                        case String.split " to " rest of
                            [ itemPart, pokemonPart ] ->
                                let
                                    item =
                                        parseCardRef itemPart

                                    pokemonCard =
                                        parseCardRef pokemonPart
                                in
                                case ( item, pokemonCard ) of
                                    ( Just itemCard, Just pCard ) ->
                                        let
                                            pokemon =
                                                { player = player, card = pCard, instance = Nothing }
                                        in
                                        Just (Attached { player = player, item = itemCard, target = pokemon, position = pos })

                                    _ ->
                                        Nothing

                            _ ->
                                Nothing

                    _ ->
                        Nothing

    else
        Nothing


tryRetreated : String -> Maybe Action
tryRetreated raw =
    -- "PLAYER retreated (id) Name to the Bench."
    if String.contains " retreated " raw && String.endsWith " to the Bench." raw then
        case String.split " retreated " raw of
            [ player, rest ] ->
                parseCardRef rest
                    |> Maybe.map (\card -> Retreated { player = player, card = card, instance = Nothing })

            _ ->
                Nothing

    else
        Nothing


trySwitched : String -> Maybe Action
trySwitched raw =
    -- "PLAYER's (from-id) From was switched with PLAYER's (to-id) To to become the Active Pokémon."
    if String.contains " was switched with " raw && String.endsWith " to become the Active Pokémon." raw then
        let
            withoutSuffix =
                String.dropRight 30 raw

            -- withoutSuffix = "PLAYER's (from-id) From was switched with PLAYER's (to-id) To"
        in
        case String.split " was switched with " withoutSuffix of
            [ fromFull, toFull ] ->
                case ( parsePokemonRef fromFull, parsePokemonRef toFull ) of
                    ( Just fromRef, Just toRef ) ->
                        Just (Switched { player = fromRef.player, from = fromRef.card, to = toRef.card, fromInstance = Nothing, toInstance = Nothing })

                    _ ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryMovedToActive : String -> Maybe Action
tryMovedToActive raw =
    -- "PLAYER's (id) Name is now in the Active Spot."
    if String.endsWith " is now in the Active Spot." raw then
        parsePokemonRef (String.dropRight 27 raw)
            |> Maybe.map (\pokemon -> MovedToActive { pokemon = pokemon })

    else
        Nothing


trySwapIn : String -> Maybe Action
trySwapIn raw =
    -- "PLAYER moved PLAYER's (id) Name to the Active Spot." / "... to the Bench."
    let
        position =
            if String.endsWith " to the Active Spot." raw then
                Just ( ActiveSpot, String.length " to the Active Spot." )

            else if String.endsWith " to the Bench." raw then
                Just ( BenchSpot, String.length " to the Bench." )

            else
                Nothing
    in
    case ( position, String.split " moved " raw ) of
        ( Just ( pos, suffix ), [ mover, rest ] ) ->
            case String.split "'s " rest of
                ownerName :: more ->
                    (if String.startsWith "(" (String.join "'s " more) then
                        parseCardRef (String.join "'s " more |> String.dropRight suffix)

                     else
                        Nothing
                    )
                        |> Maybe.map (\card -> SwapIn { player = mover, card = card, position = pos })
                        |> Maybe.andThen
                            (\a ->
                                if ownerName == mover then
                                    Just a

                                else
                                    Nothing
                            )

                [] ->
                    Nothing

        _ ->
            Nothing


tryMovedCardToDeck : String -> Maybe Action
tryMovedCardToDeck raw =
    -- "PLAYER moved PLAYER's (id) Name to their deck."
    case String.split " moved " raw of
        [ mover, rest ] ->
            if String.endsWith " to their deck." raw then
                case String.split "'s " rest of
                    ownerName :: more ->
                        if ownerName == mover && String.startsWith "(" (String.join "'s " more) then
                            parseCardRef (String.join "'s " more |> String.dropRight (String.length " to their deck."))
                                |> Maybe.map (\card -> MovedCardToDeck { player = mover, card = card })

                        else
                            Nothing

                    [] ->
                        Nothing

            else
                Nothing

        _ ->
            Nothing


tryConditionApplied : String -> Maybe Action
tryConditionApplied raw =
    -- "PLAYER's (id) Name is now Poisoned/Confused/Burned/Asleep/Paralyzed."
    if String.contains " is now " raw && not (String.contains " is now in the Active Spot." raw) then
        case String.split " is now " raw of
            [ pokemonPart, conditionDot ] ->
                case parsePokemonRef pokemonPart of
                    Just pokemon ->
                        let
                            condition =
                                String.trimRight conditionDot |> String.replace "." ""
                        in
                        Just (ConditionApplied { pokemon = pokemon, condition = condition })

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryConditionRemoved : String -> Maybe Action
tryConditionRemoved raw =
    -- "PLAYER's (id) Name is no longer Poisoned."
    if String.contains " is no longer " raw then
        case String.split " is no longer " raw of
            [ pokemonPart, conditionDot ] ->
                case parsePokemonRef pokemonPart of
                    Just pokemon ->
                        let
                            condition =
                                String.trimRight conditionDot |> String.replace "." ""
                        in
                        Just (ConditionRemoved { pokemon = pokemon, condition = condition })

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryTookDamage : String -> Maybe Action
tryTookDamage raw =
    -- "PLAYER's (id) Name took N damage."
    if String.endsWith " damage." raw && String.contains " took " raw && String.contains "'s (" raw then
        case String.split " took " raw of
            [ pokemonPart, amountDamage ] ->
                case parsePokemonRef pokemonPart of
                    Just pokemon ->
                        let
                            amountStr =
                                amountDamage
                                    |> String.replace " damage." ""
                                    |> String.replace " more" ""
                                    |> String.replace " less" ""
                                    |> String.trim
                        in
                        case String.toInt amountStr of
                            Just amount ->
                                Just (TookDamage { pokemon = pokemon, amount = amount })

                            Nothing ->
                                Nothing

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryHealedDamage : String -> Maybe Action
tryHealedDamage raw =
    -- "PLAYER's (id) Name healed N damage."
    if String.endsWith " damage." raw && String.contains " healed " raw then
        case String.split " healed " raw of
            [ pokemonPart, amountStr ] ->
                case parsePokemonRef pokemonPart of
                    Just pokemon ->
                        String.replace " damage." "" amountStr
                            |> String.trim
                            |> String.toInt
                            |> Maybe.map (\n -> HealedDamage { pokemon = pokemon, amount = n })

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryCardActivated : String -> Maybe Action
tryCardActivated raw =
    -- "(id) Name was activated."
    if String.endsWith " was activated." raw then
        parseCardRef raw
            |> Maybe.map (\card -> CardActivated { card = card })

    else
        Nothing


tryCardDiscardedFrom : String -> Maybe Action
tryCardDiscardedFrom raw =
    -- "(card-id) Card was discarded from PLAYER's (pokemon-id) Pokemon."
    if String.contains " was discarded from " raw then
        case String.split " was discarded from " raw of
            [ cardPart, pokemonFull ] ->
                case ( parseCardRef cardPart, parsePokemonRef pokemonFull ) of
                    ( Just card, Just pokemon ) ->
                        Just (CardDiscardedFrom { card = card, pokemon = pokemon })

                    _ ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryNCardsDiscardedFrom : String -> Maybe Action
tryNCardsDiscardedFrom raw =
    -- "N cards were discarded from PLAYER's (pokemon-id) Pokemon."
    if String.contains " cards were discarded from " raw then
        case String.split " cards were discarded from " raw of
            [ countPart, pokemonFull ] ->
                case String.toInt (String.trim countPart) of
                    Just count ->
                        case parsePokemonRef (String.dropRight 1 pokemonFull) of
                            Just pokemon ->
                                Just (NCardsDiscardedFrom { pokemon = pokemon, count = count })

                            Nothing ->
                                Nothing

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryCardAddedToHandNamed : String -> Maybe Action
tryCardAddedToHandNamed raw =
    -- "(id) Name was added to PLAYER's hand."
    if String.contains " was added to " raw && String.endsWith "'s hand." raw && not (String.startsWith "A card was added to " raw) then
        case String.split " was added to " raw of
            [ cardPart, playerHand ] ->
                case parseCardRef cardPart of
                    Just card ->
                        let
                            player =
                                String.dropRight 8 playerHand
                        in
                        Just (CardAddedToHand { card = Just card, player = player })

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryCardAddedToHandHidden : String -> Maybe Action
tryCardAddedToHandHidden raw =
    -- "A card was added to PLAYER's hand."
    if String.startsWith "A card was added to " raw && String.endsWith "'s hand." raw then
        let
            player =
                raw
                    |> String.dropLeft 20
                    |> String.dropRight 8
        in
        if String.isEmpty player then
            Nothing

        else
            Just (CardAddedToHand { card = Nothing, player = player })

    else
        Nothing


trySpecialConditionImmune : String -> Maybe Action
trySpecialConditionImmune raw =
    -- "(id) Pokemon cannot be affected by Special Conditions."
    if String.endsWith " cannot be affected by Special Conditions." raw then
        parseCardRef raw
            |> Maybe.map (\card -> SpecialConditionImmune { pokemon = card })

    else
        Nothing


tryOpeningDraw : String -> Maybe Action
tryOpeningDraw raw =
    -- "PLAYER drew N cards for the opening hand."
    if String.endsWith " for the opening hand." raw then
        -- "PLAYER drew N cards" → split on " drew "
        case String.split " drew " raw of
            [ player, countAndRest ] ->
                let
                    countStr =
                        countAndRest
                            |> String.split " cards"
                            |> List.head
                            |> Maybe.withDefault ""

                    count =
                        case countStr of
                            "a" ->
                                Just 1

                            _ ->
                                String.toInt countStr
                in
                case count of
                    Just n ->
                        Just (OpeningDraw { player = player, count = n })

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryCoinFlipChoice : String -> Maybe Action
tryCoinFlipChoice raw =
    -- "PLAYER chose heads/tails for the opening coin flip."
    if String.endsWith " for the opening coin flip." raw then
        case String.split " chose " raw of
            [ player, choicePart ] ->
                let
                    choice =
                        choicePart
                            |> String.split " for"
                            |> List.head
                            |> Maybe.withDefault ""
                in
                Just (CoinFlipChoice { player = player, choice = choice })

            _ ->
                Nothing

    else
        Nothing


tryCoinTossWon : String -> Maybe Action
tryCoinTossWon raw =
    -- "PLAYER won the coin toss."
    if String.endsWith " won the coin toss." raw then
        let
            player =
                String.dropRight 19 raw
        in
        if String.isEmpty player then
            Nothing

        else
            Just (CoinTossWon { player = player })

    else
        Nothing


tryGoDecision : String -> Maybe Action
tryGoDecision raw =
    -- "PLAYER decided to go first." / "…second."
    if String.contains " decided to go " raw then
        case String.split " decided to go " raw of
            [ player, choice ] ->
                let
                    first =
                        String.startsWith "first" choice
                in
                Just (GoDecision { player = player, first = first })

            _ ->
                Nothing

    else
        Nothing


tryMulliganBonus : String -> Maybe Action
tryMulliganBonus raw =
    -- "PLAYER drew N more cards because OPPONENT took at least 1 mulligan."
    if String.contains " more cards because " raw then
        case String.split " drew " raw of
            [ player, rest ] ->
                case String.split " more cards because " rest of
                    [ countStr, because ] ->
                        case String.toInt (String.trim countStr) of
                            Just count ->
                                Just
                                    (MulliganBonus
                                        { player = player
                                        , count = count
                                        , because = String.trimRight because |> String.replace "." ""
                                        }
                                    )

                            Nothing ->
                                Nothing

                    _ ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryMulliganTaken : String -> Maybe Action
tryMulliganTaken raw =
    -- "PLAYER took a mulligan." / "PLAYER took N mulligans."
    if String.contains " took a mulligan" raw || String.contains " took " raw && String.contains " mulligan" raw then
        case String.split " took " raw of
            [ player, rest ] ->
                let
                    count =
                        if String.startsWith "a mulligan" rest then
                            Just 1

                        else
                            rest
                                |> String.split " mulligan"
                                |> List.head
                                |> Maybe.andThen String.toInt
                in
                case count of
                    Just n ->
                        Just (MulliganTaken { player = player, count = n })

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryTookPrize : String -> Maybe Action
tryTookPrize raw =
    -- "PLAYER took a Prize card." / "PLAYER took N Prize cards."
    if String.contains " Prize card" raw && String.contains " took " raw then
        case String.split " took " raw of
            [ player, rest ] ->
                let
                    count =
                        if String.startsWith "a Prize" rest then
                            Just 1

                        else
                            rest
                                |> String.split " Prize"
                                |> List.head
                                |> Maybe.andThen String.toInt
                in
                case count of
                    Just n ->
                        Just (TookPrize { player = player, count = n })

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryPoisonCheckupDamage : String -> Maybe Action
tryPoisonCheckupDamage raw =
    -- "N damage counter(s) was/were placed on PLAYER's (id) Pokemon for the Special Condition Poisoned."
    if String.contains "damage counter" raw && String.contains "Special Condition Poisoned" raw then
        case String.split " placed on " raw of
            [ countPart, pokemonAndRest ] ->
                let
                    counters =
                        if String.startsWith "1 damage counter" countPart then
                            Just 1

                        else
                            countPart
                                |> String.split " damage"
                                |> List.head
                                |> Maybe.andThen String.toInt
                in
                case counters of
                    Just n ->
                        case String.split " for the Special Condition" pokemonAndRest of
                            [ pokemonFull, _ ] ->
                                parsePokemonRef pokemonFull
                                    |> Maybe.map (\pokemon -> PoisonCheckupDamage { pokemon = pokemon, counters = n })

                            _ ->
                                Nothing

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryDamagePrevented : String -> Maybe Action
tryDamagePrevented raw =
    -- "Damage to (id) Pokemon was prevented."
    if String.startsWith "Damage to " raw && String.endsWith " was prevented." raw then
        let
            inner =
                raw
                    |> String.dropLeft 10
                    |> String.dropRight 15
        in
        parseCardRef inner
            |> Maybe.map (\card -> DamagePrevented { pokemon = card })

    else
        Nothing


tryEffectBlocked : String -> Maybe Action
tryEffectBlocked raw =
    -- "Effects of MOVE did not affect (id) Pokemon."
    if String.startsWith "Effects of " raw && String.contains " did not affect " raw then
        case String.split " did not affect " raw of
            [ movePart, pokemonPart ] ->
                let
                    move =
                        String.dropLeft 11 movePart
                in
                parseCardRef pokemonPart
                    |> Maybe.map (\card -> EffectBlocked { move = move, pokemon = card })

            _ ->
                Nothing

    else
        Nothing


tryDrew : String -> Maybe Action
tryDrew raw =
    -- "PLAYER drew a card."  or  "PLAYER drew (id) Name."
    -- Lines with "and played it" are handled by tryDrewCard instead
    if String.contains " drew a card." raw then
        case String.split " drew a card." raw of
            [ player, _ ] ->
                Just (Drew { player = player, card = Nothing })

            _ ->
                Nothing

    else if String.contains " drew (" raw && not (String.contains " and played it to " raw) then
        case String.split " drew " raw of
            [ player, rest ] ->
                parseCardRef rest
                    |> Maybe.map (\card -> Drew { player = player, card = Just card })

            _ ->
                Nothing

    else if
        String.contains " drew " raw
            && not (String.contains " drew a card." raw)
            && not (String.contains " and played it to " raw)
            && not (String.contains " drew (" raw)
    then
        case String.split " drew " raw of
            [ player, rest ] ->
                case parseCardRef rest of
                    Just card ->
                        Just (Drew { player = player, card = Just card })

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryDrewCard : String -> Maybe Action
tryDrewCard raw =
    -- Detail: "PLAYER drew (id) Name and played it to POSITION."
    -- (lines without "and played it" are handled by tryDrew as Drew)
    if String.contains " drew " raw && String.contains " and played it to " raw then
        case String.split " drew " raw of
            [ player, rest ] ->
                let
                    andPlayed =
                        if String.contains " and played it to the Active Spot." rest then
                            Just ActiveSpot

                        else if String.contains " and played it to the Bench." rest then
                            Just BenchSpot

                        else
                            Nothing
                in
                case parseCardRef rest of
                    Just card ->
                        Just (DrewCard { player = player, card = card, andPlayed = andPlayed })

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryDrewAndPlayed : String -> Maybe Action
tryDrewAndPlayed raw =
    -- "PLAYER drew N cards and played them to the Bench."
    -- "PLAYER drew N cards and played them to the Active Spot."
    -- (singular: "drew 1 card and played it to …")
    let
        toBench =
            String.endsWith " to the Bench." raw

        toActive =
            String.endsWith " to the Active Spot." raw
    in
    if (toBench || toActive) && String.contains " drew " raw && String.contains " and played " raw then
        case String.split " drew " raw of
            [ player, rest ] ->
                let
                    countStr =
                        rest
                            |> String.split " card"
                            |> List.head
                            |> Maybe.withDefault ""
                            |> String.trim
                in
                String.toInt countStr
                    |> Maybe.map
                        (\n ->
                            DrewAndPlayed
                                { player = player
                                , count = n
                                , position =
                                    if toBench then
                                        BenchSpot

                                    else
                                        ActiveSpot
                                }
                        )

            _ ->
                Nothing

    else
        Nothing


tryDrewCount : String -> Maybe Action
tryDrewCount raw =
    -- Detail: "PLAYER drew N cards."
    if String.contains " drew " raw && String.endsWith " cards." raw then
        case String.split " drew " raw of
            [ player, rest ] ->
                let
                    countStr =
                        String.replace " cards." "" rest |> String.trim
                in
                case String.toInt countStr of
                    Just n ->
                        Just (DrewCount { player = player, count = n })

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryDiscarded : String -> Maybe Action
tryDiscarded raw =
    -- "PLAYER discarded N cards."
    if String.contains " discarded " raw && String.endsWith " cards." raw && not (String.contains "(" raw) then
        case String.split " discarded " raw of
            [ player, rest ] ->
                let
                    countStr =
                        String.replace " cards." "" rest |> String.trim
                in
                case String.toInt countStr of
                    Just n ->
                        Just (Discarded { player = player, count = n })

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryDiscardedCard : String -> Maybe Action
tryDiscardedCard raw =
    -- "PLAYER discarded (id) Name."
    if String.contains " discarded " raw then
        case String.split " discarded " raw of
            [ player, rest ] ->
                parseCardRef rest
                    |> Maybe.map (\card -> DiscardedCard { player = player, card = card })

            _ ->
                Nothing

    else
        Nothing


tryShuffledDeck : String -> Maybe Action
tryShuffledDeck raw =
    -- "PLAYER shuffled their deck."
    if String.endsWith " shuffled their deck." raw then
        let
            player =
                String.dropRight 21 raw
        in
        if String.isEmpty player then
            Nothing

        else
            Just (ShuffledDeck { player = player })

    else
        Nothing


tryShuffledCards : String -> Maybe Action
tryShuffledCards raw =
    -- "PLAYER shuffled their cards."
    if String.endsWith " shuffled their cards." raw then
        let
            player =
                String.dropRight 22 raw
        in
        if String.isEmpty player then
            Nothing

        else
            Just (ShuffledCards { player = player })

    else
        Nothing


tryShuffledInto : String -> Maybe Action
tryShuffledInto raw =
    -- "PLAYER shuffled (id) Card into their deck."
    -- "PLAYER shuffled N cards into their deck."
    -- "PLAYER shuffled a card into their deck."
    if String.contains " shuffled " raw && String.endsWith " into their deck." raw then
        case String.split " shuffled " raw of
            [ player, rest ] ->
                let
                    content =
                        String.replace " into their deck." "" rest |> String.trim
                in
                if String.startsWith "(" content then
                    parseCardRef content
                        |> Maybe.map (\card -> ShuffledInto { player = player, card = Just card, count = Nothing })

                else if content == "a card" then
                    Just (ShuffledInto { player = player, card = Nothing, count = Just 1 })

                else
                    case content |> String.split " " |> List.head |> Maybe.andThen String.toInt of
                        Just n ->
                            Just (ShuffledInto { player = player, card = Nothing, count = Just n })

                        Nothing ->
                            -- No-ID log: plain card name
                            parseCardRef content
                                |> Maybe.map (\card -> ShuffledInto { player = player, card = Just card, count = Nothing })

            _ ->
                Nothing

    else
        Nothing


tryPutOnTop : String -> Maybe Action
tryPutOnTop raw =
    -- "PLAYER put (id) Name on top of their deck."
    if String.contains " put " raw && String.contains " on top of their deck." raw then
        case String.split " put " raw of
            [ player, rest ] ->
                parseCardRef rest
                    |> Maybe.map (\card -> PutOnTop { player = player, card = card })

            _ ->
                Nothing

    else
        Nothing


tryPutOnBottom : String -> Maybe Action
tryPutOnBottom raw =
    -- "PLAYER put (id) Name on the bottom of their deck."
    -- "PLAYER put N cards on the bottom of their deck."
    if String.contains " put " raw && String.contains " on the bottom of their deck." raw then
        case String.split " put " raw of
            [ player, rest ] ->
                if String.startsWith "(" rest then
                    parseCardRef rest
                        |> Maybe.map (\card -> PutOnBottom { player = player, card = Just card, count = Nothing })

                else
                    let
                        countStr =
                            rest
                                |> String.split " card"
                                |> List.head
                                |> Maybe.withDefault ""
                                |> String.trim
                    in
                    case countStr of
                        "a" ->
                            Just (PutOnBottom { player = player, card = Nothing, count = Just 1 })

                        _ ->
                            case String.toInt countStr of
                                Just n ->
                                    Just (PutOnBottom { player = player, card = Nothing, count = Just n })

                                Nothing ->
                                    Nothing

            _ ->
                Nothing

    else
        Nothing


tryPlacedDamageCounters : String -> Maybe Action
tryPlacedDamageCounters raw =
    -- "PLAYER put N damage counters on PLAYER's (id) Pokemon."
    -- "PLAYER put a damage counter on PLAYER's (id) Pokemon."
    if String.contains " put " raw && String.contains "damage counter" raw then
        case String.split " put " raw of
            [ mover, rest ] ->
                let
                    count =
                        if String.startsWith "a damage counter" rest then
                            Just 1

                        else
                            rest
                                |> String.split " damage counter"
                                |> List.head
                                |> Maybe.andThen String.toInt
                in
                case count of
                    Just n ->
                        case String.split " on " rest of
                            [ _, pokemonFull ] ->
                                parsePokemonRef pokemonFull
                                    |> Maybe.map
                                        (\pokemon ->
                                            PlacedDamageCounters
                                                { player = mover
                                                , pokemon = pokemon
                                                , count = n
                                                }
                                        )

                            _ ->
                                Nothing

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryMovedDamageCounters : String -> Maybe Action
tryMovedDamageCounters raw =
    -- "PLAYER moved N damage counters from PLAYER's (id) A to PLAYER's (id) B."
    if String.contains " moved " raw && String.contains "damage counters" raw && String.contains " from " raw then
        case String.split " moved " raw of
            [ mover, rest ] ->
                let
                    count =
                        rest
                            |> String.split " damage counter"
                            |> List.head
                            |> Maybe.andThen String.toInt
                in
                case count of
                    Just n ->
                        case String.split " from " rest of
                            [ _, fromToStr ] ->
                                case String.split " to " fromToStr of
                                    [ fromFull, toFull ] ->
                                        case ( parsePokemonRef fromFull, parsePokemonRef (String.trimRight toFull |> String.replace "." "") ) of
                                            ( Just fromRef, Just toRef ) ->
                                                Just
                                                    (MovedDamageCounters
                                                        { player = mover
                                                        , count = n
                                                        , from = fromRef
                                                        , to = toRef
                                                        }
                                                    )

                                            _ ->
                                                Nothing

                                    _ ->
                                        Nothing

                            _ ->
                                Nothing

                    Nothing ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryMovedToHand : String -> Maybe Action
tryMovedToHand raw =
    -- "PLAYER moved PLAYER's (card-id) Card to their hand."
    -- "PLAYER moved PLAYER's N cards to their hand."
    if String.contains " moved " raw && String.endsWith " to their hand." raw then
        case String.split " moved " raw of
            [ mover, rest ] ->
                -- rest = "PLAYER's (id) Name to their hand." or "PLAYER's N cards to their hand."
                -- Use the first "'s " to split off the owner; rejoin the remainder so that card
                -- names containing "'s " (e.g. "Team Rocket's Mimikyu") are preserved intact.
                case String.split "'s " rest of
                    _ :: second :: moreParts ->
                        let
                            afterApos =
                                String.join "'s " (second :: moreParts)
                        in
                        if String.startsWith "(" afterApos then
                            parseCardRef afterApos
                                |> Maybe.map
                                    (\card ->
                                        MovedToHand
                                            { player = mover
                                            , card = Just card
                                            , count = Nothing
                                            }
                                    )

                        else
                            let
                                countStr =
                                    afterApos
                                        |> String.split " card"
                                        |> List.head
                                        |> Maybe.withDefault ""
                                        |> String.trim
                            in
                            case String.toInt countStr of
                                Just n ->
                                    Just (MovedToHand { player = mover, card = Nothing, count = Just n })

                                Nothing ->
                                    Nothing

                    _ ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryMovedToDeck : String -> Maybe Action
tryMovedToDeck raw =
    -- "PLAYER moved PLAYER's N cards to their deck."
    if String.contains " moved " raw && String.endsWith " to their deck." raw then
        case String.split " moved " raw of
            [ mover, rest ] ->
                case String.split "'s " rest of
                    [ _, afterApos ] ->
                        let
                            countStr =
                                afterApos
                                    |> String.split " card"
                                    |> List.head
                                    |> Maybe.withDefault ""
                                    |> String.trim
                        in
                        case String.toInt countStr of
                            Just n ->
                                Just (PutOnBottom { player = mover, card = Nothing, count = Just n })

                            Nothing ->
                                Nothing

                    _ ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


{-| "PLAYER moved PLAYER's (id) Name to the discard pile." -- a named card.
-}
tryMovedCardToDiscard : String -> Maybe Action
tryMovedCardToDiscard raw =
    if String.contains " moved " raw && String.endsWith " to the discard pile." raw then
        case String.split " moved " raw of
            [ _, rest ] ->
                case String.split "'s " rest of
                    [ ownerName, afterApos ] ->
                        afterApos
                            |> String.dropRight (String.length " to the discard pile.")
                            |> parseCardRef
                            |> Maybe.map (\card -> DiscardedCard { player = ownerName, card = card })

                    _ ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryMovedToDiscard : String -> Maybe Action
tryMovedToDiscard raw =
    -- "PLAYER moved PLAYER's N cards to the discard pile."
    if String.contains " moved " raw && String.endsWith " to the discard pile." raw then
        case String.split " moved " raw of
            [ mover, rest ] ->
                case String.split "'s " rest of
                    [ ownerName, afterApos ] ->
                        let
                            countStr =
                                afterApos
                                    |> String.split " card"
                                    |> List.head
                                    |> Maybe.withDefault ""
                                    |> String.trim
                        in
                        case String.toInt countStr of
                            Just n ->
                                Just (MovedToDiscard { mover = mover, owner = ownerName, count = n })

                            Nothing ->
                                Nothing

                    _ ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


tryCoinFlipResult : String -> Maybe Action
tryCoinFlipResult raw =
    -- "PLAYER flipped a coin and it landed on heads/tails."
    -- "PLAYER flipped N coins, and N landed on heads."
    if String.contains " flipped " raw then
        case String.split " flipped " raw of
            [ player, rest ] ->
                if String.startsWith "a coin and it landed on " rest then
                    let
                        outcome =
                            rest
                                |> String.replace "a coin and it landed on " ""
                                |> String.replace "." ""
                                |> String.trim
                    in
                    Just
                        (CoinFlipResult
                            { player = player
                            , flipped = 1
                            , heads =
                                if outcome == "heads" then
                                    1

                                else
                                    0
                            }
                        )

                else
                    -- "N coins, and N landed on heads."
                    case String.split " coins, and " rest of
                        [ flippedStr, headsStr ] ->
                            case ( String.toInt (String.trim flippedStr), headsStr |> String.split " landed" |> List.head |> Maybe.andThen String.toInt ) of
                                ( Just flipped, Just heads ) ->
                                    Just (CoinFlipResult { player = player, flipped = flipped, heads = heads })

                                _ ->
                                    Nothing

                        _ ->
                            Nothing

            _ ->
                Nothing

    else
        Nothing


tryChoseOption : String -> Maybe Action
tryChoseOption raw =
    -- Detail: "PLAYER chose OPTION_NAME"
    if String.contains " chose " raw && not (String.contains " for the opening coin flip" raw) then
        case String.split " chose " raw of
            [ player, option ] ->
                Just (ChoseOption { player = player, option = String.trimRight option })

            _ ->
                Nothing

    else
        Nothing


tryTimeout : String -> Maybe Action
tryTimeout raw =
    -- "PLAYER didn't take an action in time."
    if String.endsWith " didn't take an action in time." raw then
        let
            player =
                String.dropRight 31 raw
        in
        if String.isEmpty player then
            Nothing

        else
            Just (Timeout { player = player })

    else
        Nothing


tryCardList : String -> Maybe Action
tryCardList raw =
    let
        parts =
            if String.startsWith "(" raw then
                raw
                    |> String.split ", ("
                    |> List.indexedMap
                        (\i s ->
                            if i == 0 then
                                s

                            else
                                "(" ++ s
                        )

            else
                -- No-ID logs: comma-separated card names with no (id) prefix
                String.split ", " raw

        cards =
            List.filterMap parseCardRef parts
    in
    if List.length cards >= 2 && List.length cards == List.length parts then
        Just (CardList cards)

    else
        Nothing



-- PRIMITIVE PARSERS


{-| Parse "(id) Name..." → CardRef, ignoring trailing text after the name.
The name extraction mirrors extractCardName in Main.elm / ValidateFixtures.elm.
-}
parseCardRef : String -> Maybe CardRef
parseCardRef str =
    let
        trimmed =
            String.trim str
    in
    if String.startsWith "(" trimmed then
        case String.split ")" trimmed of
            id :: rest ->
                let
                    rawId =
                        String.dropLeft 1 id

                    remainder =
                        String.join ")" rest

                    name =
                        extractFirstName (String.trimLeft remainder)
                in
                if isCardId rawId then
                    Just { id = rawId, name = name }

                else
                    Nothing

            _ ->
                Nothing

    else
        -- Logs without card IDs: use the card name as the ID so the rest of
        -- the pipeline (hand tracking, deduplication) degrades gracefully.
        let
            name =
                extractFirstName trimmed
        in
        if String.isEmpty name then
            Nothing

        else
            Just { id = name, name = name }


{-| Parse "PLAYER's (id) Name" → PokemonRef
-}
parsePokemonRef : String -> Maybe PokemonRef
parsePokemonRef str =
    let
        trimmed =
            String.trim str
    in
    case String.split "'s (" trimmed of
        [ player, rest ] ->
            case String.split ")" rest of
                id :: nameParts ->
                    let
                        rawId =
                            id

                        name =
                            String.join ")" nameParts |> String.trimLeft |> extractFirstName
                    in
                    if isCardId rawId then
                        Just { player = player, card = { id = rawId, name = name }, instance = Nothing }

                    else
                        Nothing

                _ ->
                    Nothing

        _ ->
            -- No-ID logs: "Player's Card Name" without (id) prefix
            case String.split "'s " trimmed of
                [ player, rest ] ->
                    let
                        name =
                            extractFirstName rest
                    in
                    if String.isEmpty name then
                        Nothing

                    else
                        Just { player = player, card = { id = name, name = name }, instance = Nothing }

                _ ->
                    Nothing


isCardId : String -> Bool
isCardId s =
    not (String.isEmpty s)
        && String.contains "_" s
        && String.all (\c -> Char.isAlpha c || Char.isDigit c || c == '_' || c == '-') s


{-| Extract the leading card name words from a string (Title Case / "ex" heuristic).
Simplified version: collect words until we hit a non-name token.
-}
extractFirstName : String -> String
extractFirstName content =
    content
        |> String.words
        |> collectNameWords
        |> String.join " "


collectNameWords : List String -> List String
collectNameWords words =
    case words of
        [] ->
            []

        word :: rest ->
            let
                stripped =
                    stripPunct word
            in
            if stripped == "ex" then
                [ "ex" ]

            else if isNameToken stripped then
                stripped :: collectNameWords rest

            else if isVersionToken stripped then
                -- "Pokégear 3.0": a version number is part of the name
                stripped :: collectNameWords rest

            else if isConnector word then
                case rest of
                    nextWord :: _ ->
                        if isNameToken (stripPunct nextWord) then
                            word :: collectNameWords rest

                        else
                            []

                    [] ->
                        []

            else
                []


isConnector : String -> Bool
isConnector word =
    word == "of" || word == "at"


{-| A version number such as "3.0" (digits, a dot, digits).
-}
isVersionToken : String -> Bool
isVersionToken word =
    case String.split "." word of
        [ major, minor ] ->
            not (String.isEmpty major) && not (String.isEmpty minor) && String.all Char.isDigit major && String.all Char.isDigit minor

        _ ->
            False


isNameToken : String -> Bool
isNameToken word =
    word
        == "ex"
        || (case String.uncons word of
                Nothing ->
                    False

                Just ( c, _ ) ->
                    Char.isUpper c
                        && not (hasCamelCase word)
           )


hasCamelCase : String -> Bool
hasCamelCase word =
    Tuple.second
        (List.foldl
            (\c ( prevLower, found ) ->
                ( Char.isLower c, found || (Char.isUpper c && prevLower) )
            )
            ( False, False )
            (String.toList word)
        )


stripPunct : String -> String
stripPunct w =
    if String.endsWith "," w || String.endsWith "." w then
        String.dropRight 1 w

    else
        w
