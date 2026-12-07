port module CardCountCheck exposing (main)

import Action
import Enrich
import Instances exposing (InstanceId, InstanceState, applyGroupToInstances, emptyInstances, instancesOf)
import Dict exposing (Dict)
import Set exposing (Set)
import Main
    exposing
        ( ActiveState
        , AttachmentState
        , BenchState
        , DiscardState
        , HandState
        , PileState
        , StadiumState
        , activeStateOf
        , applyGroupToAttachments
        , benchStateOf
        , applyGroupToDiscard
        , applyGroupToHand
        , enrichContext
        , applyGroupToPiles
        , applyGroupToStadium
        , emptyActive
        , emptyAttachments
        , emptyBench
        , emptyDiscard
        , emptyHand
        , emptyPiles
        , lookupAttachments
        , sectionLines
        )
import Platform
import Replay exposing (Section(..))
import Url


port done : { output : String, ok : Bool, reached : Int, groups : Int, warnings : List String, choices : List ChoiceRecord, attacks : List AttackRecord } -> Cmd msg


type alias FileInput =
    { name : String
    , content : String
    , replayUrl : String
    , choices : String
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
    , preEvo : Set String
    , deckTop : Dict String String
    , damage : Main.DamageState
    , problems : List Action.Problem
    , choicePoints : List Action.ChoicePoint
    , discard : DiscardState
    , -- The last group as enriched (instances resolved): what the checks look at.
      enriched : Maybe Action.ActionGroup
    }


initialState : GameState
initialState =
    { piles = emptyPiles
    , hand = emptyHand
    , bench = emptyBench
    , active = emptyActive
    , stadium = Nothing
    , instances = emptyInstances
    , attachments = emptyAttachments
    , preEvo = Set.empty
    , deckTop = Dict.empty
    , damage = Dict.empty
    , problems = []
    , choicePoints = []
    , discard = emptyDiscard
    , enriched = Nothing
    }


stepGroup : Replay.Players -> Bool -> Dict ( Int, Int ) Int -> Maybe Action.ActionGroup -> Action.ActionGroup -> GameState -> GameState
stepGroup players isSetup groupChoices following rawGroup gs =
    let
        red =
            players.red

        -- Fix who did what and work out where cards moved to/from, given the
        -- board, hand and discard so far.
        group =
            Enrich.enrichGroup
                (Main.withNextGroup following
                    (enrichContext players
                        isSetup
                        groupChoices
                        { instances = gs.instances, hand = gs.hand, discard = gs.discard, preEvo = gs.preEvo, attachments = gs.attachments, stadium = Maybe.map (.card >> .name) gs.stadium, deckTop = gs.deckTop, damage = gs.damage, piles = gs.piles, stadiumCard = gs.stadium, totals = { red = 60, blue = 60 } }
                    )
                )
                rawGroup

        newInstances =
            applyGroupToInstances group gs.instances
    in
    { piles = applyGroupToPiles red gs.piles group
    , hand = applyGroupToHand red gs.hand group
    , bench = benchStateOf players newInstances
    , active = activeStateOf players newInstances
    , stadium = applyGroupToStadium gs.stadium group
    , instances = newInstances
    , attachments = applyGroupToAttachments group gs.attachments
    , preEvo = List.foldl Set.insert gs.preEvo (Enrich.preEvolutionsIn group)
    , deckTop = Enrich.deckTopAfter gs.deckTop group
    , damage = Main.applyGroupToDamage group gs.damage
    , problems = group.problems
    , choicePoints = group.choicePoints
    , discard = applyGroupToDiscard red gs.discard group
    , enriched = Just group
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


attachmentCountForSide : String -> InstanceState -> AttachmentState -> Int
attachmentCountForSide player instances state =
    instancesOf instances player
        |> List.map (\iid -> List.length (lookupAttachments state iid))
        |> List.sum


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
            attachmentCountForSide red gs.instances gs.attachments

        stadiumVal =
            case gs.stadium of
                Just s ->
                    if s.player == red then
                        1 + List.length s.others

                    else
                        0

                Nothing ->
                    0

        evolutionBuriedVal =
            gs.piles.buriedRed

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
            attachmentCountForSide blue gs.instances gs.attachments

        stadiumVal =
            case gs.stadium of
                Just s ->
                    if s.player /= red then
                        1 + List.length s.others

                    else
                        0

                Nothing ->
                    0

        evolutionBuriedVal =
            gs.piles.buriedBlue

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
    , next : Maybe Action.ActionGroup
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
    , choices : List ChoiceRecord
    , attacks : List AttackRecord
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


allGroupsIndexed : Replay.Replay -> List IndexedGroup
allGroupsIndexed replay =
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
                        Enrich.groupSection (sectionLines section)
                in
                List.indexedMap
                    (\gi ( grp, following ) ->
                        { sectionIndex = si
                        , groupIndex = gi
                        , isSetup = isSetup
                        , group = grp
                        , next = following
                        }
                    )
                    (Main.withNext groups)
            )
        |> List.concat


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


{-| What the solver reads besides the pass/fail: the open same-name questions and
how many Energy each attacker held. -}
type alias Progress =
    { gs : GameState
    , warnings : List String
    , choices : List ChoiceRecord
    , attacks : List AttackRecord
    }


type alias ChoiceRecord =
    { key : String
    , candidates : List Int
    , guess : Int
    , kind : String
    , text : String
    }


type alias AttackRecord =
    { at : String
    , pokemon : String
    , move : String
    , energy : Int
    }


checkGroups : String -> String -> Dict String Int -> List IndexedGroup -> Result FailInfo Progress
checkGroups red blue choices groups =
    foldUntilError
        (\indexed progress ->
            let
                gs =
                    progress.gs

                warns =
                    progress.warnings

                -- Enrich corrects the owner of discard lines itself; this only
                -- reports where it had to.
                ( _, newWarnings ) =
                    detectAndCorrectGroup red blue { indexed | group = Enrich.normalizePairedStadiums indexed.group } gs

                newGs =
                    stepGroup { red = red, blue = blue } indexed.isSetup (Main.groupChoicesFor choices indexed.sectionIndex indexed.groupIndex) indexed.next indexed.group gs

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

                targetWarnings =
                    newGs.problems
                        |> List.map
                            (\p ->
                                "  ⚠  "
                                    ++ p.message
                                    ++ " (section "
                                    ++ String.fromInt indexed.sectionIndex
                                    ++ ", group "
                                    ++ String.fromInt indexed.groupIndex
                                    ++ ", line "
                                    ++ String.fromInt p.line
                                    ++ ")"
                            )

                openChoices =
                    newGs.choicePoints
                        |> List.filter (not << .decided)
                        |> List.map
                            (\cp ->
                                { key =
                                    String.join "."
                                        [ String.fromInt indexed.sectionIndex
                                        , String.fromInt indexed.groupIndex
                                        , String.fromInt cp.line
                                        , String.fromInt cp.role
                                        ]
                                , candidates = List.map .instance cp.candidates
                                , guess = cp.guess
                                , kind = choiceKindAt indexed cp.line
                                , text =
                                    "guessed which "
                                        ++ cp.card.name
                                        ++ " (section "
                                        ++ String.fromInt indexed.sectionIndex
                                        ++ ", group "
                                        ++ String.fromInt indexed.groupIndex
                                        ++ ", line "
                                        ++ String.fromInt cp.line
                                        ++ ", role "
                                        ++ String.fromInt cp.role
                                        ++ "): "
                                        ++ String.join " / " (List.map (\c -> c.slot ++ " #" ++ String.fromInt c.instance ++ " (" ++ String.fromInt c.attached ++ " attached)") cp.candidates)
                                        ++ ", assumed "
                                        ++ (cp.candidates |> List.filter (\c -> c.instance == cp.guess) |> List.head |> Maybe.map .slot |> Maybe.withDefault "?")
                                }
                            )

                choiceWarnings =
                    List.map (\c -> "  ℹ  " ++ c.text) openChoices

                -- How many Energy the attacker held when it attacked (before this group):
                -- the same attack in other games tells whether that is too few.
                attackUse =
                    case Maybe.map .action newGs.enriched of
                        Just (Action.UsedAttack u) ->
                            case u.attacker.instance of
                                Just iid ->
                                    [ { at = String.fromInt indexed.sectionIndex ++ "." ++ String.fromInt indexed.groupIndex
                                      , pokemon = u.attacker.card.name
                                      , move = u.move
                                      , energy =
                                            gs.attachments
                                                |> List.filter (\e -> e.instanceId == iid)
                                                |> List.concatMap .items
                                                |> List.filter (\c -> String.contains "Energy" c.name)
                                                |> List.length
                                      }
                                    ]

                                Nothing ->
                                    []

                        _ ->
                            []

                allWarns =
                    warns ++ newWarnings ++ discardWarning ++ targetWarnings ++ choiceWarnings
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
                    , choices = progress.choices ++ openChoices
                    , attacks = progress.attacks ++ attackUse
                    }

            else
                Ok { gs = newGs, warnings = allWarns, choices = progress.choices ++ openChoices, attacks = progress.attacks ++ attackUse }
        )
        { gs = initialState, warnings = [], choices = [], attacks = [] }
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


{-| What a same-name question is about, for telling apart the ones that move
cards between Pokémon (attachments) from the ones that only touch damage. -}
choiceKind : Action.Action -> String
choiceKind action =
    case action of
        Action.Attached _ ->
            "attachment"

        Action.CardDiscardedFrom _ ->
            "attachment"

        Action.NCardsDiscardedFrom _ ->
            "attachment"

        Action.KnockedOut _ ->
            "attachment"

        Action.Evolved _ ->
            "evolution"

        Action.Devolved _ ->
            "evolution"

        Action.Transformed _ ->
            "evolution"

        Action.MovedToActive _ ->
            "position"

        Action.Retreated _ ->
            "position"

        Action.Switched _ ->
            "position"

        Action.TookDamage _ ->
            "damage"

        Action.PlacedDamageCounters _ ->
            "damage"

        Action.MovedDamageCounters _ ->
            "damage"

        Action.HealedDamage _ ->
            "damage"

        Action.ConditionApplied _ ->
            "damage"

        Action.ConditionRemoved _ ->
            "damage"

        Action.UsedAttack _ ->
            "attack"

        _ ->
            "other"


choiceKindAt : IndexedGroup -> Int -> String
choiceKindAt indexed line =
    (if line == 0 then
        Just indexed.group.action

     else
        indexed.group.details |> List.drop (line - 1) |> List.head |> Maybe.map .action
    )
        |> Maybe.map choiceKind
        |> Maybe.withDefault "other"


checkFile : FileInput -> { output : String, ok : Bool, reached : Int, groups : Int, warnings : List String, choices : List ChoiceRecord, attacks : List AttackRecord }
checkFile flags =
    let
        replay =
            Replay.parse flags.content
    in
    case replay.players of
        Nothing ->
            { output = "ERROR  " ++ flags.name ++ "\n  could not identify players\n"
            , ok = False
            , reached = 0
            , groups = 0
            , warnings = []
            , choices = []
            , attacks = []
            }

        Just players ->
            let
                groups =
                    allGroupsIndexed replay

                result =
                    checkGroups players.red players.blue (Main.decodeChoices flags.choices) groups
            in
            case result of
                Ok { warnings, choices, attacks } ->
                    let
                        ( guessLines, otherWarns ) =
                            List.partition (String.startsWith "  ℹ  guessed") warnings

                        warns =
                            otherWarns
                                ++ (if List.isEmpty guessLines then
                                        []

                                    else
                                        [ "  ℹ  " ++ String.fromInt (List.length guessLines) ++ " same-name target(s) were guessed (decide them in the app, then save with scripts/save-choices.js)" ]
                                   )

                        extras =
                            String.join "\n" warns
                    in
                    { output =
                        "✓  "
                            ++ flags.name
                            ++ "  ("
                            ++ String.fromInt (List.length groups)
                            ++ " groups)"
                            ++ (if String.isEmpty extras then "\n" else "\n" ++ extras ++ "\n")
                    , ok = True
                    , reached = List.length groups
                    , groups = List.length groups
                    , warnings = warnings
                    , choices = choices
                    , attacks = attacks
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

                        ( failGuesses, failOther ) =
                            List.partition (String.startsWith "  ℹ  guessed") fail.warnings

                        -- The guesses nearest the failure are the likely suspects.
                        shownWarnings =
                            failOther ++ failGuesses

                        warnsStr =
                            if List.isEmpty shownWarnings then
                                ""

                            else
                                String.join "\n" shownWarnings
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
                    , reached =
                        groups
                            |> List.filter (\g -> ( g.sectionIndex, g.groupIndex ) < ( fail.sectionIndex, fail.groupIndex ))
                            |> List.length
                    , groups = List.length groups
                    , warnings = fail.warnings
                    , choices = fail.choices
                    , attacks = fail.attacks
                    }
