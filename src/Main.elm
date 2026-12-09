port module Main exposing (CardAttack, CardAbility, CardData, MoveKind(..), MoveHighlight, CardPopup(..), PileKind(..), Model(..), Msg(..), HandState, emptyHand, applyGroupToHand, enrichContext, Known, emptyKnown, enrichStep, enrichStepAhead, withNext, withNextGroup, enrichEverything, collectAllGroups, boardImage, PositionPieces, computePrizeCards, computeConditions, attentionPlaces, AttentionPlaces, DamageState, applyGroupToDamage, stackClicked, choiceKey, encodeChoices, decodeChoices, groupChoicesFor, BenchState, emptyBench, benchStateOf, ActiveState, emptyActive, activeStateOf, PileState, emptyPiles, applyGroupToPiles, DiscardState, emptyDiscard, applyGroupToDiscard, discardKind, kindOfCategory, cardIdOrder, stadiumCardsInOrder, PrizeCards, emptyPrizeCards, applyGroupToPrizeCards, prizesRemaining, PrizeSlot(..), prizeSlots, StadiumState, applyGroupToStadium, AttachmentState, emptyAttachments, applyGroupToAttachments, lookupAttachments, ConditionState, emptyConditions, applyGroupToConditions, lookupConditions, visibleCards, isPokemonAbilityGroup, pokemonAbilityPlayedCardId, sectionLines, CurrentPlay, currentPlayFromGroup, init, main, update)

import Browser
import Browser.Dom
import Browser.Events
import Dict exposing (Dict)
import Set exposing (Set)
import CardKnowledge
import CardSource
import Enrich
import Instances exposing (InstanceId, InstanceState, Slot, activeSlot, applyGroupToInstances, benchSlots, emptyInstances, preEvolutions)
import Instances
import Html exposing (Html, button, div, img, input, p, span, text)
import Html.Attributes exposing (alt, class, id, placeholder, src, style, type_, value)
import Html.Events exposing (onClick, onInput)
import Http
import Json.Decode as Decode
import Task
import Action
import BoardImage
import Json.Encode as Encode
import Odds
import Replay
import Url


port pushUrl : { url : String, index : Int, groupIndex : Int, flipOpponent : Bool, choices : String, language : String } -> Cmd msg


port onSwipe : (String -> msg) -> Sub msg


port saveDecklist : { player : String, text : String } -> Cmd msg


init : { replayUrl : String, sectionIndex : Int, groupIndex : Int, flipOpponent : Bool, debug : Bool, choices : String, language : String, decklists : String } -> ( Model, Cmd Msg )
init flags =
    let
        url =
            String.trim flags.replayUrl
    in
    if String.isEmpty url then
        ( EnteringUrl "" (validLanguage flags.language) (decodeDecklists flags.decklists), Cmd.none )

    else
        let
            ctx =
                { flipOpponent = flags.flipOpponent, debug = flags.debug, choices = decodeChoices flags.choices, language = validLanguage flags.language, decklists = decodeDecklists flags.decklists }
        in
        case trainingCourtLogId url of
            Just uuid ->
                ( Loading url flags.sectionIndex flags.groupIndex ctx
                , fetchTrainingCourtLog uuid flags.sectionIndex flags.groupIndex flags.flipOpponent
                )

            Nothing ->
                ( Loading url flags.sectionIndex flags.groupIndex ctx
                , Http.get { url = url, expect = Http.expectString GotReplay }
                )


main : Program { replayUrl : String, sectionIndex : Int, groupIndex : Int, flipOpponent : Bool, debug : Bool, choices : String, language : String, decklists : String } Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions =
            \_ ->
                Sub.batch
                    [ onSwipe GotSwipe
                    , Browser.Events.onKeyDown
                        (Decode.map KeyDown (Decode.field "key" Decode.string))
                    ]
        }



-- MODEL


type alias CardAttack =
    { name : String
    , cost : List String
    , damage : String
    , effect : String
    }


type alias CardAbility =
    { abilityType : String
    , name : String
    , effect : String
    }


{-| A weakness or resistance: the Energy type and what it does ("x2", "-30"). -}
type alias CardMatchup =
    { energy : String
    , value : String
    }


{-| What only a Pokémon has. -}
type alias CardStats =
    { hp : Maybe String
    , types : List String
    , weakness : Maybe CardMatchup
    , resistance : Maybe CardMatchup
    , retreat : List String
    , evolvesFrom : Maybe String
    }


{-| What a card says in a language other than English. The English data stays
what the replay's own names are matched against; this is only shown. -}
type alias CardText =
    { name : String
    , attacks : List CardAttack
    , abilities : List CardAbility
    , rule : Maybe String
    }


type alias CardData =
    { imageUrl : Maybe String
    , attacks : List CardAttack
    , abilities : List CardAbility
    , category : Maybe String
    , name : Maybe String
    , regulation : Maybe String
    , subtypes : List String
    , rule : Maybe String
    , stats : Maybe CardStats
    , localized : Maybe CardText
    }


type MoveKind
    = IsAbility
    | IsAttack


type alias MoveHighlight =
    { phrase : String
    , kind : Maybe MoveKind
    , cardId : String
    }


type alias DamageInfo =
    { breakdownLines : List String
    }


type alias HandState =
    { red : List (Maybe Action.CardRef)
    , blue : List (Maybe Action.CardRef)
    }


emptyHand : HandState
emptyHand =
    { red = [], blue = [] }


type alias BenchState =
    { red : List Action.CardRef
    , blue : List Action.CardRef
    }


emptyBench : BenchState
emptyBench =
    { red = [], blue = [] }


{-| The card that was played in the current action group, plus cards
discarded as part of the effect and cards drawn as a result of it.
-}
type alias PlayerCards =
    { discarded : List (Maybe Action.CardRef)
    , shuffled : List (Maybe Action.CardRef)
    , drawn : List (Maybe Action.CardRef)
    , benched : List (Maybe Action.CardRef)
    }


emptyPlayerCards : PlayerCards
emptyPlayerCards =
    { discarded = [], shuffled = [], drawn = [], benched = [] }


type alias CurrentPlay =
    { player : String
    -- Nothing = prize-taking action (no single card played)
    , card : Maybe Action.CardRef
    -- per-player card buckets (red = local recorder, blue = opponent)
    , red : PlayerCards
    , blue : PlayerCards
    -- True for a prize-taking action (its "drawn" cards are prizes)
    , tookPrize : Bool
    -- True for an activated Energy or Tool ("X was activated.")
    , activated : Bool
    }


type DeckTab
    = KnownTab
    | UnknownTab
    | DecklistTab


type PileKind
    = DiscardPile
    | PrizePile
    | DeckPile DeckTab


type CardPopup
    = FetchingCard String String
    | FetchingMove String String
    | ShowingCard String CardData
    | ShowingMove CardData String
    | ShowingDamageInfo DamageInfo
    | CardNotFound String
    | ShowingPile PileKind String (Maybe CardPopup)
    | -- A Pokémon with what is attached to or under it, as a gallery; the Int is
      -- the card being shown large.
      ShowingStack (List ( Action.CardRef, Int )) Int
    | -- The halves of a Legendary Stadium, shown together as one picture.
      ShowingHalves (List Action.CardRef)
    | -- Debug: the picture of the current position that BoardImage draws.
      ShowingBoardImage


type alias ViewContext =
    { flipOpponent : Bool
    , debug : Bool
    , -- Which same-name Pokémon the user says a line means, keyed "section.group.line.role".
      choices : Dict String Int
    , -- The language of the big card's text and pictures (a code in CardSource.languages).
      language : String
    , -- The decklists the user pasted, by player name (kept in the browser, so every replay of that player has it).
      decklists : Dict String String
    }


type Model
    = EnteringUrl String String (Dict String String)
    | Loading String Int Int ViewContext
    | Retrying String Int Int ViewContext
    | Loaded String Replay.Replay Int Int (Maybe CardPopup) (Dict String CardData) ViewContext
    | Failed String String


currentUrl : Model -> String
currentUrl model =
    case model of
        EnteringUrl url _ _ ->
            url

        Loading url _ _ _ ->
            url

        Retrying url _ _ _ ->
            url

        Loaded url _ _ _ _ _ _ ->
            url

        Failed url _ ->
            url


currentFlipOpponent : Model -> Bool
currentFlipOpponent model =
    case model of
        Loading _ _ _ ctx ->
            ctx.flipOpponent

        Retrying _ _ _ ctx ->
            ctx.flipOpponent

        Loaded _ _ _ _ _ _ ctx ->
            ctx.flipOpponent

        _ ->
            False


currentLanguage : Model -> String
currentLanguage model =
    case model of
        EnteringUrl _ language _ ->
            language

        Loading _ _ _ ctx ->
            ctx.language

        Retrying _ _ _ ctx ->
            ctx.language

        Loaded _ _ _ _ _ _ ctx ->
            ctx.language

        Failed _ _ ->
            "en"


currentDecklists : Model -> Dict String String
currentDecklists model =
    case model of
        EnteringUrl _ _ decklists ->
            decklists

        Loading _ _ _ ctx ->
            ctx.decklists

        Retrying _ _ _ ctx ->
            ctx.decklists

        Loaded _ _ _ _ _ _ ctx ->
            ctx.decklists

        Failed _ _ ->
            Dict.empty


{-| The decklists saved in the browser: a JSON object of player name to pasted text. -}
decodeDecklists : String -> Dict String String
decodeDecklists text =
    Decode.decodeString (Decode.dict Decode.string) text |> Result.withDefault Dict.empty


{-| A saved language that is still one the server has, else English. -}
validLanguage : String -> String
validLanguage code =
    if List.member code (List.map Tuple.first CardSource.languages) then
        code

    else
        "en"


currentChoices : Model -> Dict String Int
currentChoices model =
    case model of
        Loading _ _ _ ctx ->
            ctx.choices

        Retrying _ _ _ ctx ->
            ctx.choices

        Loaded _ _ _ _ _ _ ctx ->
            ctx.choices

        _ ->
            Dict.empty


-- CHOICES: which same-name Pokémon a line means
--
-- Keyed "section.group.line.role" (line 0 is the group's top line, then the
-- details; role is which Pokémon on that line). Stored in the page URL as
-- "choices=6.4.1.0:5,..." (key:instance) and, for the fixtures, in a
-- replay_fixtures/<name>.choices file next to the log.


choiceKey : Int -> Int -> Int -> Int -> String
choiceKey section group line role =
    String.join "." (List.map String.fromInt [ section, group, line, role ])


encodeChoices : Dict String Int -> String
encodeChoices choices =
    Dict.toList choices
        |> List.sortBy Tuple.first
        |> List.map (\( k, v ) -> k ++ ":" ++ String.fromInt v)
        |> String.join ","


decodeChoices : String -> Dict String Int
decodeChoices raw =
    raw
        |> String.split ","
        |> List.filterMap
            (\entry ->
                case String.split ":" (String.trim entry) of
                    [ key, value ] ->
                        if List.length (String.split "." key) == 4 && List.all (\part -> String.toInt part /= Nothing) (String.split "." key) then
                            String.toInt value |> Maybe.map (\v -> ( key, v ))

                        else
                            Nothing

                    _ ->
                        Nothing
            )
        |> Dict.fromList


{-| The choices that apply to one group, keyed (line, role) for Enrich. -}
groupChoicesFor : Dict String Int -> Int -> Int -> Dict ( Int, Int ) Int
groupChoicesFor choices section group =
    let
        prefix =
            String.fromInt section ++ "." ++ String.fromInt group ++ "."
    in
    Dict.foldl
        (\key iid acc ->
            if String.startsWith prefix key then
                case String.split "." (String.dropLeft (String.length prefix) key) of
                    [ line, role ] ->
                        case ( String.toInt line, String.toInt role ) of
                            ( Just l, Just r ) ->
                                Dict.insert ( l, r ) iid acc

                            _ ->
                                acc

                    _ ->
                        acc

            else
                acc
        )
        Dict.empty
        choices


currentDebug : Model -> Bool
currentDebug model =
    case model of
        Loading _ _ _ ctx ->
            ctx.debug

        Retrying _ _ _ ctx ->
            ctx.debug

        Loaded _ _ _ _ _ _ ctx ->
            ctx.debug

        _ ->
            False



-- UPDATE


type Msg
    = UrlChanged String
    | LoadClicked
    | GotReplay (Result Http.Error String)
    | GotTrainingCourtLog Int Int Bool (Result Http.Error String)
    | FirstSection
    | PrevSection
    | NextSection
    | LastSection
    | GotSwipe String
    | KeyDown String
    | CardClicked String String
    | StackClicked (List ( Action.CardRef, Int )) Int
    | HalvesClicked (List Action.CardRef)
    | StackSelected Int
    | GotSidecarChoices (Result Http.Error String)
    | ChoiceMade String Int
    | ResetChoices
    | ShowBoardImage
    | GoToGroup Int Int
    | StackStep Int
    | DiscardClicked String
    | DeckClicked String
    | DeckTabChosen DeckTab
    | DecklistChanged String String
    | PrizesClicked String
    | PileCardClicked String String
    | MoveClicked String String
    | DamageClicked DamageInfo
    | GotCards (List Action.CardRef) (Result Http.Error String)
    | GotFallbackCards (List Action.CardRef) (Result Http.Error String)
    | LanguageSelected String
    | GotTranslations String (List Action.CardRef) (Result Http.Error String)
    | CloseCard
    | NoOp


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        UrlChanged url ->
            ( EnteringUrl url (currentLanguage model) (currentDecklists model), Cmd.none )

        LoadClicked ->
            let
                url =
                    currentUrl model |> String.trim

                flip =
                    currentFlipOpponent model

                debug =
                    currentDebug model
            in
            if String.isEmpty url then
                ( model, Cmd.none )

            else
                let
                    ctx =
                        { flipOpponent = flip, debug = debug, choices = currentChoices model, language = currentLanguage model, decklists = currentDecklists model }
                in
                case trainingCourtLogId url of
                    Just uuid ->
                        ( Loading url 0 0 ctx
                        , fetchTrainingCourtLog uuid 0 0 flip
                        )

                    Nothing ->
                        ( Loading url 0 0 ctx
                        , Http.get { url = url, expect = Http.expectString GotReplay }
                        )

        GotReplay result ->
            case model of
                Loading url idx gIdx ctx ->
                    case result of
                        Ok content ->
                            loadReplay url idx gIdx ctx content

                        Err Http.NetworkError ->
                            ( Retrying url idx gIdx ctx
                            , Http.get { url = proxyUrl url, expect = Http.expectString GotReplay }
                            )

                        Err err ->
                            ( Failed url (httpErrorToString err), Cmd.none )

                Retrying url idx gIdx ctx ->
                    case result of
                        Ok content ->
                            loadReplay url idx gIdx ctx content

                        Err err ->
                            ( Failed url (httpErrorToString err), Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotTrainingCourtLog idx gIdx flip result ->
            case model of
                Loading url _ _ ctx ->
                    case result of
                        Ok content ->
                            loadReplay url idx gIdx ctx content

                        Err err ->
                            ( Failed url (httpErrorToString err), Cmd.none )

                _ ->
                    ( model, Cmd.none )

        FirstSection ->
            case model of
                Loaded url replay _ _ _ cache ctx ->
                    ( Loaded url replay 0 0 Nothing cache ctx
                    , Cmd.batch
                        [ pushUrl { url = url, index = 0, groupIndex = 0, flipOpponent = ctx.flipOpponent, choices = encodeChoices ctx.choices, language = ctx.language }
                        , scrollToTop
                        , Cmd.none
                        ]
                    )

                _ ->
                    ( model, Cmd.none )

        PrevSection ->
            case model of
                Loaded url replay i g _ cache ctx ->
                    if g > 0 then
                        ( Loaded url replay i (g - 1) Nothing cache ctx
                        , Cmd.batch
                            [ pushUrl { url = url, index = i, groupIndex = g - 1, flipOpponent = ctx.flipOpponent, choices = encodeChoices ctx.choices, language = ctx.language }
                            , scrollToTop
                            , Cmd.none
                            ]
                        )

                    else if i > 0 then
                        let
                            newI =
                                i - 1

                            prevSection =
                                replay.sections |> List.drop newI |> List.head

                            prevCount =
                                prevSection |> Maybe.map sectionGroupCount |> Maybe.withDefault 1

                            newG =
                                max 0 (prevCount - 1)
                        in
                        ( Loaded url replay newI newG Nothing cache ctx
                        , Cmd.batch
                            [ pushUrl { url = url, index = newI, groupIndex = newG, flipOpponent = ctx.flipOpponent, choices = encodeChoices ctx.choices, language = ctx.language }
                            , scrollToTop
                            , Cmd.none
                            ]
                        )

                    else
                        ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        NextSection ->
            case model of
                Loaded url replay i g _ cache ctx ->
                    let
                        currentSection =
                            replay.sections |> List.drop i |> List.head

                        totalGroups =
                            currentSection |> Maybe.map sectionGroupCount |> Maybe.withDefault 1

                        totalSections =
                            List.length replay.sections
                    in
                    if g < totalGroups - 1 then
                        ( Loaded url replay i (g + 1) Nothing cache ctx
                        , Cmd.batch
                            [ pushUrl { url = url, index = i, groupIndex = g + 1, flipOpponent = ctx.flipOpponent, choices = encodeChoices ctx.choices, language = ctx.language }
                            , scrollToTop
                            , Cmd.none
                            ]
                        )

                    else if i < totalSections - 1 then
                        ( Loaded url replay (i + 1) 0 Nothing cache ctx
                        , Cmd.batch
                            [ pushUrl { url = url, index = i + 1, groupIndex = 0, flipOpponent = ctx.flipOpponent, choices = encodeChoices ctx.choices, language = ctx.language }
                            , scrollToTop
                            , Cmd.none
                            ]
                        )

                    else
                        ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        LastSection ->
            case model of
                Loaded url replay _ _ _ cache ctx ->
                    let
                        lastI =
                            List.length replay.sections - 1

                        lastSection =
                            replay.sections |> List.drop lastI |> List.head

                        lastCount =
                            lastSection |> Maybe.map sectionGroupCount |> Maybe.withDefault 1

                        lastG =
                            max 0 (lastCount - 1)
                    in
                    ( Loaded url replay lastI lastG Nothing cache ctx
                    , Cmd.batch
                        [ pushUrl { url = url, index = lastI, groupIndex = lastG, flipOpponent = ctx.flipOpponent, choices = encodeChoices ctx.choices, language = ctx.language }
                        , scrollToTop
                        , Cmd.none
                        ]
                    )

                _ ->
                    ( model, Cmd.none )

        GotSwipe direction ->
            case direction of
                "left" ->
                    update NextSection model

                "right" ->
                    update PrevSection model

                _ ->
                    ( model, Cmd.none )

        KeyDown key ->
            case ( key, model ) of
                -- With a gallery open the arrows page through it...
                ( "ArrowLeft", Loaded _ _ _ _ (Just (ShowingStack _ _)) _ _ ) ->
                    update (StackStep -1) model

                ( "ArrowRight", Loaded _ _ _ _ (Just (ShowingStack _ _)) _ _ ) ->
                    update (StackStep 1) model

                -- ...and with any other modal open they do nothing (they must not
                -- move the game history behind it).
                ( "ArrowLeft", Loaded _ _ _ _ (Just _) _ _ ) ->
                    ( model, Cmd.none )

                ( "ArrowRight", Loaded _ _ _ _ (Just _) _ _ ) ->
                    ( model, Cmd.none )

                ( "ArrowLeft", _ ) ->
                    update PrevSection model

                ( "ArrowRight", _ ) ->
                    update NextSection model

                ( "Escape", _ ) ->
                    -- Same as clicking the backdrop: closes the topmost modal.
                    update CloseCard model

                _ ->
                    ( model, Cmd.none )

        CardClicked id fallbackName ->
            case model of
                Loaded url replay i g _ cache ctx ->
                    case Dict.get id cache of
                        Just cardData ->
                            ( Loaded url replay i g (Just (ShowingCard id cardData)) cache ctx, Cmd.none )

                        Nothing ->
                            case ( basicEnergyCardData fallbackName, CardSource.lookupFor { id = id, name = fallbackName } ) of
                                ( Just energy, _ ) ->
                                    ( Loaded url replay i g (Just (ShowingCard id energy)) cache ctx, Cmd.none )

                                ( Nothing, Just _ ) ->
                                    ( Loaded url replay i g (Just (FetchingCard id fallbackName)) cache ctx
                                    , fetchCards [ { id = id, name = fallbackName } ]
                                    )

                                ( Nothing, Nothing ) ->
                                    ( Loaded url replay i g (Just (CardNotFound id)) cache ctx, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        StackClicked cards index ->
            case model of
                Loaded url replay i g _ cache ctx ->
                    ( Loaded url replay i g (Just (ShowingStack cards index)) cache ctx
                    , fetchMissingCards cache (List.map Tuple.first cards)
                    )

                _ ->
                    ( model, Cmd.none )

        HalvesClicked cards ->
            case model of
                Loaded url replay i g _ cache ctx ->
                    ( Loaded url replay i g (Just (ShowingHalves cards)) cache ctx
                    , fetchMissingCards cache cards
                    )

                _ ->
                    ( model, Cmd.none )

        GotSidecarChoices result ->
            case ( model, result ) of
                ( Loaded url replay i g popup cache ctx, Ok body ) ->
                    let
                        saved =
                            decodeChoices (String.trim body |> String.replace "choices=" "")
                    in
                    if Dict.isEmpty saved then
                        ( model, Cmd.none )

                    else
                        -- Ones already chosen (from the URL) win over the saved ones.
                        ( Loaded url replay i g popup cache { ctx | choices = Dict.union ctx.choices saved }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        ChoiceMade key iid ->
            case model of
                Loaded url replay i g popup cache ctx ->
                    let
                        choices =
                            -- Choosing the one already chosen takes the choice back
                            -- (the guess applies again).
                            if Dict.get key ctx.choices == Just iid then
                                Dict.remove key ctx.choices

                            else
                                Dict.insert key iid ctx.choices
                    in
                    ( Loaded url replay i g popup cache { ctx | choices = choices }
                    , pushUrl { url = url, index = i, groupIndex = g, flipOpponent = ctx.flipOpponent, choices = encodeChoices choices, language = ctx.language }
                    )

                _ ->
                    ( model, Cmd.none )

        ResetChoices ->
            case model of
                Loaded url replay i g popup cache ctx ->
                    ( Loaded url replay i g popup cache { ctx | choices = Dict.empty }
                    , pushUrl { url = url, index = i, groupIndex = g, flipOpponent = ctx.flipOpponent, choices = "", language = ctx.language }
                    )

                _ ->
                    ( model, Cmd.none )

        ShowBoardImage ->
            case model of
                Loaded url replay i g _ cache ctx ->
                    ( Loaded url replay i g (Just ShowingBoardImage) cache ctx, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GoToGroup section group ->
            case model of
                Loaded url replay _ _ _ cache ctx ->
                    let
                        i =
                            clampIndex replay.sections section

                        g =
                            replay.sections
                                |> List.drop i
                                |> List.head
                                |> Maybe.map (\sec -> clampIndex (List.range 1 (sectionGroupCount sec)) group)
                                |> Maybe.withDefault 0
                    in
                    ( Loaded url replay i g Nothing cache ctx
                    , Cmd.batch
                        [ pushUrl { url = url, index = i, groupIndex = g, flipOpponent = ctx.flipOpponent, choices = encodeChoices ctx.choices, language = ctx.language }
                        , scrollToTop
                        , Cmd.none
                        ]
                    )

                _ ->
                    ( model, Cmd.none )

        StackSelected index ->
            case model of
                Loaded url replay i g (Just (ShowingStack cards _)) cache ctx ->
                    ( Loaded url replay i g (Just (ShowingStack cards (clampIndex cards index))) cache ctx, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        StackStep delta ->
            case model of
                Loaded url replay i g (Just (ShowingStack cards index)) cache ctx ->
                    ( Loaded url replay i g (Just (ShowingStack cards (clampIndex cards (index + delta)))) cache ctx, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        DiscardClicked player ->
            case model of
                Loaded url replay i g _ cache ctx ->
                    ( Loaded url replay i g (Just (ShowingPile DiscardPile player Nothing)) cache ctx, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        DeckClicked player ->
            case model of
                Loaded url replay i g _ cache ctx ->
                    ( Loaded url replay i g (Just (ShowingPile (DeckPile KnownTab) player Nothing)) cache ctx
                    , fetchDeckCards cache (Dict.get player ctx.decklists |> Maybe.withDefault "")
                    )

                _ ->
                    ( model, Cmd.none )

        DeckTabChosen tab ->
            case model of
                Loaded url replay i g (Just (ShowingPile (DeckPile _) player inner)) cache ctx ->
                    ( Loaded url replay i g (Just (ShowingPile (DeckPile tab) player inner)) cache ctx
                    , fetchDeckCards cache (Dict.get player ctx.decklists |> Maybe.withDefault "")
                    )

                _ ->
                    ( model, Cmd.none )

        DecklistChanged player text ->
            case model of
                Loaded url replay i g popup cache ctx ->
                    ( Loaded url replay i g popup cache { ctx | decklists = Dict.insert player text ctx.decklists }
                    , Cmd.batch [ saveDecklist { player = player, text = text }, fetchDeckCards cache text ]
                    )

                _ ->
                    ( model, Cmd.none )

        PrizesClicked player ->
            case model of
                Loaded url replay i g _ cache ctx ->
                    ( Loaded url replay i g (Just (ShowingPile PrizePile player Nothing)) cache ctx, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        PileCardClicked id fallbackName ->
            -- A card clicked inside a pile modal (discard / prizes) opens the big card on top
            -- of it; closing it returns to the modal.
            case model of
                Loaded url replay i g (Just (ShowingPile kind player _)) cache ctx ->
                    let
                        open inner cmd =
                            ( Loaded url replay i g (Just (ShowingPile kind player (Just inner))) cache ctx, cmd )
                    in
                    case Dict.get id cache of
                        Just cardData ->
                            open (ShowingCard id cardData) Cmd.none

                        Nothing ->
                            case ( basicEnergyCardData fallbackName, CardSource.lookupFor { id = id, name = fallbackName } ) of
                                ( Just energy, _ ) ->
                                    open (ShowingCard id energy) Cmd.none

                                ( Nothing, Just _ ) ->
                                    open (FetchingCard id fallbackName) (fetchCards [ { id = id, name = fallbackName } ])

                                ( Nothing, Nothing ) ->
                                    open (CardNotFound id) Cmd.none

                _ ->
                    ( model, Cmd.none )

        MoveClicked cardId moveName ->
            case model of
                Loaded url replay i g _ cache ctx ->
                    case Dict.get cardId cache of
                        Just cardData ->
                            ( Loaded url replay i g (Just (ShowingMove cardData moveName)) cache ctx, Cmd.none )

                        Nothing ->
                            case CardSource.lookupFor { id = cardId, name = cardId } of
                                Just _ ->
                                    ( Loaded url replay i g (Just (FetchingMove cardId moveName)) cache ctx
                                    , fetchCards [ { id = cardId, name = cardId } ]
                                    )

                                Nothing ->
                                    ( Loaded url replay i g (Just (CardNotFound cardId)) cache ctx, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        DamageClicked info ->
            case model of
                Loaded url replay i g _ cache ctx ->
                    ( Loaded url replay i g (Just (ShowingDamageInfo info)) cache ctx, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotCards refs result ->
            case model of
                Loaded url replay i g outerPopup cache ctx ->
                    case result of
                        Ok body ->
                            let
                                answer =
                                    CardSource.decodeResponse body |> Maybe.withDefault { cards = [], errors = [] }

                                byKey =
                                    answer.cards |> List.map (\c -> ( c.key, c )) |> Dict.fromList

                                found =
                                    refs
                                        |> List.filterMap
                                            (\ref ->
                                                CardSource.lookupFor ref
                                                    |> Maybe.andThen (\lookup -> Dict.get lookup.key byKey)
                                                    |> Maybe.map (\c -> ( ref.id, withExactImage ref (apiCardToCardData c) ))
                                            )

                                newCache =
                                    List.foldl (\( id, data ) acc -> Dict.insert id data acc) cache found

                                unresolved =
                                    refs |> List.filter (\ref -> not (Dict.member ref.id newCache))
                            in
                            ( Loaded url replay i g (resolveCardPopup newCache (List.map .id unresolved) outerPopup) newCache ctx
                            , Cmd.batch
                                [ fetchFallbackCards unresolved
                                , fetchTranslations ctx.language (refs |> List.filter (\ref -> Dict.member ref.id newCache))
                                ]
                            )

                        Err _ ->
                            ( Loaded url replay i g (resolveCardPopup cache [] outerPopup) cache ctx, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotFallbackCards refs result ->
            case model of
                Loaded url replay i g outerPopup cache ctx ->
                    let
                        cards =
                            case result of
                                Ok body ->
                                    CardSource.decodeResponse body |> Maybe.map .cards |> Maybe.withDefault []

                                Err _ ->
                                    []

                        byKey =
                            cards |> List.map (\c -> ( c.key, c )) |> Dict.fromList

                        byName =
                            cards |> List.map (\c -> ( CardSource.nameKey c.name, c )) |> Dict.fromList

                        found =
                            refs
                                |> List.filterMap
                                    (\ref ->
                                        (case CardSource.energyLookup ref of
                                            Just lookup ->
                                                Dict.get lookup.key byKey

                                            Nothing ->
                                                Dict.get (CardSource.nameKey ref.name) byName
                                        )
                                            |> Maybe.map (\c -> withExactImage ref (apiCardToCardData c))
                                            |> orElseMaybe (imageOnlyCardData ref)
                                            |> Maybe.map (\data -> ( ref.id, data ))
                                    )

                        newCache =
                            List.foldl (\( id, data ) acc -> Dict.insert id data acc) cache found
                    in
                    ( Loaded url replay i g (resolveCardPopup newCache [] outerPopup) newCache ctx
                    , fetchTranslations ctx.language (refs |> List.filter (\ref -> Dict.member ref.id newCache))
                    )

                _ ->
                    ( model, Cmd.none )

        LanguageSelected code ->
            case model of
                Loaded url replay i g popup cache ctx ->
                    let
                        language =
                            validLanguage code

                        refs =
                            cache
                                |> Dict.toList
                                |> List.map (\( id, data ) -> { id = id, name = Maybe.withDefault id data.name })
                    in
                    ( Loaded url replay i g popup cache { ctx | language = language }
                    , Cmd.batch
                        [ pushUrl { url = url, index = i, groupIndex = g, flipOpponent = ctx.flipOpponent, choices = encodeChoices ctx.choices, language = language }
                        , fetchTranslations language refs
                        ]
                    )

                _ ->
                    ( model, Cmd.none )

        GotTranslations language refs result ->
            case ( model, result ) of
                ( Loaded url replay i g popup cache ctx, Ok body ) ->
                    if language /= ctx.language then
                        -- The reader has moved on to another language since.
                        ( model, Cmd.none )

                    else
                        let
                            byKey =
                                CardSource.decodeResponse body
                                    |> Maybe.map .cards
                                    |> Maybe.withDefault []
                                    |> List.map (\c -> ( c.key, c ))
                                    |> Dict.fromList

                            newCache =
                                List.foldl
                                    (\ref acc ->
                                        case
                                            ( Dict.get ref.id acc
                                            , translationLookup ref |> Maybe.andThen (\lookup -> Dict.get lookup.key byKey)
                                            )
                                        of
                                            ( Just entry, Just api ) ->
                                                Dict.insert ref.id (withTranslation language ref api entry) acc

                                            _ ->
                                                acc
                                    )
                                    cache
                                    refs

                            -- A card being shown right now changes with the rest.
                            refreshed =
                                case popup of
                                    Just (ShowingCard id _) ->
                                        Dict.get id newCache |> Maybe.map (ShowingCard id) |> orElseMaybe popup

                                    _ ->
                                        popup
                        in
                        ( Loaded url replay i g refreshed newCache ctx, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        CloseCard ->
            case model of
                Loaded url replay i g (Just (ShowingPile kind player (Just _))) cache ctx ->
                    -- Close just the big card, back to the pile modal.
                    ( Loaded url replay i g (Just (ShowingPile kind player Nothing)) cache ctx, Cmd.none )

                Loaded url replay i g _ cache ctx ->
                    ( Loaded url replay i g Nothing cache ctx, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        NoOp ->
            ( model, Cmd.none )


{-| Open the gallery for a Pokémon and what is with it. The order is fixed:
energies, then tools (anything else attached), then the Pokémon in evolution
order, ending with the Pokémon itself, which is where it opens. `preEvos` is
nearest first, as Instances keeps it. -}
stackClicked : Dict String CardData -> List Action.CardRef -> List Action.CardRef -> Action.CardRef -> Msg
stackClicked cache preEvos attachments card =
    let
        ( energies, tools ) =
            List.partition (isEnergyAttachment cache) attachments

        -- Identical cards (three Fire Energy) sit together as one thumbnail with a
        -- count, as in the discard pile.
        stack =
            -- Energies and tools of the same name are the same card.
            groupCardsBy .name (energies ++ tools) ++ List.map (\c -> ( c, 1 )) (List.reverse preEvos ++ [ card ])
    in
    StackClicked stack (List.length stack - 1)


clampIndex : List a -> Int -> Int
clampIndex items index =
    max 0 (min (List.length items - 1) index)


{-| Fetch card data for any of these cards we don't have yet, in the
background (the gallery fills in as the data arrives). -}
fetchMissingCards : Dict String CardData -> List Action.CardRef -> Cmd Msg
fetchMissingCards cache cards =
    cards
        |> List.filter (\c -> not (Dict.member c.id cache))
        |> fetchCards


scrollToTop : Cmd Msg
scrollToTop =
    Browser.Dom.setViewportOf "action-content" 0 0
        |> Task.attempt (\_ -> NoOp)


loadReplay : String -> Int -> Int -> ViewContext -> String -> ( Model, Cmd Msg )
loadReplay url requestedIndex requestedGroupIndex ctx content =
    let
        replay =
            Replay.parse content

        index =
            min (max 0 requestedIndex) (max 0 (List.length replay.sections - 1))

        groupIndex =
            let
                section =
                    replay.sections |> List.drop index |> List.head

                maxGroup =
                    section |> Maybe.map sectionGroupCount |> Maybe.withDefault 0 |> (\n -> max 0 (n - 1))
            in
            min (max 0 requestedGroupIndex) maxGroup
    in
    if List.isEmpty replay.sections then
        ( Failed url "No replay content found — check the URL", Cmd.none )

    else
        ( Loaded url replay index groupIndex Nothing Dict.empty ctx
        , Cmd.batch
            [ pushUrl { url = url, index = index, groupIndex = groupIndex, flipOpponent = ctx.flipOpponent, choices = encodeChoices ctx.choices, language = ctx.language }
            , fetchCards (cardRefsInContent content)
            , fetchSidecarChoices url
            ]
        )


{-| Choices saved next to a fixture (`foo.txt` has `foo.choices`) are the
defaults for that replay; choices in the URL win over them. -}
fetchSidecarChoices : String -> Cmd Msg
fetchSidecarChoices url =
    if String.endsWith ".txt" url then
        Http.get
            { url = String.dropRight 4 url ++ ".choices"
            , expect = Http.expectString GotSidecarChoices
            }

    else
        Cmd.none


cardEndpoint : String
cardEndpoint =
    "https://pokedata.ovh/decklist/"


{-| How a card is asked for again in another language: by its set and number (a
card known only by name, or by a guess, is left in English). -}
translationLookup : Action.CardRef -> Maybe CardSource.Lookup
translationLookup ref =
    CardSource.lookupFor ref |> orElseMaybe (CardSource.energyLookup ref)


{-| Ask the card API for these cards, in the reader's language, all in one
request. English is asked for too: it restores what a language had changed. -}
fetchTranslations : String -> List Action.CardRef -> Cmd Msg
fetchTranslations language refs =
    let
        lines =
            refs
                |> List.filterMap translationLookup
                |> List.map .line
                |> uniqueStrings
    in
    if List.isEmpty lines then
        Cmd.none

    else
        Http.post
            { url = cardEndpoint
            , body = Http.stringBody "application/x-www-form-urlencoded" (CardSource.requestBody language lines)
            , expect = Http.expectString (GotTranslations language refs)
            }


{-| A card's cached data with the picture and the text of a language laid over
it. The English names, attacks and abilities stay in the data, since the log's own
words are matched against them; `localized` is what is shown. -}
withTranslation : String -> Action.CardRef -> CardSource.ApiCard -> CardData -> CardData
withTranslation language ref api entry =
    let
        translated =
            apiCardToCardData api

        picture =
            case CardSource.exactImageFor ref of
                Just exact ->
                    Just (CardSource.inLanguage language exact)

                Nothing ->
                    translated.imageUrl
    in
    { entry
        | imageUrl = picture |> orElseMaybe entry.imageUrl
        , localized =
            if language == "en" then
                Nothing

            else
                Just
                    { name = Maybe.withDefault "" translated.name
                    , attacks = translated.attacks
                    , abilities = translated.abilities
                    , rule = translated.rule
                    }
    }


{-| Ask the card API for these cards, all in one request. Cards whose id cannot be
turned into a set and number are left out. -}
fetchCards : List Action.CardRef -> Cmd Msg
fetchCards refs =
    let
        lines =
            refs
                |> List.filterMap CardSource.lookupFor
                |> List.map .line
                |> uniqueStrings
    in
    if List.isEmpty lines then
        Cmd.none

    else
        Http.post
            { url = cardEndpoint
            , body = Http.stringBody "application/x-www-form-urlencoded" (CardSource.requestBody "en" lines)
            , expect = Http.expectString (GotCards refs)
            }


{-| The cards the first request could not place: a basic Energy is asked for by
its type, anything else by name alone. -}
fetchFallbackCards : List Action.CardRef -> Cmd Msg
fetchFallbackCards refs =
    let
        lines =
            refs
                |> List.map
                    (\ref ->
                        CardSource.energyLookup ref
                            |> Maybe.withDefault (CardSource.nameLookup ref)
                            |> .line
                    )
                |> uniqueStrings
    in
    if List.isEmpty lines then
        Cmd.none

    else
        Http.post
            { url = cardEndpoint
            , body = Http.stringBody "application/x-www-form-urlencoded" (CardSource.requestBody "en" lines)
            , expect = Http.expectString (GotFallbackCards refs)
            }


uniqueStrings : List String -> List String
uniqueStrings =
    List.foldl (\x acc -> if List.member x acc then acc else acc ++ [ x ]) []


{-| Every card the replay mentions, once each (by id): the text has them as
"(sv8-5_71_sph) Dreepy". -}
cardRefsInContent : String -> List Action.CardRef
cardRefsInContent content =
    content
        |> String.split "("
        |> List.drop 1
        |> List.filterMap (\segment -> Action.parseCardRef ("(" ++ segment))
        |> List.foldl
            (\card ( seen, acc ) ->
                if List.member card.id seen then
                    ( seen, acc )

                else
                    ( card.id :: seen, acc ++ [ card ] )
            )
            ( [], [] )
        |> Tuple.second


{-| What an answer does to the popup waiting for a card: show it, or give up if
it is not coming (`waiting` are the ids still being tried with a fallback). -}
resolveCardPopup : Dict String CardData -> List String -> Maybe CardPopup -> Maybe CardPopup
resolveCardPopup cache waiting popup =
    let
        resolve inner =
            case inner of
                FetchingCard id _ ->
                    case Dict.get id cache of
                        Just data ->
                            if data.imageUrl == Nothing then
                                CardNotFound id

                            else
                                ShowingCard id data

                        Nothing ->
                            if List.member id waiting then
                                inner

                            else
                                CardNotFound id

                FetchingMove id move ->
                    case Dict.get id cache of
                        Just data ->
                            ShowingMove data move

                        Nothing ->
                            if List.member id waiting then
                                inner

                            else
                                CardNotFound id

                _ ->
                    inner
    in
    case popup of
        Just (ShowingPile kind player (Just inner)) ->
            Just (ShowingPile kind player (Just (resolve inner)))

        Just other ->
            Just (resolve other)

        Nothing ->
            Nothing


proxyUrl : String -> String
proxyUrl url =
    "https://api.allorigins.win/raw?url=" ++ Url.percentEncode url


-- TrainingCourt stores logs in Supabase. The anon key is public by design
-- (exposed in their open-source repo and compiled client JS).
trainingCourtSupabaseUrl : String
trainingCourtSupabaseUrl =
    "https://yuruvpbgsukqiaeduaay.supabase.co"


trainingCourtAnonKey : String
trainingCourtAnonKey =
    "eyJhbGciOiJIUzI1NiIsInR5cCI6IkpXVCJ9.eyJpc3MiOiJzdXBhYmFzZSIsInJlZiI6Inl1cnV2cGJnc3VrcWlhZWR1YWF5Iiwicm9sZSI6ImFub24iLCJpYXQiOjE3MjM2NDA2MDcsImV4cCI6MjAzOTIxNjYwN30.GtRRwMpiMMmbcpUci9xXqthWhgL5daKvsUZUaRgFPkI"


{-| Extract the log UUID from a TrainingCourt share URL, e.g.
"https://trainingcourt.app/ptcg/logs/7b9b2ec2-..." → Just "7b9b2ec2-..."
-}
trainingCourtLogId : String -> Maybe String
trainingCourtLogId url =
    case String.split "trainingcourt.app/ptcg/logs/" url of
        [ _, rest ] ->
            let
                uuid =
                    rest |> String.split "?" |> List.head |> Maybe.withDefault ""
            in
            if String.isEmpty uuid then
                Nothing

            else
                Just uuid

        _ ->
            Nothing


fetchTrainingCourtLog : String -> Int -> Int -> Bool -> Cmd Msg
fetchTrainingCourtLog uuid idx gIdx flip =
    Http.request
        { method = "GET"
        , headers =
            [ Http.header "apikey" trainingCourtAnonKey
            , Http.header "Authorization" ("Bearer " ++ trainingCourtAnonKey)
            ]
        , url =
            trainingCourtSupabaseUrl
                ++ "/rest/v1/logs?select=log&id=eq."
                ++ uuid
        , body = Http.emptyBody
        , expect =
            Http.expectJson
                (GotTrainingCourtLog idx gIdx flip)
                (Decode.index 0 (Decode.field "log" Decode.string))
        , timeout = Nothing
        , tracker = Nothing
        }


{-| The picture of a basic Energy by its type, shown until (or if) the card API
has a picture for the exact card. The eight basics are SVE 1 to 8. -}
basicEnergyImageUrl : String -> Maybe String
basicEnergyImageUrl name =
    CardSource.energyTypeNumber name
        |> Maybe.map (\n -> "https://images.pokedata.ovh/en/SVE/" ++ String.fromInt n)


basicEnergyColor : String -> Maybe String
basicEnergyColor apiName =
    let
        key =
            if String.startsWith "Basic " apiName then
                String.dropLeft 6 apiName

            else
                apiName
    in
    case key of
        "Grass Energy" ->
            Just "#4ade80"

        "Water Energy" ->
            Just "#60a5fa"

        "Fire Energy" ->
            Just "#f87171"

        "Lightning Energy" ->
            Just "#facc15"

        "Fighting Energy" ->
            Just "#fb923c"

        "Psychic Energy" ->
            Just "#c084fc"

        "Darkness Energy" ->
            Just "#818cf8"

        "Metal Energy" ->
            Just "#94a3b8"

        _ ->
            Nothing


abbreviateCardName : String -> String
abbreviateCardName name =
    name
        |> String.words
        |> List.filterMap (String.uncons >> Maybe.map (Tuple.first >> String.fromChar))
        |> String.concat
        |> String.left 3
        |> String.toUpper


{-| An alternate print the card API cannot describe by its own id shows the exact
picture the image server has for it, whatever card the data came from. -}
withExactImage : Action.CardRef -> CardData -> CardData
withExactImage ref data =
    case CardSource.exactImageFor ref of
        Just url ->
            { data | imageUrl = Just url }

        Nothing ->
            data


{-| When even the fallbacks found no data, an alternate print still has its
picture: a card with just that and its name. -}
imageOnlyCardData : Action.CardRef -> Maybe CardData
imageOnlyCardData ref =
    CardSource.exactImageFor ref
        |> Maybe.map
            (\url ->
                { imageUrl = Just url
                , attacks = []
                , abilities = []
                , category = Nothing
                , name = Just ref.name
                , regulation = Nothing
                , subtypes = []
                , rule = Nothing
                , stats = Nothing
                , localized = Nothing
                }
            )


apiCardToCardData : CardSource.ApiCard -> CardData
apiCardToCardData card =
    { imageUrl = Just card.image
    , attacks =
        card.attacks
            |> List.map (\a -> { name = a.name, cost = a.cost, damage = a.damage, effect = a.text })
    , abilities =
        card.abilities
            |> List.map (\a -> { abilityType = "Ability", name = a.name, effect = a.text })
    , category = Just card.category
    , name = Just card.name
    , regulation = card.regulation
    , subtypes = card.subtypes
    , rule = card.rule
    , stats =
        if card.category == "pokemon" then
            Just
                { hp = card.hp
                , types = card.types
                , weakness = card.weakness |> Maybe.map (\m -> { energy = m.energy, value = m.value })
                , resistance = card.resistance |> Maybe.map (\m -> { energy = m.energy, value = m.value })
                , retreat = card.retreatCost
                , evolvesFrom = card.evolvesFrom
                }

        else
            Nothing
    , localized = Nothing
    }


httpErrorToString : Http.Error -> String
httpErrorToString err =
    case err of
        Http.BadUrl _ ->
            "Invalid URL"

        Http.Timeout ->
            "Request timed out"

        Http.NetworkError ->
            "Network error — check your connection"

        Http.BadStatus 404 ->
            "No replay content found — check the URL"

        Http.BadStatus status ->
            "Server error (" ++ String.fromInt status ++ ")"

        Http.BadBody _ ->
            "Unexpected response format"



-- HAND STATE


addCard : String -> String -> Maybe Action.CardRef -> HandState -> HandState
addCard red player card hand =
    if player == red then
        { hand | red = hand.red ++ [ card ] }
    else
        { hand | blue = hand.blue ++ [ card ] }


addUnknowns : String -> String -> Int -> HandState -> HandState
addUnknowns red player n hand =
    List.foldl (\_ h -> addCard red player Nothing h) hand (List.repeat n ())


addKnownCards : String -> String -> List Action.CardRef -> HandState -> HandState
addKnownCards red player cards hand =
    List.foldl (\c h -> addCard red player (Just c) h) hand cards


cardIsInHand : String -> String -> String -> HandState -> Bool
cardIsInHand red player cardId hand =
    let
        playerHand =
            if player == red then
                hand.red

            else
                hand.blue
    in
    List.any
        (\slot ->
            case slot of
                Just c ->
                    c.id == cardId

                Nothing ->
                    False
        )
        playerHand


{-| Take a card out of a hand: the known card with that id if there is one, else
a known card of the same name (an energy or trainer is the same card whatever its
id), else one of the hidden cards. -}
removeCard : String -> String -> Action.CardRef -> HandState -> HandState
removeCard red player card hand =
    let
        removeFirst matches list =
            case list of
                [] ->
                    Nothing

                x :: rest ->
                    if matches x then
                        Just rest

                    else
                        removeFirst matches rest |> Maybe.map (\r -> x :: r)

        isId slot =
            Maybe.map .id slot == Just card.id

        isName slot =
            Maybe.map .name slot == Just card.name

        isHidden slot =
            slot == Nothing

        attempt list =
            removeFirst isId list
                |> orElseMaybe (removeFirst isName list)
                |> orElseMaybe (removeFirst isHidden list)
                |> Maybe.withDefault list
    in
    if player == red then
        { hand | red = attempt hand.red }

    else
        { hand | blue = attempt hand.blue }


removeN : String -> String -> Int -> HandState -> HandState
removeN red player n hand =
    let
        dropLast count list =
            List.take (max 0 (List.length list - count)) list
    in
    if player == red then
        { hand | red = dropLast n hand.red }
    else
        { hand | blue = dropLast n hand.blue }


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


{-| Remove the last N Nothing slots from a hand side.
Used to strip unknown drawn cards out of the hand display when showing them in
the played panel instead.
-}
removeLastNUnknowns : Int -> List (Maybe Action.CardRef) -> List (Maybe Action.CardRef)
removeLastNUnknowns n handSide =
    handSide
        |> List.reverse
        |> List.foldl
            (\card ( remaining, acc ) ->
                if remaining > 0 && card == Nothing then
                    ( remaining - 1, acc )

                else
                    ( remaining, card :: acc )
            )
            ( n, [] )
        |> Tuple.second


{-| Remove cards that were benched this turn from the bench display, so they
only appear in the play-info "Benched" section when that option is enabled.
Known cards are matched by id; unknown benched cards remove from the tail.
-}
stripDrawnFromHandSide : List (Maybe Action.CardRef) -> List (Maybe Action.CardRef) -> List (Maybe Action.CardRef)
stripDrawnFromHandSide drawn handSide =
    let
        unknownCount =
            List.length (List.filter ((==) Nothing) drawn)
    in
    handSide
        |> removeKnownFromHandSide (List.filterMap identity drawn)
        |> removeLastNUnknowns unknownCount


{-| Remove the first occurrence of each card (matched by id) from a hand side.
Used to strip drawn cards out of the hand display when showing them in the
played panel instead.
-}
removeKnownFromHandSide : List Action.CardRef -> List (Maybe Action.CardRef) -> List (Maybe Action.CardRef)
removeKnownFromHandSide toRemove handSide =
    List.foldl
        (\ref acc ->
            let
                go remaining =
                    case remaining of
                        [] ->
                            []

                        (Just c :: rest) ->
                            if c.id == ref.id then
                                rest

                            else
                                Just c :: go rest

                        (Nothing :: rest) ->
                            Nothing :: go rest
            in
            go acc
        )
        handSide
        toRemove



{-| Hand tracker: applies only the explicit moves in the group (see Enrich). -}
applyGroupToHand : String -> HandState -> Action.ActionGroup -> HandState
applyGroupToHand red hand group =
    List.foldl (applyMoveToHand red) hand group.moves


applyMoveToHand : String -> Action.Move -> HandState -> HandState
applyMoveToHand red m hand =
    let
        afterRemove =
            if m.from == Action.ZHand then
                if List.isEmpty m.cards then
                    removeN red m.player m.count hand

                else
                    List.foldl (\c h -> removeCard red m.player c h) hand m.cards

            else
                hand
    in
    if m.to == Action.ZHand then
        if List.isEmpty m.cards then
            addUnknowns red m.player m.count afterRemove

        else
            addKnownCards red m.player m.cards afterRemove

    else
        afterRemove


{-| Every group up to (sectionIndex, groupIndex), each flagged with whether it is
in the Setup section and with where it sits in the log. -}
collectAllGroups : Replay.Replay -> Int -> Int -> List { isSetup : Bool, section : Int, group : Int, raw : Action.ActionGroup }
collectAllGroups replay sectionIndex groupIndex =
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

                    wanted =
                        if si < sectionIndex then
                            groups

                        else if si == sectionIndex then
                            List.take (groupIndex + 1) groups

                        else
                            []
                in
                List.indexedMap (\gi g -> { isSetup = isSetup, section = si, group = gi, raw = g }) wanted
            )
        |> List.concat


{-| Every group of the replay, enriched, with where it sits. A prefix of this is
what enriching only up to that point would give, so views can enrich once and
take the part they need. -}
enrichEverything : Replay.Players -> Dict String Int -> Replay.Replay -> List { section : Int, group : Int, enriched : Action.ActionGroup }
enrichEverything players choices replay =
    collectAllGroups replay (List.length replay.sections) 0
        |> withNext
        |> List.foldl
            (\( entry, following ) ( known, acc ) ->
                let
                    ( enriched, nextKnown ) =
                        enrichStepAhead (Maybe.map .raw following) players entry.isSetup (groupChoicesFor choices entry.section entry.group) known entry.raw
                in
                ( nextKnown, { section = entry.section, group = entry.group, enriched = enriched } :: acc )
            )
            ( emptyKnown, [] )
        |> Tuple.second
        |> List.reverse


{-| What a picture of a position is made from: the trackers' state at that
position, and where to read a card's HP. -}
type alias PositionPieces =
    { players : Replay.Players
    , title : String
    , subtitle : String
    , instances : InstanceState
    , hand : HandState
    , piles : PileState
    , attachments : AttachmentState
    , damage : DamageState
    , conditions : ConditionState
    , stadium : Maybe StadiumState
    , -- Where a card goes in a sorted list of cards: see `kindOfCategory`.
      kind : Action.CardRef -> Int
    }


{-| Card ids ("sv1_173") in order: by set, then by number, so "sv1_9" comes before
"sv1_10" and the two halves of a Legendary Stadium sit side by side. -}
cardIdOrder : String -> ( String, Int )
cardIdOrder id =
    case String.split "_" id of
        [ set, number ] ->
            ( set, String.toInt (String.filter Char.isDigit number) |> Maybe.withDefault 0 )

        _ ->
            ( id, 0 )


{-| The position as data for `BoardImage`: the one place that turns the trackers'
state into a picture, for the app and the MCP server alike. -}
boardImage : PositionPieces -> BoardImage.Board
boardImage pieces =
    let
        pokemonOf slot =
            { card = slot.card
            , evolvedFrom = preEvolutions pieces.instances slot.instance
            , attached = lookupAttachments pieces.attachments slot.instance
            , damage = Dict.get slot.instance pieces.damage |> Maybe.withDefault 0
            , conditions = lookupConditions pieces.conditions slot.instance
            }

        sideOf player hand deckCount discardCount prizes =
            { player = player
            , active = activeSlot pieces.instances player |> Maybe.map pokemonOf
            , bench = List.map pokemonOf (benchSlots pieces.instances player)
            , handKnown = List.filterMap identity hand |> List.sortBy (\card -> ( pieces.kind card, cardIdOrder card.id ))
            , handHidden = List.length (List.filter (\c -> c == Nothing) hand)
            , deck = deckCount
            , discardCount = discardCount
            , prizes = prizes
            }

        players =
            pieces.players
    in
    { title = pieces.title
    , subtitle = pieces.subtitle
    , opponent = sideOf players.blue pieces.hand.blue pieces.piles.deckBlue pieces.piles.discardBlue pieces.piles.prizesBlue
    , recorder = sideOf players.red pieces.hand.red pieces.piles.deckRed pieces.piles.discardRed pieces.piles.prizesRed
    , stadium = pieces.stadium |> Maybe.map (\st -> { player = st.player, cards = stadiumCardsInOrder st })
    }


collectAndCorrectGroups : Replay.Players -> Dict String Int -> Replay.Replay -> Int -> Int -> List Action.ActionGroup
collectAndCorrectGroups players choices replay sectionIndex groupIndex =
    collectAllGroups replay sectionIndex groupIndex
        |> withNext
        |> List.foldl
            (\( entry, following ) ( known, acc ) ->
                let
                    ( enriched, nextKnown ) =
                        enrichStepAhead (Maybe.map .raw following) players entry.isSetup (groupChoicesFor choices entry.section entry.group) known entry.raw
                in
                ( nextKnown, enriched :: acc )
            )
            ( emptyKnown, [] )
        |> Tuple.second
        |> List.reverse


type alias Known =
    { instances : InstanceState
    , hand : HandState
    , discard : DiscardState
    , preEvo : Set String
    , attachments : AttachmentState
    , stadium : Maybe String
    , deckTop : Dict String String
    , damage : DamageState
    , piles : PileState
    , stadiumCard : Maybe StadiumState
    , -- Each player's card total after the previous group, to report only changes.
      totals : { red : Int, blue : Int }
    }


emptyKnown : Known
emptyKnown =
    { instances = emptyInstances
    , hand = emptyHand
    , discard = emptyDiscard
    , preEvo = Set.empty
    , attachments = emptyAttachments
    , stadium = Nothing
    , deckTop = Dict.empty
    , damage = Dict.empty
    , piles = emptyPiles
    , stadiumCard = Nothing
    , totals = { red = 60, blue = 60 }
    }


{-| Enrich one raw group against what is known so far, and learn from the result.
A group after which a player's cards no longer add up to 60 (and not as before)
carries that as a problem, so the mismatch is shown where it first appears. -}
withNextGroup : Maybe Action.ActionGroup -> Enrich.Context -> Enrich.Context
withNextGroup next context =
    { context | nextGroup = next }


{-| Pair each item with the one after it (Nothing for the last). -}
withNext : List a -> List ( a, Maybe a )
withNext items =
    List.map2 Tuple.pair items (List.map Just (List.drop 1 items) ++ [ Nothing ])


enrichStep : Replay.Players -> Bool -> Dict ( Int, Int ) Int -> Known -> Action.ActionGroup -> ( Action.ActionGroup, Known )
enrichStep players isSetup groupChoices known raw =
    enrichStepAhead Nothing players isSetup groupChoices known raw


{-| `enrichStep`, also told the group that follows: a few effects are only worded
there (Huntail's Energy "moved to their hand" after a knock out). -}
enrichStepAhead : Maybe Action.ActionGroup -> Replay.Players -> Bool -> Dict ( Int, Int ) Int -> Known -> Action.ActionGroup -> ( Action.ActionGroup, Known )
enrichStepAhead next players isSetup groupChoices known raw =
    let
        enriched =
            Enrich.enrichGroup (withNextGroup next (enrichContext players isSetup groupChoices known)) raw

        instances =
            applyGroupToInstances enriched known.instances

        learned =
            { instances = instances
            , hand = applyGroupToHand players.red known.hand enriched
            , discard = applyGroupToDiscard players.red known.discard enriched
            , preEvo = List.foldl Set.insert known.preEvo (Enrich.preEvolutionsIn enriched)
            , attachments = applyGroupToAttachments enriched known.attachments
            , stadium = Enrich.stadiumAfter known.stadium enriched
            , deckTop = Enrich.deckTopAfter known.deckTop enriched
            , damage = applyGroupToDamage enriched known.damage
            , piles = applyGroupToPiles players.red known.piles enriched
            , stadiumCard = applyGroupToStadium known.stadiumCard enriched
            , totals = known.totals
            }

        counts =
            cardCounts players learned

        mismatch name before now breakdown =
            if now /= 60 && now /= before then
                [ { line = 0
                  , message =
                        "Card count: "
                            ++ name
                            ++ " has "
                            ++ String.fromInt now
                            ++ " cards instead of 60 ("
                            ++ breakdownText breakdown
                            ++ ")."
                  }
                ]

            else
                []

        countProblems =
            mismatch players.red known.totals.red counts.red.total counts.red
                ++ mismatch players.blue known.totals.blue counts.blue.total counts.blue
    in
    ( { enriched | problems = enriched.problems ++ countProblems }
    , { learned | totals = { red = counts.red.total, blue = counts.blue.total } }
    )


type alias CardBreakdown =
    { deck : Int
    , prizes : Int
    , hand : Int
    , active : Int
    , bench : Int
    , attached : Int
    , discard : Int
    , stadium : Int
    , buried : Int
    , total : Int
    }


breakdownText : CardBreakdown -> String
breakdownText b =
    String.join ", "
        [ "deck " ++ String.fromInt b.deck
        , "prizes " ++ String.fromInt b.prizes
        , "hand " ++ String.fromInt b.hand
        , "active " ++ String.fromInt b.active
        , "bench " ++ String.fromInt b.bench
        , "attached " ++ String.fromInt b.attached
        , "discard " ++ String.fromInt b.discard
        , "stadium " ++ String.fromInt b.stadium
        , "buried " ++ String.fromInt b.buried
        ]


{-| Where each player's 60 cards are, as far as we know. Every player's deck must
come to exactly 60; when it doesn't, a card was created or lost somewhere. -}
cardCounts : Replay.Players -> Known -> { red : CardBreakdown, blue : CardBreakdown }
cardCounts players known =
    let
        side player isRed =
            let
                deck =
                    if isRed then
                        known.piles.deckRed

                    else
                        known.piles.deckBlue

                prizes =
                    if isRed then
                        known.piles.prizesRed

                    else
                        known.piles.prizesBlue

                discard =
                    if isRed then
                        known.piles.discardRed

                    else
                        known.piles.discardBlue

                buried =
                    if isRed then
                        known.piles.buriedRed

                    else
                        known.piles.buriedBlue

                hand =
                    List.length
                        (if isRed then
                            known.hand.red

                         else
                            known.hand.blue
                        )

                active =
                    if activeSlot known.instances player == Nothing then
                        0

                    else
                        1

                bench =
                    List.length (benchSlots known.instances player)

                attached =
                    Instances.instancesOf known.instances player
                        |> List.map (\iid -> List.length (lookupAttachments known.attachments iid))
                        |> List.sum

                stadium =
                    case known.stadiumCard of
                        Just st ->
                            if (st.player == players.red) == isRed then
                                List.length (stadiumCards st)

                            else
                                0

                        Nothing ->
                            0
            in
            { deck = deck
            , prizes = prizes
            , hand = hand
            , active = active
            , bench = bench
            , attached = attached
            , discard = discard
            , stadium = stadium
            , buried = buried
            , total = deck + prizes + hand + active + bench + attached + discard + stadium + buried
            }
    in
    { red = side players.red True, blue = side players.blue False }


enrichContext : Replay.Players -> Bool -> Dict ( Int, Int ) Int -> Known -> Enrich.Context
enrichContext players isSetup groupChoices known =
    let
        red =
            players.red

        handOf player =
            if player == red then
                known.hand.red

            else
                known.hand.blue

        discardOf player =
            if player == red then
                known.discard.red

            else
                known.discard.blue
    in
    { players = players
    , instances = known.instances
    , attachmentCount =
        \iid cardName ->
            known.attachments
                |> List.filter (\e -> e.instanceId == iid)
                |> List.concatMap .items
                |> List.filter (\c -> c.name == cardName)
                |> List.length
    , isSetup = isSetup
    , handHas = \player cardId -> cardIsInHand red player cardId known.hand
    , handHasHidden = \player -> List.any ((==) Nothing) (handOf player)
    , handSize = \player -> List.length (handOf player)
    , handIdByName =
        \player name ->
            handOf player
                |> List.filterMap identity
                |> List.filter (\c -> c.name == name && c.id /= c.name)
                |> List.head
                |> Maybe.map .id
    , discardHas = \player cardId -> List.any (\c -> c.id == cardId) (discardOf player)
    , isPreEvo = \cardId -> Set.member cardId known.preEvo
    , stadiumName = known.stadium
    , deckTop = \player -> Dict.get player known.deckTop
    , groupChoices = groupChoices
    , attachedCards =
        \iid ->
            known.attachments
                |> List.filter (\e -> e.instanceId == iid)
                |> List.concatMap .items
    , damageOf = \iid -> Dict.get iid known.damage |> Maybe.withDefault 0
    , nextGroup = Nothing
    }


computeHand : Replay.Players -> List Action.ActionGroup -> HandState
computeHand players groups =
    List.foldl (\group h -> applyGroupToHand players.red h group) emptyHand
        groups


-- PILE STATE


type alias PileState =
    { deckRed : Int
    , deckBlue : Int
    , discardRed : Int
    , discardBlue : Int
    , prizesRed : Int
    , prizesBlue : Int
    , buriedRed : Int
    , buriedBlue : Int
    }


emptyPiles : PileState
emptyPiles =
    { deckRed = 60, deckBlue = 60, discardRed = 0, discardBlue = 0, prizesRed = 0, prizesBlue = 0, buriedRed = 0, buriedBlue = 0 }


{-| Cards buried underneath evolved Pokémon (in play, but not on top). Never
negative. -}
pilesBuriedDelta : String -> String -> Int -> PileState -> PileState
pilesBuriedDelta red player delta piles =
    if player == red then
        { piles | buriedRed = max 0 (piles.buriedRed + delta) }

    else
        { piles | buriedBlue = max 0 (piles.buriedBlue + delta) }


pilesDeckDelta : String -> String -> Int -> PileState -> PileState
pilesDeckDelta red player delta piles =
    if player == red then
        { piles | deckRed = piles.deckRed + delta }

    else
        { piles | deckBlue = piles.deckBlue + delta }


pilesPrizeDelta : String -> String -> Int -> PileState -> PileState
pilesPrizeDelta red player delta piles =
    if player == red then
        { piles | prizesRed = piles.prizesRed + delta }

    else
        { piles | prizesBlue = piles.prizesBlue + delta }


pilesDiscardDelta : String -> String -> Int -> PileState -> PileState
pilesDiscardDelta red player delta piles =
    if player == red then
        { piles | discardRed = piles.discardRed + delta }

    else
        { piles | discardBlue = piles.discardBlue + delta }


{-| Pile-count tracker: applies only the explicit moves in the group. -}
applyGroupToPiles : String -> PileState -> Action.ActionGroup -> PileState
applyGroupToPiles red piles group =
    List.foldl (applyMoveToPiles red) piles group.moves


applyMoveToPiles : String -> Action.Move -> PileState -> PileState
applyMoveToPiles red m piles =
    let
        delta zone =
            (if m.to == zone then
                m.count

             else
                0
            )
                - (if m.from == zone then
                    m.count

                   else
                    0
                  )
    in
    piles
        |> pilesDeckDelta red m.player (delta Action.ZDeck)
        |> pilesDiscardDelta red m.player (delta Action.ZDiscard)
        |> pilesPrizeDelta red m.player (delta Action.ZPrizes)
        |> pilesBuriedDelta red m.player (delta Action.ZBuried)


isPokemonAbilityGroup : Action.ActionGroup -> Bool
isPokemonAbilityGroup =
    Enrich.isPokemonAbilityGroup


pokemonAbilityPlayedCardId : Action.ActionGroup -> Maybe String
pokemonAbilityPlayedCardId =
    Enrich.pokemonAbilityPlayedCardId


computePiles : Replay.Players -> List Action.ActionGroup -> PileState
computePiles players groups =
    groups
        |> List.foldl (\group p -> applyGroupToPiles players.red p group) emptyPiles


-- DISCARD STATE
--
-- Which cards (not just how many) are in each player's discard pile. The
-- discard pile is public information, so every entry is a known card — the log
-- always names it, either in the action itself or in the bullet list under it.
-- Order is oldest-first.


type alias DiscardState =
    { red : List Action.CardRef
    , blue : List Action.CardRef
    }


emptyDiscard : DiscardState
emptyDiscard =
    { red = [], blue = [] }


discardAdd : String -> String -> List Action.CardRef -> DiscardState -> DiscardState
discardAdd red player cards state =
    if player == red then
        { state | red = state.red ++ cards }

    else
        { state | blue = state.blue ++ cards }


{-| Remove one copy of each card (matched by id) from the player's discard.
Cards that aren't there are ignored: "moved to their hand" is also used for
bouncing a Pokémon off the board, which never touched the discard pile. -}
discardRemove : String -> String -> List Action.CardRef -> DiscardState -> DiscardState
discardRemove red player cards state =
    let
        removeAll pile =
            List.foldl (\c acc -> removeFirstById c.id acc) pile cards
    in
    if player == red then
        { state | red = removeAll state.red }

    else
        { state | blue = removeAll state.blue }


{-| Discard-pile card tracker: applies only the explicit moves in the group. -}
applyGroupToDiscard : String -> DiscardState -> Action.ActionGroup -> DiscardState
applyGroupToDiscard red discard group =
    List.foldl
        (\m d ->
            let
                afterRemove =
                    if m.from == Action.ZDiscard then
                        discardRemove red m.player m.cards d

                    else
                        d
            in
            if m.to == Action.ZDiscard then
                discardAdd red m.player m.cards afterRemove

            else
                afterRemove
        )
        discard
        group.moves


computeDiscard : Replay.Players -> List Action.ActionGroup -> DiscardState
computeDiscard players groups =
    groups
        |> List.foldl (\group d -> applyGroupToDiscard players.red d group) emptyDiscard


-- PRIZE CARDS
--
-- Prize cards are face down, so we only learn what one was when it's taken: a
-- "X took N Prize cards." line is followed by one "(id) Card was added to X's
-- hand." line per card; an unnamed "A card was added…" (a hidden hand, i.e. the
-- opponent) is recorded as Nothing: taken, but identity unknown.


type alias PrizeCards =
    { red : List (Maybe Action.CardRef)
    , blue : List (Maybe Action.CardRef)
    }


emptyPrizeCards : PrizeCards
emptyPrizeCards =
    { red = [], blue = [] }


applyGroupToPrizeCards : String -> PrizeCards -> Action.ActionGroup -> PrizeCards
applyGroupToPrizeCards red state group =
    case group.action of
        Action.TookPrize { player } ->
            let
                taken =
                    group.details
                        |> List.filterMap
                            (\d ->
                                case d.action of
                                    Action.CardAddedToHand info ->
                                        if info.player == player then
                                            Just info.card

                                        else
                                            Nothing

                                    _ ->
                                        Nothing
                            )
            in
            if player == red then
                { state | red = state.red ++ taken }

            else
                { state | blue = state.blue ++ taken }

        _ ->
            state


computePrizeCards : Replay.Players -> List Action.ActionGroup -> PrizeCards
computePrizeCards players groups =
    groups
        |> List.foldl (\group st -> applyGroupToPrizeCards players.red st group) emptyPrizeCards


{-| Face-down prize cards the player still has. This is 0 until setup lays the
prizes out, so the prize modal shows no slots at the start of the game. -}
prizesRemaining : Replay.Players -> PileState -> String -> Int
prizesRemaining players piles player =
    if player == players.red then
        piles.prizesRed

    else
        piles.prizesBlue


prizeCardsFor : String -> PrizeCards -> Replay.Players -> List (Maybe Action.CardRef)
prizeCardsFor player state players =
    if player == players.red then
        state.red

    else
        state.blue


-- BENCH STATE





-- ACTIVE STATE


type alias ActiveState =
    { red : Maybe Action.CardRef
    , blue : Maybe Action.CardRef
    }


emptyActive : ActiveState
emptyActive =
    { red = Nothing, blue = Nothing }


{-| The Bench and Active Spot as plain card lists, read from the instances
(which are the single source of truth for where each Pokémon is). -}
benchStateOf : Replay.Players -> InstanceState -> BenchState
benchStateOf players instances =
    { red = List.map .card (benchSlots instances players.red)
    , blue = List.map .card (benchSlots instances players.blue)
    }


activeStateOf : Replay.Players -> InstanceState -> ActiveState
activeStateOf players instances =
    { red = Maybe.map .card (activeSlot instances players.red)
    , blue = Maybe.map .card (activeSlot instances players.blue)
    }


-- STADIUM STATE


type alias StadiumState =
    { player : String
    , card : Action.CardRef
    , others : List Action.CardRef -- the other half of a Legendary Stadium
    }


stadiumCards : StadiumState -> List Action.CardRef
stadiumCards st =
    st.card :: st.others


{-| The halves of a Legendary Stadium in card-number order, so side by side they
make the whole picture. -}
stadiumCardsInOrder : StadiumState -> List Action.CardRef
stadiumCardsInOrder st =
    let
        number card =
            card.id
                |> String.split "_"
                |> List.reverse
                |> List.head
                |> Maybe.andThen String.toInt
                |> Maybe.withDefault 0
    in
    List.sortBy number (stadiumCards st)


applyGroupToStadium : Maybe StadiumState -> Action.ActionGroup -> Maybe StadiumState
applyGroupToStadium stadium group =
    List.foldl
        (\m st ->
            if m.to == Action.ZStadium then
                case ( st, List.head m.cards ) of
                    ( Just current, Just card ) ->
                        if card.name == current.card.name && card.id /= current.card.id && not (List.any (\c -> c.id == card.id) current.others) then
                            -- The other half of a Legendary Stadium: it joins the first.
                            Just { current | others = current.others ++ [ card ] }

                        else
                            Just { player = m.player, card = card, others = [] }

                    ( Nothing, Just card ) ->
                        Just { player = m.player, card = card, others = [] }

                    _ ->
                        st

            else if m.from == Action.ZStadium then
                -- A Stadium card in play leaves (discarded by an effect). A move for
                -- a card a new Stadium just replaced must not clear the new one.
                case ( st, List.head m.cards ) of
                    ( Just current, Just card ) ->
                        case List.filter (\c -> c.id /= card.id) (stadiumCards current) of
                            [] ->
                                Nothing

                            first :: rest ->
                                if List.length rest + 1 < List.length (stadiumCards current) then
                                    Just { current | card = first, others = rest }

                                else
                                    -- Not one of this Stadium's cards.
                                    st

                    _ ->
                        st

            else
                st
        )
        stadium
        group.moves


orElseMaybe : Maybe a -> Maybe a -> Maybe a
orElseMaybe fallback primary =
    case primary of
        Just _ ->
            primary

        Nothing ->
            fallback


computeStadium : Replay.Players -> List Action.ActionGroup -> Maybe StadiumState
computeStadium players groups =
    List.foldl (\group st -> applyGroupToStadium st group) Nothing
        groups


-- ATTACHMENT STATE
--
-- What is attached to each Pokémon instance. Enrich has already resolved which
-- instance every line refers to, so this only applies explicit instances.


type alias AttachmentEntry =
    { instanceId : InstanceId
    , items : List Action.CardRef
    }


type alias AttachmentState =
    List AttachmentEntry


emptyAttachments : AttachmentState
emptyAttachments =
    []


{-| Return the items attached to the pokemon with the given instanceId. -}
lookupAttachments : AttachmentState -> InstanceId -> List Action.CardRef
lookupAttachments state iid =
    state
        |> List.filter (\e -> e.instanceId == iid)
        |> List.head
        |> Maybe.map .items
        |> Maybe.withDefault []


{-| Remove the first occurrence of a card with the given id from a list. -}
removeFirstById : String -> List Action.CardRef -> List Action.CardRef
removeFirstById targetId list =
    case list of
        [] ->
            []

        c :: rest ->
            if c.id == targetId then
                rest

            else
                c :: removeFirstById targetId rest


applyActionToAttachments : Action.Action -> AttachmentState -> AttachmentState
applyActionToAttachments action state =
    case action of
        Action.Attached { item, target } ->
            case target.instance of
                Just iid ->
                    if List.any (\e -> e.instanceId == iid) state then
                        List.map
                            (\e ->
                                if e.instanceId == iid then
                                    { e | items = item :: e.items }

                                else
                                    e
                            )
                            state

                    else
                        state ++ [ { instanceId = iid, items = [ item ] } ]

                Nothing ->
                    state

        -- Everything attached to a knocked out Pokémon goes with it.
        Action.KnockedOut { pokemon } ->
            case pokemon.instance of
                Just iid ->
                    List.filter (\e -> e.instanceId /= iid) state

                Nothing ->
                    state

        _ ->
            state


{-| Energies and tools of the same name are the same card, whatever their ids. -}
removeFirstByName : String -> List Action.CardRef -> List Action.CardRef
removeFirstByName name list =
    case list of
        [] ->
            []

        c :: rest ->
            if c.name == name then
                rest

            else
                c :: removeFirstByName name rest


removeAttachment : InstanceId -> String -> AttachmentState -> AttachmentState
removeAttachment iid cardName state =
    List.map
        (\e ->
            if e.instanceId == iid then
                { e | items = removeFirstByName cardName e.items }

            else
                e
        )
        state


applyGroupToAttachments : Action.ActionGroup -> AttachmentState -> AttachmentState
applyGroupToAttachments group state =
    let
        afterActions =
            List.foldl
                (\detail s ->
                    List.foldl (\bullet bs -> applyActionToAttachments bullet.action bs)
                        (applyActionToAttachments detail.action s)
                        detail.bullets
                )
                (applyActionToAttachments group.action state)
                group.details
    in
    -- Discards: Enrich has worked out which Pokémon each card actually left.
    List.foldl
        (\effect st ->
            case effect of
                Action.CardDetached iid card ->
                    removeAttachment iid card.name st

                _ ->
                    st
        )
        afterActions
        group.effects


computeAttachments : Replay.Players -> List Action.ActionGroup -> AttachmentState
computeAttachments players groups =
    groups
        |> List.foldl applyGroupToAttachments emptyAttachments


-- CONDITION STATE
--
-- Special conditions (Asleep, Confused, Paralyzed, Poisoned, Burned) are only
-- ever relevant for the Active Pokémon. They're keyed by InstanceId so a
-- benched duplicate of the same card never inherits its bench-mate's state,
-- and — since evolution keeps the same InstanceId — they naturally carry
-- through an evolution (the log emits an explicit ConditionRemoved for cases
-- where a condition is supposed to clear on evolve, so no special-casing is
-- needed here for that).


type alias ConditionState =
    Dict InstanceId (List String)


emptyConditions : ConditionState
emptyConditions =
    Dict.empty


lookupConditions : ConditionState -> InstanceId -> List String
lookupConditions state iid =
    Dict.get iid state |> Maybe.withDefault []


applyActionToConditions : Action.Action -> ConditionState -> ConditionState
applyActionToConditions action state =
    case action of
        Action.ConditionApplied { pokemon, condition } ->
            case pokemon.instance of
                Just iid ->
                    Dict.update iid
                        (\ex -> Just (condition :: (Maybe.withDefault [] ex |> List.filter ((/=) condition))))
                        state

                Nothing ->
                    state

        Action.ConditionRemoved { pokemon, condition } ->
            case pokemon.instance of
                Just iid ->
                    Dict.update iid (Maybe.map (List.filter ((/=) condition))) state

                Nothing ->
                    state

        _ ->
            state


applyGroupToConditions : Action.ActionGroup -> ConditionState -> ConditionState
applyGroupToConditions group state =
    let
        -- Leaving the Active Spot clears every condition; Enrich works out when
        -- that happens (the log never says so).
        cleared =
            List.foldl
                (\effect st ->
                    case effect of
                        Action.LeftActiveSpot pokemon ->
                            case pokemon.instance of
                                Just iid ->
                                    Dict.remove iid st

                                Nothing ->
                                    st

                        _ ->
                            st
                )
                state
                group.effects

        state1 =
            applyActionToConditions group.action cleared
    in
    List.foldl
        (\detail s ->
            let
                s1 =
                    applyActionToConditions detail.action s
            in
            List.foldl (\bullet bs -> applyActionToConditions bullet.action bs) s1 detail.bullets
        )
        state1
        group.details


computeConditions : Replay.Players -> List Action.ActionGroup -> ConditionState
computeConditions players groups =
    groups
        |> List.foldl applyGroupToConditions emptyConditions


-- DAMAGE STATE


type alias DamageState =
    Dict InstanceId Int


emptyDamage : DamageState
emptyDamage =
    Dict.empty


addDamageHp : InstanceId -> Int -> DamageState -> DamageState
addDamageHp key amount state =
    let
        current =
            Dict.get key state |> Maybe.withDefault 0

        next =
            current + amount
    in
    if next <= 0 then
        Dict.remove key state

    else
        Dict.insert key next state


{-| Damage lands on whichever instance Enrich resolved for the reference. -}
applyGroupToDamage : Action.ActionGroup -> DamageState -> DamageState
applyGroupToDamage group state =
    let
        -- Card IDs for which damage is explicitly prevented in this group's details
        preventedIds =
            group.details
                |> List.filterMap
                    (\d ->
                        case d.action of
                            Action.DamagePrevented { pokemon } ->
                                Just pokemon.id

                            _ ->
                                Nothing
                    )

        add maybeIid amount st =
            case maybeIid of
                Just iid ->
                    addDamageHp iid amount st

                Nothing ->
                    st

        apply action st =
            case action of
                Action.UsedAttack { target } ->
                    case target of
                        Just { defender, damage } ->
                            if List.member defender.card.id preventedIds then
                                st

                            else
                                add defender.instance damage st

                        Nothing ->
                            st

                Action.TookDamage { pokemon, amount } ->
                    add pokemon.instance amount st

                Action.PoisonCheckupDamage { pokemon, counters } ->
                    add pokemon.instance (counters * 10) st

                Action.HealedDamage { pokemon, amount } ->
                    add pokemon.instance (negate amount) st

                Action.PlacedDamageCounters { pokemon, count } ->
                    add pokemon.instance (count * 10) st

                Action.MovedDamageCounters { count, from, to } ->
                    st
                        |> add from.instance (negate (count * 10))
                        |> add to.instance (count * 10)

                -- A knocked out Pokémon's damage goes with it.
                Action.KnockedOut { pokemon } ->
                    case pokemon.instance of
                        Just iid ->
                            Dict.remove iid st

                        Nothing ->
                            st

                _ ->
                    st
    in
    List.foldl (\detail st -> apply detail.action st) (apply group.action state) group.details


computeDamage : Replay.Players -> List Action.ActionGroup -> DamageState
computeDamage players groups =
    groups
        |> List.foldl applyGroupToDamage emptyDamage


computeInstances : Replay.Players -> List Action.ActionGroup -> InstanceState
computeInstances players groups =
    List.foldl applyGroupToInstances emptyInstances
        groups


{-| The action group at the given (sectionIndex, groupIndex) position, taken
from the enriched groups collected up to that position. -}
currentGroupFrom : Replay.Replay -> Int -> Int -> List Action.ActionGroup -> Maybe Action.ActionGroup
currentGroupFrom replay si gi groups =
    let
        groupsInSection =
            replay.sections
                |> List.drop si
                |> List.head
                |> Maybe.map (sectionLines >> Enrich.groupSection >> List.length)
                |> Maybe.withDefault 0
    in
    if gi < groupsInSection then
        groups |> List.reverse |> List.head

    else
        Nothing


{-| The play of a group for the board. An activated Energy or Tool always belongs to
the player whose Pokémon holds it (or held it, when the activation discards it),
which only the board can tell; everything else is read from the group alone. -}
currentPlayFor : Replay.Players -> InstanceState -> AttachmentState -> Action.ActionGroup -> Maybe CurrentPlay
currentPlayFor players instances attachments group =
    case group.action of
        Action.CardActivated { card } ->
            let
                discardedFrom =
                    group.details
                        |> List.filterMap
                            (\d ->
                                case d.action of
                                    Action.CardDiscardedFrom r ->
                                        Just r.pokemon.player

                                    Action.NCardsDiscardedFrom r ->
                                        Just r.pokemon.player

                                    _ ->
                                        Nothing
                            )
                        |> List.head

                other player =
                    if player == players.red then
                        players.blue

                    else
                        players.red

                -- Where the log attaches something as part of the activation.
                attachedTo =
                    group.details
                        |> List.filterMap
                            (\d ->
                                case d.action of
                                    Action.Attached r ->
                                        Just r.target.player

                                    _ ->
                                        Nothing
                            )
                        |> List.head

                -- Handheld Fan moves the attacker's energy to the attacker's own
                -- Bench: the energy lands on the OTHER player's side than the card.
                movesEnergyAway =
                    List.member CardKnowledge.FromActive (CardKnowledge.targetsOf group)

                holds player =
                    Instances.instancesOf instances player
                        |> List.any (\iid -> List.any (\a -> a.name == card.name) (lookupAttachments attachments iid))

                holder =
                    List.head (List.filter holds [ players.red, players.blue ])

                owner =
                    if movesEnergyAway then
                        Maybe.map other attachedTo |> orElseMaybe discardedFrom

                    else
                        discardedFrom |> orElseMaybe attachedTo |> orElseMaybe holder
            in
            case owner of
                Just ownerPlayer ->
                    currentPlayFromGroup players { group | action = Action.PlayedTrainer { player = ownerPlayer, card = card } }
                        |> Maybe.map (\p -> { p | activated = True })

                Nothing ->
                    currentPlayFromGroup players group

        _ ->
            currentPlayFromGroup players group


{-| If this group represents a trainer card being played (\"played X for\"),
return the played card and any cards explicitly discarded in its detail lines,
split by player (red = local recorder, blue = opponent).
-}
currentPlayFromGroup : Replay.Players -> Action.ActionGroup -> Maybe CurrentPlay
currentPlayFromGroup players group =
    case group.action of
        -- "X was activated." (an Energy or Tool with an effect): show what it did
        -- like a played card, for the player its lines belong to.
        Action.CardActivated { card } ->
            let
                -- The player the activation belongs to: whose Pokémon the card was
                -- attached to (or discarded from), which the log always gets right;
                -- only failing that, whoever the other lines name.
                byPokemon =
                    group.details
                        |> List.filterMap
                            (\d ->
                                case d.action of
                                    Action.Attached r ->
                                        Just r.target.player

                                    Action.CardDiscardedFrom r ->
                                        Just r.pokemon.player

                                    Action.NCardsDiscardedFrom r ->
                                        Just r.pokemon.player

                                    _ ->
                                        Nothing
                            )

                byPlayerLines =
                    group.details
                        |> List.filterMap
                            (\d ->
                                case d.action of
                                    Action.DrewAndPlayed r ->
                                        Just r.player

                                    Action.DrewCount r ->
                                        Just r.player

                                    Action.Drew r ->
                                        Just r.player

                                    Action.DrewCard r ->
                                        Just r.player

                                    Action.DiscardedCard r ->
                                        Just r.player

                                    Action.Discarded r ->
                                        Just r.player

                                    Action.ShuffledInto r ->
                                        Just r.player

                                    Action.MovedToHand r ->
                                        Just r.player

                                    _ ->
                                        Nothing
                            )

                actor =
                    List.head (byPokemon ++ byPlayerLines)
            in
            case actor of
                Just player ->
                    currentPlayFromGroup players { group | action = Action.PlayedTrainer { player = player, card = card } }
                        |> Maybe.map (\p -> { p | activated = True })

                Nothing ->
                    Nothing

        Action.PlayedTrainer { player, card } ->
            let
                correctedDetails =
                    group.details

                -- Which player owns this detail line?
                detailOwner d =
                    case d.action of
                        Action.DiscardedCard rec ->
                            Just rec.player

                        Action.Discarded rec ->
                            Just rec.player

                        Action.ShuffledInto rec ->
                            Just rec.player

                        Action.DrewCount rec ->
                            Just rec.player

                        Action.Drew rec ->
                            Just rec.player

                        Action.DrewCard rec ->
                            Just rec.player

                        Action.MovedToHand rec ->
                            Just rec.player

                        Action.DrewAndPlayed rec ->
                            Just rec.player

                        _ ->
                            Nothing

                detailsFor p =
                    List.filter (\d -> detailOwner d == Just p) correctedDetails

                extractDiscards ds =
                    List.concatMap
                        (\d ->
                            case d.action of
                                Action.DiscardedCard discardData ->
                                    -- A card the group then put on top of the deck did not stay discarded.
                                    if List.member discardData.card.id putOnTopIds then
                                        []

                                    else
                                        [ Just discardData.card ]

                                Action.Discarded discardData ->
                                    let
                                        known =
                                            detailCardList d
                                    in
                                    if List.isEmpty known then
                                        List.repeat discardData.count Nothing

                                    else
                                        List.map Just known

                                _ ->
                                    []
                        )
                        ds

                extractShuffled ds =
                    List.concatMap
                        (\d ->
                            case d.action of
                                Action.ShuffledInto shuffleData ->
                                    case shuffleData.card of
                                        Just c ->
                                            [ Just c ]

                                        Nothing ->
                                            let
                                                known =
                                                    detailCardList d
                                            in
                                            if List.isEmpty known then
                                                List.repeat (Maybe.withDefault 1 shuffleData.count) Nothing

                                            else
                                                List.map Just known

                                _ ->
                                    []
                        )
                        ds

                extractDrawn =
                    drawnIn

                extractBenched ds =
                    List.concatMap
                        (\d ->
                            case d.action of
                                Action.DrewCard drewCardBench ->
                                    case drewCardBench.andPlayed of
                                        Just Action.BenchSpot ->
                                            [ Just drewCardBench.card ]

                                        _ ->
                                            []

                                Action.DrewAndPlayed { count, position } ->
                                    case position of
                                        Action.BenchSpot ->
                                            let
                                                known =
                                                    detailCardList d
                                            in
                                            if List.isEmpty known then
                                                List.repeat count Nothing

                                            else
                                                List.map Just known

                                        _ ->
                                            []

                                _ ->
                                    []
                        )
                        ds

                putOnTopIds =
                    correctedDetails
                        |> List.filterMap
                            (\d ->
                                case d.action of
                                    Action.PutOnTop rec ->
                                        Just rec.card.id

                                    _ ->
                                        Nothing
                            )

                makePlayerCards p =
                    let
                        ds =
                            detailsFor p
                    in
                    { discarded = extractDiscards ds
                    , shuffled = extractShuffled ds
                    , drawn = extractDrawn ds
                    , benched = extractBenched ds
                    }
            in
            Just
                { player = player
                , -- A Pokémon in play using its own ability (logged as "played") is not a card played from the hand.
                  card =
                    if List.member CardKnowledge.DiscardsFromBoard (CardKnowledge.rulesOf group) then
                        Nothing

                    else
                        Just card
                , red = makePlayerCards players.red
                , blue = makePlayerCards players.blue
                , tookPrize = False
                , activated = False
                }

        Action.TookPrize { player } ->
            let
                drawnCards =
                    group.details
                        |> List.concatMap
                            (\d ->
                                case d.action of
                                    Action.CardAddedToHand { card } ->
                                        [ card ]

                                    _ ->
                                        []
                            )

                playerCards =
                    { discarded = [], shuffled = [], drawn = drawnCards, benched = [] }
            in
            if List.isEmpty drawnCards then
                Nothing

            else if player == players.red then
                Just { player = player, card = Nothing, red = playerCards, blue = emptyPlayerCards, tookPrize = True, activated = False }

            else
                Just { player = player, card = Nothing, red = emptyPlayerCards, blue = playerCards, tookPrize = True, activated = False }

        Action.UsedAttack { attacker } ->
            let
                correctedDetails =
                    group.details

                extractDiscards ds =
                    List.concatMap
                        (\d ->
                            case d.action of
                                Action.DiscardedCard discardData ->
                                    -- A card the group then put on top of the deck did not stay discarded.
                                    if List.member discardData.card.id putOnTopIds then
                                        []

                                    else
                                        [ Just discardData.card ]

                                Action.Discarded discardData ->
                                    let
                                        known =
                                            detailCardList d
                                    in
                                    if List.isEmpty known then
                                        List.repeat discardData.count Nothing

                                    else
                                        List.map Just known

                                _ ->
                                    []
                        )
                        ds

                discardedFor p =
                    extractDiscards
                        (List.filter
                            (\d ->
                                case d.action of
                                    Action.DiscardedCard rec ->
                                        -- A card the group then put on top of the deck (Misty's Psyduck) did
                                        -- not stay in the discard pile.
                                        rec.player == p && not (List.member rec.card.id putOnTopIds)

                                    Action.Discarded rec ->
                                        rec.player == p

                                    _ ->
                                        False
                            )
                            correctedDetails
                        )

                putOnTopIds =
                    correctedDetails
                        |> List.filterMap
                            (\d ->
                                case d.action of
                                    Action.PutOnTop rec ->
                                        Just rec.card.id

                                    _ ->
                                        Nothing
                            )

                -- Cards drawn by an effect of the attack (Talon Hunt, Crispin...).
                drawnFor p =
                    drawnIn
                        (List.filter
                            (\d ->
                                case d.action of
                                    Action.DrewCount rec ->
                                        rec.player == p

                                    Action.Drew rec ->
                                        rec.player == p

                                    Action.DrewCard rec ->
                                        rec.player == p

                                    Action.MovedToHand rec ->
                                        rec.player == p

                                    _ ->
                                        False
                            )
                            correctedDetails
                        )

                redCards =
                    { discarded = discardedFor players.red, shuffled = [], drawn = drawnFor players.red, benched = [] }

                blueCards =
                    { discarded = discardedFor players.blue, shuffled = [], drawn = drawnFor players.blue, benched = [] }
            in
            if List.all List.isEmpty [ redCards.discarded, blueCards.discarded, redCards.drawn, blueCards.drawn ] then
                Nothing

            else
                Just { player = attacker.player, card = Nothing, red = redCards, blue = blueCards, tookPrize = False, activated = False }

        _ ->
            Nothing


{-| The cards drawn (or moved to the hand) by a group's detail lines; Nothing where
the log doesn't say which. -}
drawnIn : List Action.DetailAction -> List (Maybe Action.CardRef)
drawnIn ds =
    List.concatMap
        (\d ->
            case d.action of
                Action.DrewCount drewData ->
                    let
                        known =
                            detailCardList d
                    in
                    if List.isEmpty known then
                        List.repeat drewData.count Nothing

                    else
                        List.map Just known

                Action.Drew drewData ->
                    [ drewData.card ]

                Action.DrewCard drewCardData ->
                    case drewCardData.andPlayed of
                        Nothing ->
                            [ Just drewCardData.card ]

                        Just _ ->
                            []

                Action.MovedToHand movedData ->
                    case movedData.card of
                        Just c ->
                            [ Just c ]

                        Nothing ->
                            List.repeat (Maybe.withDefault 1 movedData.count) Nothing

                _ ->
                    []
        )
        ds


viewHandState : Replay.Players -> Dict String CardData -> Bool -> HandState -> Maybe StadiumState -> InstanceState -> AttachmentState -> DamageState -> ConditionState -> PileState -> Maybe CurrentPlay -> Maybe Action.ActionGroup -> AttentionPlaces -> ( Int, Int ) -> Html Msg
viewHandState players cache flipOpponent hand maybeStadium instances attachments damageState conditions piles maybePlay maybeGroup places here =
    let
        -- When True, drawn cards are hidden from the hand panel and shown only
        -- in the played panel below. Disabled for now.
        stripDrawnFromHand =
            False

        redDisplay =
            if stripDrawnFromHand then
                case maybePlay of
                    Just play ->
                        stripDrawnFromHandSide play.red.drawn hand.red

                    Nothing ->
                        hand.red

            else
                hand.red

        blueDisplay =
            if stripDrawnFromHand then
                case maybePlay of
                    Just play ->
                        stripDrawnFromHandSide play.blue.drawn hand.blue

                    Nothing ->
                        hand.blue

            else
                hand.blue
    in
    div
        [ style "display" "flex"
        , style "flex-direction" "column"
        , style "gap" "0.75rem"
        , style "padding" "0.5rem 0"
        , style "flex-shrink" "0"
        , style "min-width" "0"
        ]
        [ -- Two-column layout: cards on the left, pile stacks on the right.
          -- Bench rows only span the cards column so centering works correctly.
          div
            [ style "display" "flex"
            , style "align-items" "stretch"
            , style "gap" "0.75rem"
            , style "min-width" "0"
            ]
            [ -- Cards column: hand rows + bench rows
              div
                [ style "display" "flex"
                , style "flex-direction" "column"
                , style "gap" "0.4rem"
                , style "flex" "1"
                , style "min-width" "0"
                ]
                [ viewHandRow "RED" flipOpponent "#c53030" "flex-end" blueDisplay (handCardImage cache)
                , viewBenchRow flipOpponent cache "rgba(197, 48, 48, 0.08)" instances attachments damageState players.blue (benchSlots instances players.blue)
                , viewActiveZone players cache flipOpponent maybeStadium instances attachments damageState conditions maybePlay
                , viewBenchRow False cache "rgba(44, 82, 130, 0.08)" instances attachments damageState players.red (benchSlots instances players.red)
                , viewHandRow "BLUE" False "#2c5282" "flex-start" redDisplay (handCardImage cache)
                ]
            , -- Piles column: blue stacks at top, red stacks at bottom
              div
                [ style "display" "flex"
                , style "flex-direction" "column"
                , style "justify-content" "space-between"
                , style "flex-shrink" "0"
                ]
                [ viewPlayerPiles False True players.blue piles.deckBlue piles.discardBlue piles.prizesBlue "#c53030"
                , viewAttention maybeGroup places here
                , viewPlayerPiles True True players.red piles.deckRed piles.discardRed piles.prizesRed "#2c5282"
                ]
            ]
        ]


{-| What needs a look in the current group, in the space between the two prize
piles: decisions still on the guess (amber) and lines that don't add up with
our picture of the board (red). Hover for the details; the log on the right has
the choosers and the notes. Nothing is shown when the group is fine. -}
type alias AttentionPlaces =
    { pending : List ( Int, Int )
    , problems : List ( Int, Int )
    , pendingCount : Int
    , problemCount : Int
    }


{-| Where in the whole replay there are decisions still on the guess, and lines
that don't add up: one entry per such thing, in order, with the group it is in. -}
attentionPlaces : List { section : Int, group : Int, enriched : Action.ActionGroup } -> AttentionPlaces
attentionPlaces everything =
    let
        -- One entry per ambiguity / inconsistency (a group with two appears twice),
        -- so the count and the position shown agree.
        each f =
            everything
                |> List.concatMap (\e -> List.map (\_ -> ( e.section, e.group )) (f e.enriched))

        pendingPlaces =
            each (\g -> List.filter (not << .decided) g.choicePoints)

        problemPlaces =
            each .problems
    in
    { pending = pendingPlaces
    , problems = problemPlaces
    , pendingCount = List.length pendingPlaces
    , problemCount = List.length problemPlaces
    }


viewAttention : Maybe Action.ActionGroup -> AttentionPlaces -> ( Int, Int ) -> Html Msg
viewAttention maybeGroup places here =
    let
        undecided =
            maybeGroup
                |> Maybe.map (\g -> List.filter (not << .decided) g.choicePoints)
                |> Maybe.withDefault []

        problems =
            maybeGroup |> Maybe.map .problems |> Maybe.withDefault []

        guessSlot cp =
            cp.candidates |> List.filter (\c -> c.instance == cp.guess) |> List.head |> Maybe.map .slot |> Maybe.withDefault "?"
    in
    div
        [ style "flex" "1"
        , -- Centered in the piles column, like the prize cards above and below.
          style "align-self" "stretch"
        , style "display" "flex"
        , style "flex-direction" "column"
        , style "align-items" "center"
        , style "justify-content" "center"
        , style "gap" "1rem"
        , style "min-height" "0"
        , style "padding" "0.9rem 0"
        ]
        (List.filterMap identity
            [ attentionChip "#dd6b20"
                "?"
                ( "ambiguity", "ambiguities" )
                places.pendingCount
                places.pending
                here
                (List.length undecided)
                (List.map (\cp -> cp.label ++ " Assumed " ++ guessSlot cp ++ ". Choose in the log on the right.") undecided)
            , attentionChip "#c53030"
                "⚠"
                ( "inconsistency", "inconsistencies" )
                places.problemCount
                places.problems
                here
                (List.length problems)
                (List.map .message problems)
            ]
        )


{-| One kind of thing that needs a look, as a compact column: a round count of
them in the whole replay, how far along you are, and buttons to the previous and
next group that has one. A small badge says how many are in the group you are on.
Hover shows what they are (in the popover from the .attn rules in index.html).
Nothing when there are none anywhere. -}
attentionChip : String -> String -> ( String, String ) -> Int -> List ( Int, Int ) -> ( Int, Int ) -> Int -> List String -> Maybe (Html Msg)
attentionChip color symbol ( singular, plural ) count places here hereCount details =
    if List.isEmpty places then
        Nothing

    else
        let
            before =
                List.filter (\p -> compare p here == LT) places |> List.reverse |> List.head

            after =
                List.filter (\p -> compare p here == GT) places |> List.head

            step arrow target =
                let
                    common =
                        [ style "width" "26px"
                        , style "height" "26px"
                        , style "padding" "0"
                        , style "border" "none"
                        , style "border-radius" "50%"
                        , style "background" "transparent"
                        , style "font-size" "1.2rem"
                        , style "font-weight" "700"
                        , style "line-height" "1"
                        , style "display" "flex"
                        , style "align-items" "center"
                        , style "justify-content" "center"
                        , style "appearance" "none"
                        , style "-webkit-appearance" "none"
                        ]
                in
                case target of
                    Just ( section, group ) ->
                        Html.button
                            (common ++ [ onClick (GoToGroup section group), style "cursor" "pointer", style "color" color ])
                            [ text arrow ]

                    Nothing ->
                        Html.button
                            (common ++ [ Html.Attributes.disabled True, style "color" "#cbd5e0" ])
                            [ text arrow ]

            popover =
                div
                    [ Html.Attributes.class "attn-tip"
                    , style "border-left" ("4px solid " ++ color)
                    ]
                    (div [ style "font-weight" "700", style "margin-bottom" "0.4rem", style "color" color ]
                        [ text
                            (String.fromInt count
                                ++ " "
                                ++ (if count == 1 then
                                        singular

                                    else
                                        plural
                                   )
                                ++ " in all"
                                ++ (if hereCount > 0 then
                                        ", " ++ String.fromInt hereCount ++ " in this step:"

                                    else
                                        ", none in this step"
                                   )
                            )
                        ]
                        :: List.map (\line -> div [ style "margin-bottom" "0.4rem" ] [ text line ]) details
                    )
        in
        Just
            (div
                [ Html.Attributes.class "attn"
                , style "position" "relative"
                , style "display" "flex"
                , style "flex-direction" "column"
                , style "align-items" "center"
                , style "gap" "0.1rem"
                , style "cursor" "help"
                ]
                [ -- ‹ (count) ›
                  div
                    [ style "display" "flex"
                    , style "align-items" "center"
                    , style "gap" "0.15rem"
                    ]
                    [ step "‹" before
                    , div
                        [ style "position" "relative"
                        , style "width" "44px"
                        , style "height" "44px"
                        , style "border-radius" "50%"
                        , style "background" color
                        , style "color" "white"
                        , style "display" "flex"
                        , style "align-items" "center"
                        , style "justify-content" "center"
                        , style "font-size" "1rem"
                        , style "font-weight" "800"
                        ]
                        [ text (symbol ++ String.fromInt count)
                        , if hereCount > 0 then
                            -- Some of them are in the group you are on.
                            div
                                [ style "position" "absolute"
                                , style "top" "-5px"
                                , style "right" "-5px"
                                , style "min-width" "18px"
                                , style "height" "18px"
                                , style "padding" "0 3px"
                                , style "box-sizing" "border-box"
                                , style "border-radius" "9px"
                                , style "background" "white"
                                , style "color" color
                                , style "border" ("2px solid " ++ color)
                                , style "font-size" "0.65rem"
                                , style "font-weight" "800"
                                , style "display" "flex"
                                , style "align-items" "center"
                                , style "justify-content" "center"
                                ]
                                [ text (String.fromInt hereCount) ]

                          else
                            text ""
                        ]
                    , step "›" after
                    ]
                , popover
                ]
            )


viewPileStack : Maybe Msg -> String -> Int -> String -> String -> Html Msg
viewPileStack maybeClick label count bgColor textColor =
    div
        ([ style "width" cardW
        , style "height" cardH
        , style "border-radius" "4px"
        , style "flex-shrink" "0"
        , style "display" "flex"
        , style "flex-direction" "column"
        , style "align-items" "center"
        , style "justify-content" "center"
        , style "gap" "0.25rem"
        , style "background" bgColor
        , style "color" textColor
        , style "font-size" "0.65rem"
        , style "font-weight" "700"
        , style "letter-spacing" "0.03em"
        , style "user-select" "none"
        ]
            ++ (case maybeClick of
                    Just msg ->
                        [ onClick msg, style "cursor" "pointer" ]

                    Nothing ->
                        []
               )
        )
        [ div [] [ text label ]
        , div [ style "font-size" "1.1rem" ] [ text (String.fromInt count) ]
        ]


viewPrizeStack : Maybe Msg -> Int -> String -> Html Msg
viewPrizeStack maybeClick count color =
    div
        ([ style "width" cardW
        , style "height" cardH
        , style "border-radius" "4px"
        , style "flex-shrink" "0"
        , style "display" "flex"
        , style "align-items" "center"
        , style "justify-content" "center"
        , style "background" color
        , style "color" "white"
        , style "font-size" "1.4rem"
        , style "font-weight" "700"
        , style "user-select" "none"
        ]
            ++ (case maybeClick of
                    Just msg ->
                        [ onClick msg, style "cursor" "pointer" ]

                    Nothing ->
                        []
               )
        )
        [ text (String.fromInt count) ]


viewHandRow : String -> Bool -> String -> String -> List (Maybe Action.CardRef) -> (Maybe Action.CardRef -> Maybe String) -> Html Msg
viewHandRow playerName upsideDown color alignItems cards imageFor =
    div
        [ style "display" "flex"
        , style "align-items" alignItems
        , style "gap" "0.35rem"
        , style "min-height" handCardH
        , style "min-width" "0"
        ]
        [ div
            [ style "display" "flex"
            , style "flex-direction" "column"
            , style "align-items" "center"
            , style "flex-shrink" "0"
            , style "gap" "0.2rem"
            ]
            [ div
                [ style "font-size" "0.7rem"
                , style "font-weight" "600"
                , style "color" color
                , style "writing-mode" "vertical-rl"
                , style "transform" "rotate(180deg)"
                , style "overflow" "hidden"
                , style "white-space" "nowrap"
                , style "max-height" "80px"
                ]
                [ text playerName ]
            , div
                [ style "font-size" "0.65rem"
                , style "font-weight" "600"
                , style "color" color
                ]
                [ text ("(" ++ String.fromInt (List.length cards) ++ ")") ]
            ]
        , div
            [ style "overflow-x" "auto"
            , style "flex" "1"
            , style "min-width" "0"
            , style "min-height" handCardH
            -- Scrollbar clearance always on the side away from the bench:
            -- flex-end (opponent, bench below) → padding-top keeps cards flush at bottom.
            -- flex-start (player, bench above) → padding-bottom keeps cards flush at top.
            , if alignItems == "flex-end" then style "padding-top" "4px" else style "padding-bottom" "4px"
            ]
            [ div
                -- Inner wrapper: centered via margin auto when cards fit, but
                -- flex-shrink:0 keeps it at natural width when they overflow so
                -- the outer scroll container can reach the first card on the left.
                [ style "display" "flex"
                , style "align-items" "center"
                , style "gap" "0.35rem"
                , style "flex-shrink" "0"
                , style "margin" "0 auto"
                , style "width" "fit-content"
                ]
                (List.map
                    (\item ->
                        case item of
                            KnownPlayCard card ->
                                viewHandCard upsideDown color imageFor (Just card)

                            UnknownPlayCards n ->
                                viewUnknownCardBack handCardW handCardH upsideDown n
                    )
                    (collapseUnknowns cards)
                )
            ]
        ]


viewPlayerPiles : Bool -> Bool -> String -> Int -> Int -> Int -> String -> Html Msg
viewPlayerPiles prizesOnTop prizesClickable playerName deckCount discardCount prizeCount color =
    let
        deckBin =
            div
                [ style "display" "flex"
                , style "gap" "0.35rem"
                , style "flex-shrink" "0"
                ]
                [ viewPileStack (Just (DeckClicked playerName)) "Deck" deckCount "#bfdbfe" "#1e40af"
                , viewPileStack (Just (DiscardClicked playerName)) "Bin" discardCount "#718096" "white"
                ]

        prize =
            viewPrizeStack
                (if prizesClickable then
                    Just (PrizesClicked playerName)

                 else
                    Nothing
                )
                prizeCount
                color

        children =
            if prizesOnTop then
                [ prize, deckBin ]

            else
                [ deckBin, prize ]
    in
    div
        [ style "display" "flex"
        , style "flex-direction" "column"
        , style "align-items" "center"
        , style "gap" "0.35rem"
        , style "flex-shrink" "0"
        ]
        children


{-| The picture for a small spot. The server's own small version (245 px wide)
where it has one, else the full picture, which the browser shrinks. -}
cachedThumbUrl : Int -> Dict String CardData -> Action.CardRef -> Maybe String
cachedThumbUrl _ cache card =
    cachedImageUrl cache card |> Maybe.map thumbnail


thumbnail : String -> String
thumbnail url =
    CardSource.smallPictureUrl url |> Maybe.withDefault url


{-| Look up a card's image URL from the cache, falling back to a name-based
search when the card has a name-as-ID (e.g. from a no-ID log or a stadium
re-use line). This is the single point of truth for card→image resolution.
-}
cachedImageUrl : Dict String CardData -> Action.CardRef -> Maybe String
cachedImageUrl cache card =
    -- The card's own picture; until it arrives, a basic Energy shows the picture of
    -- its type.
    cachedImageUrlFor cache card
        |> orElseMaybe (basicEnergyImageUrl card.name)


cachedImageUrlFor : Dict String CardData -> Action.CardRef -> Maybe String
cachedImageUrlFor cache card =
    case Dict.get card.id cache |> Maybe.andThen .imageUrl of
        Just url ->
            Just url

        Nothing ->
            -- Name-as-ID fallback: find a cached entry whose name matches.
            Dict.values cache
                |> List.filterMap
                    (\data ->
                        if data.name == Just card.name then
                            data.imageUrl

                        else
                            Nothing
                    )
                |> List.head


{-| Everything known about a card: its cached data (by id, else by name), or for a
basic Energy its fallback picture. The picture is the one `cachedImageUrl` finds. -}
cachedCardData : Dict String CardData -> Action.CardRef -> Maybe CardData
cachedCardData cache card =
    let
        byName =
            Dict.values cache |> List.filter (\data -> data.name == Just card.name) |> List.head
    in
    Dict.get card.id cache
        |> orElseMaybe byName
        |> orElseMaybe (basicEnergyCardData card.name)
        |> Maybe.map (\data -> { data | imageUrl = cachedImageUrl cache card |> orElseMaybe data.imageUrl })


{-| The big view of one card anywhere it is shown large: the picture with the
card's text beside it. Without data yet, just the picture (or the name). -}
viewBigCard : Dict String CardData -> String -> Action.CardRef -> Html Msg
viewBigCard cache maxHeight card =
    case cachedCardData cache card of
        Just data ->
            viewCardDetailSized maxHeight data

        Nothing ->
            div
                [ style "color" "white"
                , style "font-style" "italic"
                , style "padding" "4rem 3rem"
                ]
                [ text (card.name ++ "…") ]


{-| A Basic Energy known by name, as card data with its fallback picture. -}
basicEnergyCardData : String -> Maybe CardData
basicEnergyCardData name =
    basicEnergyImageUrl name
        |> Maybe.map
            (\u ->
                { imageUrl = Just u
                , attacks = []
                , abilities = []
                , category = Just "energy"
                , name = Just name
                , regulation = Nothing
                , subtypes = [ "Basic Energy" ]
                , rule = Nothing
                , stats = Nothing
                , localized = Nothing
                }
            )


handCardImage : Dict String CardData -> Maybe Action.CardRef -> Maybe String
handCardImage cache maybeCard =
    case maybeCard of
        Nothing ->
            Nothing

        Just card ->
            cachedThumbUrl 240 cache card


viewHandCard : Bool -> String -> (Maybe Action.CardRef -> Maybe String) -> Maybe Action.CardRef -> Html Msg
viewHandCard upsideDown color imageFor maybeCard =
    let
        -- Cards show only the top half, scaled up so the art fills the viewport
        radius =
            "4px"

        -- Opponent cards are rotated to mimic looking across a table
        rotationStyles =
            if upsideDown then
                [ style "transform" "rotate(180deg)" ]

            else
                []

        -- Shared layout styles for every card variant
        baseStyles =
            [ style "width" handCardW
            , style "height" handCardH
            , style "border-radius" radius
            , style "flex-shrink" "0"
            , style "box-sizing" "border-box"
            ]
    in
    case maybeCard of
        Just card ->
            case imageFor maybeCard of
                Just imageUrl ->
                    pictureOverPlaceholder
                        (baseStyles
                            ++ rotationStyles
                            ++ [ style "cursor" "pointer"
                               , onClick (CardClicked card.id card.name)
                               ]
                        )
                        card.name
                        imageUrl
                        "top center"

                Nothing ->
                    viewNoImageCard
                        (baseStyles
                            ++ rotationStyles
                            ++ [ style "cursor" "pointer"
                               , onClick (CardClicked card.id card.name)
                               ]
                        )
                        card.name

        Nothing ->
            -- Unknown card — card back rectangle
            div
                (baseStyles
                    ++ rotationStyles
                    ++ [ style "background" "#bfdbfe"
                       , style "border" "2px solid #1e40af"
                       ]
                )
                []


viewBenchRow : Bool -> Dict String CardData -> String -> InstanceState -> AttachmentState -> DamageState -> String -> List Slot -> Html Msg
viewBenchRow upsideDown cache bgColor instances attachments damageState player slots =
    div
        [ style "display" "flex"
        , style "align-items" "center"
        , style "gap" "0.35rem"
        , style "min-width" "0"
        ]
        [ -- Invisible spacer matching the label column in viewHandRow
          div
            [ style "display" "flex"
            , style "flex-direction" "column"
            , style "align-items" "center"
            , style "flex-shrink" "0"
            , style "gap" "0.2rem"
            , style "visibility" "hidden"
            ]
            [ div
                [ style "font-size" "0.7rem"
                , style "writing-mode" "vertical-rl"
                , style "max-height" "80px"
                ]
                [ text "X" ]
            , div
                [ style "font-size" "0.65rem" ]
                [ text "(0)" ]
            ]
        , div
            [ style "display" "flex"
            , style "align-items" "center"
            , style "justify-content" "center"
            , style "gap" "14px"
            , style "overflow-x" "auto"
            , style "flex" "1"
            , style "min-width" "0"
            , style "min-height" cardH
            , style "padding" "10px 10px 14px 14px"
            , style "background" bgColor
            , style "border-radius" "6px"
            ]
            (List.map
                (\slot ->
                    let
                        iid =
                            slot.instance

                        hp =
                            Dict.get iid damageState |> Maybe.withDefault 0

                        atts =
                            lookupAttachments attachments iid
                    in
                    withInstanceMarker (Just iid) (viewBenchCard upsideDown cache (preEvolutions instances slot.instance) atts hp [] slot.card)
                )
                slots
            )
        ]


{-| Colour of a player's side of the board (also used for hover outlines). -}
hlColorOf : Maybe Replay.Players -> String -> String
hlColorOf players name =
    case players of
        Just p ->
            if name == p.red then
                "#2c5282"

            else
                "#c53030"

        Nothing ->
            "#ed8936"


{-| Tags a board card with its instance id so a debug hover on a log move can
highlight it (see the hover script in index.html). Takes no layout space. -}
withInstanceMarker : Maybe Int -> Html Msg -> Html Msg
withInstanceMarker maybeIid inner =
    case maybeIid of
        Just iid ->
            div
                [ Html.Attributes.attribute "data-iid" (String.fromInt iid)
                , style "display" "contents"
                ]
                [ inner ]

        Nothing ->
            inner


{-| A card picture on top of the name placeholder. The picture comes through an
image resizer that can be slow, and a background image shows nothing until it has
loaded, and a picture that arrives piece by piece is painted top-down. So the
picture is an `img` that stays transparent until the browser says it has loaded
completely (the `reveal` class; see index.html), then fades in over the placeholder. `outer` is the card's size, shape,
click and rotation. -}
pictureOverPlaceholder : List (Html.Attribute Msg) -> String -> String -> String -> Html Msg
pictureOverPlaceholder outer name url position =
    div
        (outer ++ [ style "position" "relative", style "overflow" "hidden" ])
        [ viewNoImageCard
            [ style "position" "absolute"
            , style "inset" "0"
            , style "width" "100%"
            , style "height" "100%"
            , style "box-sizing" "border-box"
            ]
            name
        , img
            [ src url
            , alt ""
            , class "reveal"
            , style "position" "absolute"
            , style "inset" "0"
            , style "width" "100%"
            , style "height" "100%"
            , style "object-fit" "cover"
            , style "object-position" position
            ]
            []
        ]


{-| Fallback for any known card whose image hasn't loaded yet.
Shows a dark card with the card name centered, so it's clear what the card is.
-}
viewNoImageCard : List (Html.Attribute Msg) -> String -> Html Msg
viewNoImageCard extraStyles name =
    div
        ([ style "background" "#1a202c"
         , style "color" "white"
         , style "display" "flex"
         , style "align-items" "flex-start"
         , style "justify-content" "center"
         , style "text-align" "center"
         , style "font-size" "0.6rem"
         , style "font-weight" "600"
         , style "line-height" "1.3"
         , style "padding" "4px"
         , style "padding-top" "8px"
         , style "overflow" "hidden"
         ]
            ++ extraStyles
        )
        [ text name ]


{-| True if the attachment item is an Energy card.
Checks the cached category first; falls back to name-based heuristic when the
card is not yet in the cache (or has no category). -}
isEnergyAttachment : Dict String CardData -> Action.CardRef -> Bool
isEnergyAttachment cache item =
    case Dict.get item.id cache of
        Just cardData ->
            case cardData.category of
                Just cat ->
                    String.toLower cat == "energy"

                Nothing ->
                    String.contains "energy" (String.toLower item.name)

        Nothing ->
            String.contains "energy" (String.toLower item.name)


viewAttachmentCircle : Dict String CardData -> Action.CardRef -> Html Msg
viewAttachmentCircle cache item =
    let
        maybeUrl =
            cachedThumbUrl 160 cache item

        isBasicEnergy =
            basicEnergyImageUrl item.name /= Nothing

        bgPosition =
            if isBasicEnergy then
                "center 55%"

            else
                "center 30%"
    in
    div
        [ style "width" "18px"
        , style "height" "18px"
        , style "border-radius" "50%"
        , style "flex-shrink" "0"
        , style "background-color" "#e2e8f0"
        , -- a thin dark outline, as in the official app
          style "box-shadow" "0 0 3px 1px rgba(0,0,0,0.3), 0 1px 3px rgba(0,0,0,0.25)"
        , style "overflow" "hidden"
        , style "cursor" "pointer"
        , style "pointer-events" "auto"
        , onClick (CardClicked item.id item.name)
        ]
        [ case ( CardSource.energyIconOfName item.name, maybeUrl ) of
            -- A basic Energy shows its type's icon (the colour shows until it loads).
            ( Just icon, _ ) ->
                div
                    [ style "width" "100%"
                    , style "height" "100%"
                    , style "background-color" (basicEnergyColor item.name |> Maybe.withDefault "#e2e8f0")
                    , style "background-image" ("url('" ++ icon ++ "')")
                    , style "background-size" "cover"
                    , style "background-position" "center"
                    ]
                    []

            ( Nothing, Just u ) ->
                div
                    [ style "width" "100%"
                    , style "height" "100%"
                    , style "background-image" ("url('" ++ u ++ "')")
                    , style "background-size" "150%"
                    , style "background-position" bgPosition
                    ]
                    []

            ( Nothing, Nothing ) ->
                case basicEnergyColor item.name of
                    Just color ->
                        div
                            [ style "width" "100%"
                            , style "height" "100%"
                            , style "background" color
                            ]
                            []

                    Nothing ->
                        div
                            [ style "width" "100%"
                            , style "height" "100%"
                            , style "display" "flex"
                            , style "align-items" "center"
                            , style "justify-content" "center"
                            , style "font-size" "9px"
                            , style "font-weight" "700"
                            , style "color" "#4a5568"
                            , style "line-height" "1"
                            ]
                            [ text (abbreviateCardName item.name) ]
        ]


viewAttachmentRect : Dict String CardData -> Action.CardRef -> Html Msg
viewAttachmentRect cache item =
    let
        maybeUrl =
            cachedThumbUrl 240 cache item
    in
    div
        [ style "width" "34px"
        , style "height" "24px"
        , style "border-radius" "3px"
        , style "flex-shrink" "0"
        , style "background-color" "#e2e8f0"
        , style "border" "1.5px solid rgba(255,255,255,0.85)"
        , style "box-shadow" "0 1px 3px rgba(0,0,0,0.35)"
        , style "overflow" "hidden"
        , style "cursor" "pointer"
        , style "pointer-events" "auto"
        , onClick (CardClicked item.id item.name)
        ]
        [ case maybeUrl of
            Just u ->
                div
                    [ style "width" "100%"
                    , style "height" "100%"
                    , style "background-image" ("url('" ++ u ++ "')")
                    , style "background-size" "150%"
                    , style "background-position" "center 20%"
                    ]
                    []

            Nothing ->
                div
                    [ style "width" "100%"
                    , style "height" "100%"
                    , style "display" "flex"
                    , style "align-items" "center"
                    , style "justify-content" "center"
                    , style "font-size" "10px"
                    , style "font-weight" "700"
                    , style "color" "#4a5568"
                    , style "line-height" "1"
                    , style "text-align" "center"
                    ]
                    [ text (abbreviateCardName item.name) ]
        ]


viewBenchCard : Bool -> Dict String CardData -> List Action.CardRef -> List Action.CardRef -> Int -> List String -> Action.CardRef -> Html Msg
viewBenchCard upsideDown cache preEvos cardAttachments hpDamage conditions card =
    let
        maybeUrl =
            cachedThumbUrl 360 cache card

        -- Special conditions are shown as tokens (see statusTokens), never by
        -- turning the card; the only rotation is the opponent's viewing flip.
        totalRotationDeg =
            if upsideDown then
                180

            else
                0

        rotStyles =
            if totalRotationDeg == 0 then
                []

            else
                [ style "transform" ("rotate(" ++ String.fromInt totalRotationDeg ++ "deg)") ]

        -- Styles for the card image itself (fills the wrapper)
        cardStyles =
            [ style "width" "100%"
            , style "height" "100%"
            , style "border-radius" "4px"
            , style "box-sizing" "border-box"
            , style "cursor" "pointer"
            , onClick (stackClicked cache preEvos cardAttachments card)
            ]

        cardDiv =
            case maybeUrl of
                Just u ->
                    pictureOverPlaceholder (cardStyles ++ rotStyles) card.name u "center"

                Nothing ->
                    viewNoImageCard (cardStyles ++ rotStyles) card.name

    in
    let
        energyAttachments =
            cardAttachments
                |> List.filter (isEnergyAttachment cache)
                |> List.sortWith
                    (\a b ->
                        let
                            rank x =
                                if basicEnergyImageUrl x.name /= Nothing then
                                    0

                                else
                                    1
                        in
                        case compare (rank a) (rank b) of
                            EQ ->
                                compare a.name b.name

                            other ->
                                other
                    )

        toolAttachments =
            List.filter (\a -> not (isEnergyAttachment cache a)) cardAttachments

        -- The same grouping the stack gallery uses: by name.
        groupedEnergies =
            groupCardsBy .name energyAttachments

        -- Cancels the outer overlay wrapper's rotation so a badge's own shape and
        -- any text/number inside it stays upright, while its position still moves
        -- with the card (the wrapper rotates the badge's on-screen location; this
        -- rotates the badge's own rendering back).
        counterRotate =
            if totalRotationDeg == 0 then
                []

            else
                [ style "transform" ("rotate(" ++ String.fromInt -totalRotationDeg ++ "deg)") ]

        energyOverlay =
            if List.isEmpty groupedEnergies then
                []
            else
                [ div
                    ([ style "position" "absolute"
                     , style "bottom" "-9px"
                     , style "left" "-9px"
                     , style "display" "flex"
                     , style "flex-direction" "row"
                     , style "gap" "3px"
                     ]
                        ++ counterRotate
                    )
                    (List.map
                        (\( item, count ) ->
                            div
                                [ style "position" "relative" ]
                                (viewAttachmentCircle cache item
                                    :: (if count > 1 then
                                            [ -- the count in its own small white bubble, bottom right of the icon
                                              div
                                                [ style "position" "absolute"
                                                , style "bottom" "-2px"
                                                , style "right" "-5px"
                                                , style "min-width" "12px"
                                                , style "height" "12px"
                                                , style "padding" "0 2px"
                                                , style "box-sizing" "border-box"
                                                , style "border-radius" "6px"
                                                , style "background" "white"
                                                , style "box-shadow" "0 0 3px 1px rgba(0,0,0,0.3)"
                                                , style "display" "flex"
                                                , style "align-items" "center"
                                                , style "justify-content" "center"
                                                , style "font-size" "9px"
                                                , style "font-weight" "700"
                                                , style "color" "#1a202c"
                                                , style "line-height" "1"
                                                , style "pointer-events" "none"
                                                , style "z-index" "1"
                                                ]
                                                [ text (String.fromInt count) ]
                                            ]

                                        else
                                            []
                                       )
                                )
                        )
                        groupedEnergies
                    )
                ]

        toolOverlay =
            if List.isEmpty toolAttachments then
                []
            else
                [ div
                    ([ style "position" "absolute"
                     , style "top" "25%"
                     , style "left" "-10px"
                     , style "display" "flex"
                     , style "flex-direction" "column"
                     , style "gap" "2px"
                     ]
                        ++ counterRotate
                    )
                    (List.map (viewAttachmentRect cache) toolAttachments)
                ]
    in
    let
        damageOverlay =
            if hpDamage > 0 then
                [ div
                    ([ style "position" "absolute"
                     , style "top" "25%"
                     , style "right" "2px"
                     , style "background" "#d69e2e"
                     , style "color" "white"
                     , style "border-radius" "50%"
                     , style "width" "28px"
                     , style "height" "28px"
                     , style "box-sizing" "border-box"
                     , style "font-size" "0.65rem"
                     , style "font-weight" "700"
                     , style "display" "flex"
                     , style "align-items" "center"
                     , style "justify-content" "center"
                     , style "pointer-events" "none"
                     , style "flex-shrink" "0"
                     , style "border" "1.5px solid rgba(255,255,255,0.85)"
                     , style "text-shadow" "0 0 3px rgba(0,0,0,0.9), 0 1px 3px rgba(0,0,0,0.9)"
                     ]
                        ++ counterRotate
                    )
                    [ text (String.fromInt hpDamage) ]
                ]

            else
                []

        statusTokens =
            List.filterMap identity
                [ if List.member "Asleep" conditions then
                    Just ( "zZ", "#3182ce", "0 0 2px rgba(0,0,0,0.85), 0 0 2px rgba(0,0,0,0.85)" )

                  else
                    Nothing
                , if List.member "Confused" conditions then
                    Just ( "?", "#805ad5", "0 0 2px rgba(0,0,0,0.85), 0 0 2px rgba(0,0,0,0.85)" )

                  else
                    Nothing
                , if List.member "Paralyzed" conditions then
                    Just ( "⚡", "#ecc94b", "0 0 2px rgba(0,0,0,0.85), 0 0 2px rgba(0,0,0,0.85)" )

                  else
                    Nothing
                , if List.member "Burned" conditions then
                    Just ( "🔥", "#a82222", "0 0 2px rgba(0,0,0,0.85), 0 0 2px rgba(0,0,0,0.85)" )

                  else
                    Nothing
                , if List.member "Poisoned" conditions then
                    Just ( "☠️", "#2f855a", "0 0 2px rgba(0,0,0,0.85), 0 0 2px rgba(0,0,0,0.85)" )

                  else
                    Nothing
                ]

        -- Status tokens sit in a single horizontal row just below the damage counter,
        -- right-aligned with it. Always full size with a tight gap; with three the row
        -- reaches slightly past the card's left edge rather than shrinking.
        statusOverlay =
            if List.isEmpty statusTokens then
                []

            else
                [ div
                    [ style "position" "absolute"
                    , style "top" "calc(25% + 32px)"
                    , style "right" "2px"
                    , style "display" "flex"
                    , style "flex-direction" "row"
                    , style "justify-content" "flex-end"
                    , style "gap" "2px"
                    ]
                    (List.map
                        (\( emoji, color, glow ) ->
                            div
                                ([ style "background" color
                                 , style "color" "white"
                                 , style "border-radius" "50%"
                                 , style "width" "28px"
                                 , style "height" "28px"
                                 , style "flex-shrink" "0"
                                 , style "overflow" "hidden"
                                 , style "box-sizing" "border-box"
                                 , style "font-size" "0.9rem"
                                 , style "font-weight" "800"
                                 , style "text-shadow" glow
                                 , style "display" "flex"
                                 , style "align-items" "center"
                                 , style "justify-content" "center"
                                 , style "pointer-events" "none"
                                 , style "border" "1.5px solid rgba(255,255,255,0.85)"
                                 , style "box-shadow" "0 1px 3px rgba(0,0,0,0.35)"
                                 ]
                                    ++ counterRotate
                                )
                                [ text emoji ]
                        )
                        statusTokens
                    )
                ]

        overlayItems =
            energyOverlay ++ toolOverlay ++ statusOverlay ++ damageOverlay

        -- Overlays are positioned relative to the card's un-rotated corners
        -- (e.g. "top-right" for damage). Rotating this wrapper the same amount
        -- as the card carries their positions along with it; each overlay's own
        -- counterRotate then cancels that rotation locally, keeping its shape
        -- and any text upright.
        rotatedOverlays =
            if List.isEmpty overlayItems then
                []

            else
                [ div
                    ([ style "position" "absolute"
                     , style "top" "0"
                     , style "left" "0"
                     , style "width" "100%"
                     , style "height" "100%"
                     , style "pointer-events" "none"
                     ]
                        ++ rotStyles
                    )
                    overlayItems
                ]
    in
    div
        [ style "position" "relative"
        , style "width" cardW
        , style "height" cardH
        , style "flex-shrink" "0"
        ]
        (cardDiv :: rotatedOverlays)



{-| The active zone combines both active spots and the stadium into one row.
Active spots are stacked vertically in the center. Stadium slots sit two card-widths
out on each side: blue's on the left (upside-down), red's on the right.
-}
viewActiveZone : Replay.Players -> Dict String CardData -> Bool -> Maybe StadiumState -> InstanceState -> AttachmentState -> DamageState -> ConditionState -> Maybe CurrentPlay -> Html Msg
viewActiveZone players cache flipOpponent maybeStadium instances attachments damageState conditions maybePlay =
    let
        red =
            players.red

        stadiumSlot maybeEntry =
            case maybeEntry of
                Just ( cards, upsideDown, shadowColor ) ->
                    let
                        pair =
                            List.length cards > 1

                        -- Halves touch, and the border goes round the whole.
                        cardBox card =
                            div
                                ([ style "width" cardW
                                 , style "height" cardH
                                 , style "flex-shrink" "0"
                                 , style "overflow" "hidden"
                                 ]
                                    ++ (if pair then
                                            -- Clicks go to the pair, not to one half.
                                            [ style "pointer-events" "none" ]

                                        else
                                            []
                                       )
                                )
                                [ viewBenchCard upsideDown cache [] [] 0 [] card ]
                    in
                    div
                        ([ style "display" "flex"
                         , style "flex-shrink" "0"
                         , style "border-radius" "4px"
                         , style "box-shadow" ("0 0 0 4px " ++ shadowColor)
                         , style "overflow" "hidden"
                         ]
                            ++ (if pair then
                                    [ style "cursor" "pointer", onClick (HalvesClicked cards) ]

                                else
                                    []
                               )
                        )
                        (List.map cardBox cards)

                Nothing ->
                    div
                        [ style "width" cardW
                        , style "height" cardH
                        , style "border-radius" "4px"
                        , style "flex-shrink" "0"
                        , style "border" "2px dashed #cbd5e0"
                        , style "box-sizing" "border-box"
                        ]
                        []

        activeCard upsideDown activePlayer =
            case activeSlot instances activePlayer of
                Just { instance, card } ->
                    let
                        maybeIid =
                            Just instance

                        hp =
                            maybeIid |> Maybe.andThen (\iid -> Dict.get iid damageState) |> Maybe.withDefault 0

                        atts =
                            maybeIid |> Maybe.map (lookupAttachments attachments) |> Maybe.withDefault []

                        conds =
                            maybeIid |> Maybe.map (lookupConditions conditions) |> Maybe.withDefault []
                    in
                    withInstanceMarker maybeIid (viewBenchCard upsideDown cache (maybeIid |> Maybe.map (preEvolutions instances) |> Maybe.withDefault []) atts hp conds card)

                Nothing ->
                    div
                        [ style "width" cardW
                        , style "height" cardH
                        , style "border-radius" "4px"
                        , style "flex-shrink" "0"
                        , style "border" "2px dashed #cbd5e0"
                        , style "box-sizing" "border-box"
                        ]
                        []

        -- Single stadium slot: flip if the opponent played it; border color by player
        stadiumEntry =
            case maybeStadium of
                Just s ->
                    let
                        upsideDown =
                            flipOpponent && s.player /= red

                        borderColor =
                            if s.player == red then
                                "rgba(44, 82, 130, 0.45)"

                            else
                                "rgba(197, 48, 48, 0.45)"
                    in
                    Just ( stadiumCardsInOrder s, upsideDown, borderColor )

                Nothing ->
                    Nothing
    in
    div
        [ style "display" "flex"
        , style "align-items" "center"
        , style "gap" "0.35rem"
        , style "min-width" "0"
        , style "padding-bottom" "1rem"
        ]
        [ -- Invisible spacer matching the label column in viewHandRow
          div
            [ style "display" "flex"
            , style "flex-direction" "column"
            , style "align-items" "center"
            , style "flex-shrink" "0"
            , style "gap" "0.2rem"
            , style "visibility" "hidden"
            ]
            [ div
                [ style "font-size" "0.7rem"
                , style "writing-mode" "vertical-rl"
                , style "max-height" "80px"
                ]
                [ text "X" ]
            , div
                [ style "font-size" "0.65rem" ]
                [ text "(0)" ]
            ]

        -- 5-column grid:  1fr | 72px gap | auto (active) | 72px gap | 1fr
        -- The outer 1fr columns are equal, so the auto active column is exactly
        -- centered. The 72px columns provide one-card spacing on each side.
        -- Stadium spans both rows in col 1; play info rows land in col 5.
        -- row-gap: 0.4rem separates the two rows.
        -- align-items: start + padding-top: 1rem on active + line-height: 1 on
        -- play-info labels keeps card images pixel-aligned across columns.
        , let
            isTookPrize =
                Maybe.map isTookPrizePlay maybePlay |> Maybe.withDefault False

            bluePlay =
                case maybePlay of
                    Just play ->
                        let bluePlayedCard = if play.player /= red then play.card else Nothing
                        in viewPlayerPlayInfo cache flipOpponent isTookPrize (playLabelOf play) "#c53030" play.blue bluePlayedCard
                    Nothing ->
                        text ""

            redPlay =
                case maybePlay of
                    Just play ->
                        let redPlayedCard = if play.player == red then play.card else Nothing
                        in viewPlayerPlayInfo cache False isTookPrize (playLabelOf play) "#2c5282" play.red redPlayedCard
                    Nothing ->
                        text ""
          in
          div
            [ style "display" "grid"
            , style "grid-template-columns" "minmax(0,1fr) 72px auto 72px minmax(0,1fr)"
            , style "grid-template-rows" (activeRowH ++ " " ++ activeRowH)
            , style "row-gap" "0.4rem"
            , style "align-items" "end"
            , style "flex" "1"
            , style "min-width" "0"
            ]
            [ -- Stadium: col 1, spans both rows, vertically centered between them
              div
                [ style "grid-column" "1"
                , style "grid-row" "1 / 3"
                , style "align-self" "center"
                , style "display" "flex"
                , style "justify-content" "flex-end"
                , style "align-items" "center"
                ]
                [ stadiumSlot stadiumEntry ]

            -- Blue active: col 3, row 1
            , div
                [ style "grid-column" "3"
                , style "grid-row" "1"
                ]
                [ activeCard flipOpponent players.blue ]

            -- Red active: col 3, row 2
            , div
                [ style "grid-column" "3"
                , style "grid-row" "2"
                ]
                [ activeCard False players.red ]

            -- Blue play info: col 5, row 1  (clip so tall content never bleeds into the other row)
            , div
                [ style "grid-column" "5"
                , style "grid-row" "1"
                , style "overflow" "hidden"
                , style "min-width" "0"
                ]
                [ bluePlay ]

            -- Red play info: col 5, row 2  (clip so tall content never bleeds into the other row)
            , div
                [ style "grid-column" "5"
                , style "grid-row" "2"
                , style "overflow" "hidden"
                , style "min-width" "0"
                ]
                [ redPlay ]
            ]
        ]


{-| A card thumbnail at the standard hand size, used for both the hand panel
and the played-card panel. Always an <img> with a gray background placeholder
so there is no flicker when the image loads.
-}
viewKnownCardThumb : Bool -> Dict String CardData -> Action.CardRef -> Html Msg
viewKnownCardThumb upsideDown cache card =
    let
        maybeUrl =
            cachedThumbUrl 240 cache card

        baseStyles =
            [ style "width" cardW
            , style "height" cardH
            , style "border-radius" "4px"
            , style "flex-shrink" "0"
            , style "box-sizing" "border-box"
            , style "cursor" "pointer"
            , onClick (CardClicked card.id card.name)
            ]
            ++ (if upsideDown then [ style "transform" "rotate(180deg)" ] else [])
    in
    case maybeUrl of
        Just imageUrl ->
            pictureOverPlaceholder baseStyles card.name imageUrl "center"

        Nothing ->
            viewNoImageCard baseStyles card.name


type PlayItem
    = KnownPlayCard Action.CardRef
    | UnknownPlayCards Int


collapseUnknowns : List (Maybe Action.CardRef) -> List PlayItem
collapseUnknowns cards =
    let
        known =
            List.filterMap (Maybe.map KnownPlayCard) cards

        unknownCount =
            List.length (List.filter ((==) Nothing) cards)
    in
    if unknownCount > 0 then
        UnknownPlayCards unknownCount :: known

    else
        known


{-| A card-back rectangle with an optional ×N count label.
Width/height should match the card slot for the context it's used in.
-}
viewUnknownCardBack : String -> String -> Bool -> Int -> Html Msg
viewUnknownCardBack w h upsideDown count =
    div
        [ style "width" w
        , style "height" h
        , style "border-radius" "4px"
        , style "flex-shrink" "0"
        , style "box-sizing" "border-box"
        , style "background" "#bfdbfe"
        , style "border" "2px solid #1e40af"
        , style "display" "flex"
        , style "align-items" "center"
        , style "justify-content" "center"
        , style "font-size" "1rem"
        , style "font-weight" "700"
        , style "color" "#1e40af"
        , style "transform"
            (if upsideDown then
                "rotate(180deg)"

             else
                ""
            )
        ]
        (if count > 1 then
            [ span
                [ style "transform"
                    (if upsideDown then
                        "rotate(180deg)"

                     else
                        ""
                    )
                , style "display" "inline-block"
                ]
                [ text ("×" ++ String.fromInt count) ]
            ]

         else
            []
        )


{-| Render the play info (played card + discarded / shuffled / drawn) for a
single player next to their active card slot. Returns `text ""` when there is
nothing to show for that player.
-}
viewPlayerPlayInfo : Dict String CardData -> Bool -> Bool -> String -> String -> PlayerCards -> Maybe Action.CardRef -> Html Msg
viewPlayerPlayInfo cache upsideDown isTookPrize playedLabel color playerCards maybePlayedCard =
    let
        viewPlayItem item =
            case item of
                KnownPlayCard card ->
                    viewKnownCardThumb upsideDown cache card

                UnknownPlayCards n ->
                    viewUnknownCardBack cardW cardH upsideDown n

        labeledGroup label cards =
            div
                [ style "display" "flex"
                , style "flex-direction" "column"
                , style "gap" "0.3rem"
                , style "flex-shrink" "0"
                ]
                [ div
                    [ style "font-size" "0.7rem"
                    , style "font-weight" "600"
                    , style "color" color
                    , style "line-height" "1"
                    ]
                    [ text label ]
                , div
                    [ style "display" "flex"
                    , style "gap" "0.35rem"
                    ]
                    (List.map viewPlayItem (collapseUnknowns cards))
                ]

        optionalGroup label cards =
            if List.isEmpty cards then
                []

            else
                [ labeledGroup label cards ]

        cardGroups =
            if isTookPrize then
                optionalGroup "Prizes taken" playerCards.drawn

            else
                (case maybePlayedCard of
                    Just card ->
                        [ labeledGroup playedLabel [ Just card ] ]

                    Nothing ->
                        []
                )
                    ++ optionalGroup "Discarded" playerCards.discarded
                    ++ optionalGroup "Shuffled" playerCards.shuffled
                    ++ optionalGroup "Drawn" playerCards.drawn
                    ++ optionalGroup "Benched" playerCards.benched
    in
    if List.isEmpty cardGroups then
        text ""

    else
        div
            [ style "display" "flex"
            , style "flex-direction" "row"
            , style "align-items" "flex-start"
            , style "gap" "0.5rem"
            , style "overflow-x" "auto"
            , Html.Attributes.class "play-info-scroll"
            ]
            cardGroups


{-| The heading over the card a play used: an activated Energy or Tool says so. -}
playLabelOf : CurrentPlay -> String
playLabelOf play =
    if play.activated then
        "Activated"

    else
        "Played"


isTookPrizePlay : CurrentPlay -> Bool
isTookPrizePlay play =
    play.tookPrize




-- VIEW


{- Card dimension constants.
   All card sizes are derived from `cardH` (14 vh) so they scale with
   the viewport and fill the available screen space.

   Bench / active / pile cards  – portrait, aspect ratio 0.72 : 1
   Hand cards                   – landscape crop, aspect ratio 0.86 : 0.60
-}


cardH : String
cardH =
    "14vh"


cardW : String
cardW =
    "calc(14vh * 0.72)"


handCardH : String
handCardH =
    "calc(14vh * 0.60)"


handCardW : String
handCardW =
    "calc(14vh * 0.86)"


{-| Height of one active-zone grid row: card height plus 1 rem for the
play-info label that floats above the card.
-}
activeRowH : String
activeRowH =
    "calc(14vh + 1rem)"


view : Model -> Html Msg
view model =
    div
        [ style "font-family" "system-ui, -apple-system, sans-serif"
        , style "padding" "0.5rem 1.5rem 0"
        , style "color" "#1a202c"
        , style "height" "100%"
        , style "display" "flex"
        , style "flex-direction" "column"
        , style "box-sizing" "border-box"
        ]
        -- Two-column layout: play state (75%) on the left, action log (25%) on the right
        [ div
            [ style "flex" "1"
            , style "min-height" "0"
            , style "display" "flex"
            , style "flex-direction" "row"
            , style "gap" "1.5rem"
            , style "margin-top" "0.5rem"
            ]
            [ -- Left column: URL bar + play state
              div
                [ style "flex" "3"
                , style "min-width" "0"
                , style "display" "flex"
                , style "flex-direction" "column"
                ]
                [ div [ style "flex-shrink" "0", style "margin-bottom" "0.25rem" ] [ viewUrlBar model ]
                , case model of
                    Loaded _ replay sectionIndex groupIndex _ cache ctx ->
                        case replay.players of
                            Just players ->
                                let
                                    everything =
                                        enrichEverything players ctx.choices replay

                                    groups =
                                        everything
                                            |> List.filter (\e -> compare ( e.section, e.group ) ( sectionIndex, groupIndex ) /= GT)
                                            |> List.map .enriched

                                    hand =
                                        computeHand players groups

                                    stadium =
                                        computeStadium players groups

                                    piles =
                                        computePiles players groups

                                    attachments =
                                        computeAttachments players groups

                                    damageState =
                                        computeDamage players groups

                                    instances =
                                        computeInstances players groups

                                    conditions =
                                        computeConditions players groups

                                    maybePlay =
                                        currentGroupFrom replay sectionIndex groupIndex groups
                                            |> Maybe.andThen (currentPlayFor players instances attachments)
                                in
                                viewHandState players cache ctx.flipOpponent hand stadium instances attachments damageState conditions piles maybePlay (currentGroupFrom replay sectionIndex groupIndex groups) (attentionPlaces everything) ( sectionIndex, groupIndex )

                            Nothing ->
                                text ""

                    _ ->
                        text ""
                ]

            -- Right column: settings + action log
            , div
                [ style "flex" "0 0 320px"
                , style "min-height" "0"
                , style "display" "flex"
                , style "flex-direction" "column"
                ]
                [ viewSettings model
                , viewContent model
                ]
            ]

        , case model of
            Loaded _ replay si gi (Just (ShowingPile kind player inner)) cache ctxForModal ->
                let
                    modal =
                        case replay.players of
                            Nothing ->
                                text ""

                            Just players ->
                                let
                                    groups =
                                        collectAndCorrectGroups players ctxForModal.choices replay si gi
                                in
                                case kind of
                                    DiscardPile ->
                                        let
                                            discard =
                                                computeDiscard players groups
                                        in
                                        viewDiscardModal cache
                                            player
                                            (if player == players.red then
                                                discard.red

                                             else
                                                discard.blue
                                            )

                                    DeckPile tab ->
                                        viewDeckModal cache
                                            tab
                                            player
                                            (Dict.get player ctxForModal.decklists |> Maybe.withDefault "")
                                            (deckKnowledgeAt players ctxForModal.choices replay si gi player)

                                    PrizePile ->
                                        viewPrizesModal cache
                                            player
                                            (prizeCardsFor player (computePrizeCards players groups) players)
                                            (prizesRemaining players (computePiles players groups) player)
                in
                div []
                    (modal
                        :: (case inner of
                                Just innerPopup ->
                                    [ viewCardPopup cache innerPopup ]

                                Nothing ->
                                    []
                           )
                    )

            Loaded _ replay si gi (Just ShowingBoardImage) cache ctx ->
                viewBoardImage replay si gi cache ctx

            Loaded _ _ _ _ (Just popup) cache _ ->
                viewCardPopup cache popup

            _ ->
                text ""
        ]


viewSettings : Model -> Html Msg
viewSettings model =
    let
        debug =
            currentDebug model
    in
    div
        [ style "flex-shrink" "0"
        , style "padding" "0.4rem 0"
        , style "display" "flex"
        , style "flex-direction" "column"
        , style "gap" "0.35rem"
        ]
        [ div
            [ style "display" "flex"
            , style "align-items" "center"
            , style "justify-content" "space-between"
            , style "gap" "0.5rem"
            ]
            [ languageSelect model
            , shareButton model
            ]
        , -- Debug tools get a row of their own so nothing wraps in the narrow sidebar.
          if debug then
            div
                [ style "display" "flex"
                , style "align-items" "center"
                , style "gap" "0.5rem"
                , style "white-space" "nowrap"
                ]
                [ span
                    [ style "padding" "0.1rem 0.4rem"
                    , style "border-radius" "4px"
                    , style "background" "rgba(237, 137, 54, 0.15)"
                    , style "border" "1px solid #ed8936"
                    , style "font-size" "0.65rem"
                    , style "color" "#c05621"
                    , style "font-weight" "700"
                    , style "letter-spacing" "0.05em"
                    , style "user-select" "none"
                    ]
                    [ text "DEBUG" ]
                , -- Forget every choice made (the URL's and the saved ones loaded
                  -- with the fixture), back to Enrich's guesses.
                  Html.button
                    [ onClick ResetChoices
                    , style "cursor" "pointer"
                    , style "padding" "0.1rem 0.5rem"
                    , style "border-radius" "4px"
                    , style "border" "1px solid #a0aec0"
                    , style "background" "white"
                    , style "font-size" "0.7rem"
                    , style "color" "#4a5568"
                    , style "white-space" "nowrap"
                    ]
                    [ text ("Reset choices (" ++ String.fromInt (Dict.size (currentChoices model)) ++ ")") ]
                , -- The picture of this position that BoardImage draws (for checking it).
                  Html.button
                    [ onClick ShowBoardImage
                    , style "cursor" "pointer"
                    , style "padding" "0.1rem 0.5rem"
                    , style "border-radius" "4px"
                    , style "border" "1px solid #a0aec0"
                    , style "background" "white"
                    , style "font-size" "0.7rem"
                    , style "color" "#4a5568"
                    , style "white-space" "nowrap"
                    ]
                    [ text "Board image" ]
                ]

          else
            text ""
        ]


{-| Debug: the picture of the current position that `BoardImage` draws, over the
page, with a link to download the SVG. Click outside the picture to close it. -}
viewBoardImage : Replay.Replay -> Int -> Int -> Dict String CardData -> ViewContext -> Html Msg
viewBoardImage replay si gi cache ctx =
    case replay.players of
        Nothing ->
            text ""

        Just players ->
            let
                groups =
                    collectAndCorrectGroups players ctx.choices replay si gi

                board =
                    boardImage
                        { players = players
                        , title = "Debug board  ·  step " ++ String.fromInt si ++ "." ++ String.fromInt gi
                        , subtitle = currentGroupFrom replay si gi groups |> Maybe.map .raw |> Maybe.withDefault ""
                        , instances = computeInstances players groups
                        , hand = computeHand players groups
                        , piles = computePiles players groups
                        , attachments = computeAttachments players groups
                        , damage = computeDamage players groups
                        , conditions = computeConditions players groups
                        , stadium = computeStadium players groups
                        , kind = discardKind cache
                        }

                images =
                    BoardImage.cards board
                        |> List.filterMap (\card -> cachedThumbUrl 0 cache card |> Maybe.map (Tuple.pair card.id))
                        |> (++)
                            (BoardImage.energyTypes
                                |> List.filterMap
                                    (\kind ->
                                        CardSource.energyIconUrl (String.toUpper (String.left 1 kind) ++ String.dropLeft 1 kind)
                                            |> Maybe.map (Tuple.pair ("icon:" ++ kind))
                                    )
                            )
                        |> Dict.fromList

                svg =
                    BoardImage.render images board
            in
            div
                [ onClick CloseCard
                , style "position" "fixed"
                , style "inset" "0"
                , style "background" "rgba(0,0,0,0.7)"
                , style "display" "flex"
                , style "flex-direction" "column"
                , style "align-items" "center"
                , style "justify-content" "center"
                , style "gap" "0.5rem"
                , style "z-index" "1000"
                , style "cursor" "pointer"
                ]
                [ Html.a
                    [ Html.Attributes.href ("data:image/svg+xml;charset=utf-8," ++ Url.percentEncode svg)
                    , Html.Attributes.download ("board-" ++ String.fromInt si ++ "-" ++ String.fromInt gi ++ ".svg")
                    , Html.Events.stopPropagationOn "click" (Decode.succeed ( NoOp, True ))
                    , style "color" "white"
                    , style "font-size" "0.85rem"
                    ]
                    [ text "Download SVG" ]
                , Html.node "svg-markup"
                    [ Html.Attributes.attribute "markup" svg
                    , Html.Events.stopPropagationOn "click" (Decode.succeed ( NoOp, True ))
                    , style "display" "block"
                    , style "overflow" "auto"
                    , style "max-width" "96vw"
                    , style "max-height" "92vh"
                    , style "cursor" "default"
                    ]
                    []
                ]


{-| Which language the big card's text and pictures are in. Only once a replay
is loaded; the reader's choice is remembered by the page script. -}
languageSelect : Model -> Html Msg
languageSelect model =
    case model of
        Loaded _ _ _ _ _ _ ctx ->
            div
                [ style "display" "inline-flex"
                , style "gap" "2px"
                , style "flex-shrink" "0"
                ]
                (CardSource.languages
                    |> List.map
                        (\( code, name ) ->
                            Html.button
                                [ onClick (LanguageSelected code)
                                , Html.Attributes.title name
                                , Html.Attributes.attribute "aria-pressed"
                                    (if code == ctx.language then
                                        "true"

                                     else
                                        "false"
                                    )
                                , style "cursor" "pointer"
                                , style "padding" "0 0.2rem"
                                , style "line-height" "1.3"
                                , style "font-size" "0.95rem"
                                , style "border-radius" "4px"
                                , style "border"
                                    (if code == ctx.language then
                                        "1px solid #4a5568"

                                     else
                                        "1px solid transparent"
                                    )
                                , style "background"
                                    (if code == ctx.language then
                                        "white"

                                     else
                                        "transparent"
                                    )
                                , style "opacity"
                                    (if code == ctx.language then
                                        "1"

                                     else
                                        "0.5"
                                    )
                                ]
                                [ span [ class "lang-emoji" ] [ text (languageFlag code) ]
                                , span [ class "lang-code" ] [ text (languageLetters code) ]
                                ]
                        )
                )

        _ ->
            text ""


languageFlag : String -> String
languageFlag code =
    case code of
        "de" ->
            "🇩🇪"

        "es" ->
            "🇪🇸"

        "fr" ->
            "🇫🇷"

        "it" ->
            "🇮🇹"

        "ptbr" ->
            "🇧🇷"

        _ ->
            "🇺🇸"


{-| What stands in for the flag where the system has no flag emoji (Windows). -}
languageLetters : String -> String
languageLetters code =
    case code of
        "ptbr" ->
            "PT"

        _ ->
            String.toUpper code


{-| Copies the page's current link (replay, section and group, flip, choices) to
the clipboard. Done by the page script (see data-share in index.html), which
also shows "Copied" for a moment. Only once a replay is loaded. -}
shareButton : Model -> Html Msg
shareButton model =
    case model of
        Loaded _ _ _ _ _ _ _ ->
            Html.button
                [ Html.Attributes.attribute "data-share" ""
                , Html.Attributes.title "Copy a link to this exact step"
                , style "cursor" "pointer"
                , style "padding" "0.1rem 0.6rem"
                , style "border-radius" "4px"
                , style "border" "1px solid #a0aec0"
                , style "background" "white"
                , style "font-size" "0.72rem"
                , style "color" "#4a5568"
                , style "white-space" "nowrap"
                , style "flex-shrink" "0"
                ]
                [ span [ Html.Attributes.class "share-label" ] [ text "🔗 Share" ] ]

        _ ->
            text ""


viewUrlBar : Model -> Html Msg
viewUrlBar model =
    let
        url =
            currentUrl model

        isLoading =
            case model of
                Loading _ _ _ _ ->
                    True

                Retrying _ _ _ _ ->
                    True

                _ ->
                    False

        hasError =
            case model of
                Failed _ _ ->
                    True

                _ ->
                    False
    in
    div [ style "margin-bottom" "0.25rem" ]
        [ div
            [ style "display" "flex"
            , style "gap" "0.5rem"
            ]
            [ input
                [ type_ "url"
                , placeholder "Paste a raw replay file URL…"
                , value url
                , onInput UrlChanged
                , onEnter LoadClicked
                , style "flex" "1"
                , style "min-width" "0"
                , style "padding" "0.6rem 0.75rem"
                , style "font-size" "0.95rem"
                , style "border"
                    (if hasError then
                        "1px solid #fc8181"

                     else
                        "1px solid #cbd5e0"
                    )
                , style "border-radius" "6px"
                , style "outline" "none"
                ]
                []
            , button
                [ onClick LoadClicked
                , style "padding" "0.6rem 1.5rem"
                , style "background"
                    (if isLoading then
                        "#a0aec0"

                     else
                        "#4a5568"
                    )
                , style "color" "white"
                , style "border" "none"
                , style "border-radius" "6px"
                , style "cursor"
                    (if isLoading then
                        "default"

                     else
                        "pointer"
                    )
                , style "font-size" "0.95rem"
                , style "font-weight" "600"
                , style "white-space" "nowrap"
                ]
                [ text
                    (if isLoading then
                        "Loading…"

                     else
                        "Load"
                    )
                ]
            ]
        , case model of
            Failed _ err ->
                div
                    [ style "margin-top" "0.5rem"
                    , style "color" "#e53e3e"
                    , style "font-size" "0.875rem"
                    ]
                    [ text err ]

            _ ->
                text ""
        ]


onEnter : msg -> Html.Attribute msg
onEnter msg =
    Html.Events.on "keydown"
        (Decode.field "key" Decode.string
            |> Decode.andThen
                (\key ->
                    if key == "Enter" then
                        Decode.succeed msg

                    else
                        Decode.fail "not enter"
                )
        )


viewContent : Model -> Html Msg
viewContent model =
    case model of
        EnteringUrl _ _ _ ->
            text ""

        Loading _ _ _ _ ->
            div
                [ style "color" "#718096"
                , style "font-style" "italic"
                ]
                [ text "Loading replay…" ]

        Retrying _ _ _ _ ->
            div
                [ style "color" "#718096"
                , style "font-style" "italic"
                ]
                [ text "Loading replay…" ]

        Loaded _ replay index groupIndex _ cache ctx ->
            viewReplay ctx cache replay index groupIndex

        Failed _ _ ->
            text ""


sectionGroupCount : Replay.Section -> Int
sectionGroupCount section =
    case section of
        Replay.SetupSection lines ->
            List.length (Enrich.groupSection lines)

        Replay.TurnSection _ lines ->
            List.length (Enrich.groupSection lines)

        Replay.CheckupSection lines ->
            List.length (Enrich.groupSection lines)

        Replay.ResultSection _ ->
            1


viewReplay : ViewContext -> Dict String CardData -> Replay.Replay -> Int -> Int -> Html Msg
viewReplay ctx cache replay sectionIndex groupIndex =
    let
        players =
            replay.players

        total =
            List.length replay.sections

        -- Fold over all sections, accumulating instance state, to produce corrected
        -- groups with their per-group preInstances for use in both display and correction.
        sectionsWithPres : List ( Replay.Section, List ( Action.ActionGroup, Action.ActionGroup ) )
        sectionsWithPres =
            case players of
                Nothing ->
                    List.map (\sec -> ( sec, [] )) replay.sections

                Just ps ->
                    List.foldl
                        (\( sectionNumber, section ) ( state, acc ) ->
                            let
                                rawGroups =
                                    Enrich.groupSection (sectionLines section)

                                isSetup =
                                    case section of
                                        Replay.SetupSection _ ->
                                            True

                                        _ ->
                                            False

                                ( newState, revGroups ) =
                                    List.foldl
                                        (\( group, following ) ( st, gacc ) ->
                                            let
                                                ( enriched, nextState ) =
                                                    enrichStepAhead following ps isSetup (groupChoicesFor ctx.choices sectionNumber (List.length gacc)) st group
                                            in
                                            -- Keep the raw group next to the enriched one so the
                                            -- view can mark lines that were corrected.
                                            ( nextState, ( group, enriched ) :: gacc )
                                        )
                                        ( state, [] )
                                        (withNext rawGroups)
                            in
                            ( newState, ( section, List.reverse revGroups ) :: acc )
                        )
                        ( emptyKnown, [] )
                        (List.indexedMap Tuple.pair replay.sections)
                        |> Tuple.second
                        |> List.reverse

        currentSectionWithPre =
            sectionsWithPres |> List.drop sectionIndex |> List.head

        currentSection =
            Maybe.map Tuple.first currentSectionWithPre

        pastSectionsWithPre =
            List.take sectionIndex sectionsWithPres

        -- Nav bar info for the current section
        ( badge, extra, borderColor ) =
            sectionNavInfo players currentSection

        -- Current section: visible groups reversed (most recent at top)
        currentContent =
            case currentSectionWithPre of
                Nothing ->
                    []

                Just ( section, groupsWithPre ) ->
                    case section of
                        Replay.ResultSection result ->
                            [ viewResultContent players result ]

                        _ ->
                            List.take (groupIndex + 1) groupsWithPre
                                |> List.reverse
                                |> List.indexedMap
                                    (\i ( group, enriched ) ->
                                        div
                                            (if i > 0 then
                                                [ style "opacity" "0.4" ]

                                             else
                                                []
                                            )
                                            (viewActionGroup ctx ( sectionIndex, groupIndex - i ) players cache group enriched)
                                    )

        -- Past sections: most recent first, each preceded by a divider
        pastContent =
            pastSectionsWithPre
                |> List.reverse
                |> List.indexedMap Tuple.pair
                |> List.concatMap
                    (\( k, ( section, groupsWithPre ) ) ->
                        viewSectionDivider players section
                            :: viewPastSectionGroups ctx (sectionIndex - 1 - k) cache players section groupsWithPre
                    )

        totalGroupsInCurrent =
            currentSection |> Maybe.map sectionGroupCount |> Maybe.withDefault 0

        hasPrev =
            groupIndex > 0 || sectionIndex > 0

        hasNext =
            groupIndex < totalGroupsInCurrent - 1 || sectionIndex < total - 1
    in
    viewNavSection
        { badge = badge
        , extra = extra
        , borderColor = borderColor
        , content = currentContent ++ pastContent
        , hasPrev = hasPrev
        , hasNext = hasNext
        }


playerColor : Maybe Replay.Players -> String -> String
playerColor players name =
    case players of
        Just p ->
            if name == p.red then
                "#2c5282"

            else if name == p.blue then
                "#c53030"

            else
                "#2d3748"

        Nothing ->
            "#2d3748"


sectionLines : Replay.Section -> List Replay.ReplayLine
sectionLines section =
    case section of
        Replay.SetupSection lines ->
            lines

        Replay.TurnSection _ lines ->
            lines

        Replay.CheckupSection lines ->
            lines

        Replay.ResultSection _ ->
            []


sectionNavInfo : Maybe Replay.Players -> Maybe Replay.Section -> ( Html Msg, List (Html Msg), String )
sectionNavInfo players maybeSection =
    case maybeSection of
        Nothing ->
            ( text "", [], "#71809640" )

        Just section ->
            case section of
                Replay.SetupSection _ ->
                    ( viewSectionBadge "#718096" "Setup", [], "#71809640" )

                Replay.TurnSection turn _ ->
                    let
                        badgeColor =
                            playerColor players turn.player
                    in
                    ( viewSectionBadge badgeColor ("Turn " ++ String.fromInt turn.number)
                    , [ span
                            [ style "font-weight" "600"
                            , style "color" "#4a5568"
                            , style "font-size" "0.95rem"
                            ]
                            [ text turn.player ]
                      ]
                    , badgeColor ++ "40"
                    )

                Replay.CheckupSection _ ->
                    ( viewSectionBadge "#b7791f" "Pokémon Checkup", [], "#b7791f40" )

                Replay.ResultSection _ ->
                    ( viewSectionBadge "#718096" "Result", [], "#71809640" )


viewResultContent : Maybe Replay.Players -> Replay.MatchResult -> Html Msg
viewResultContent players result =
    div []
        [ div
            [ style "font-size" "0.9rem"
            , style "color" "#4a5568"
            , style "padding" "0.2rem 0"
            , style "line-height" "1.5"
            ]
            [ text result.reason ]
        , div
            [ style "font-size" "0.95rem"
            , style "font-weight" "700"
            , style "color" (playerColor players result.winner)
            , style "padding" "0.2rem 0"
            ]
            [ text (result.winner ++ " wins.") ]
        ]


viewPastSectionGroups : ViewContext -> Int -> Dict String CardData -> Maybe Replay.Players -> Replay.Section -> List ( Action.ActionGroup, Action.ActionGroup ) -> List (Html Msg)
viewPastSectionGroups ctx sectionNumber cache players section groupsWithPre =
    let
        greyed children =
            div [ style "opacity" "0.4" ] children
    in
    case section of
        Replay.ResultSection result ->
            [ greyed [ viewResultContent players result ] ]

        _ ->
            groupsWithPre
                |> List.reverse
                |> List.indexedMap (\j ( group, enriched ) -> greyed (viewActionGroup ctx ( sectionNumber, List.length groupsWithPre - 1 - j ) players cache group enriched))


viewSectionDivider : Maybe Replay.Players -> Replay.Section -> Html Msg
viewSectionDivider players section =
    let
        ( label, color ) =
            case section of
                Replay.SetupSection _ ->
                    ( "Setup", "#718096" )

                Replay.TurnSection turn _ ->
                    ( "Turn " ++ String.fromInt turn.number ++ " · " ++ turn.player
                    , playerColor players turn.player
                    )

                Replay.CheckupSection _ ->
                    ( "Pokémon Checkup", "#b7791f" )

                Replay.ResultSection _ ->
                    ( "Result", "#718096" )
    in
    div
        [ style "display" "flex"
        , style "align-items" "center"
        , style "gap" "0.5rem"
        , style "margin" "0.75rem 0"
        , style "opacity" "0.45"
        ]
        [ div [ style "flex" "1", style "height" "1px", style "background" "#cbd5e0" ] []
        , span
            [ style "font-size" "0.7rem"
            , style "font-weight" "600"
            , style "color" color
            , style "white-space" "nowrap"
            , style "letter-spacing" "0.05em"
            , style "text-transform" "uppercase"
            ]
            [ text label ]
        , div [ style "flex" "1", style "height" "1px", style "background" "#cbd5e0" ] []
        ]


viewNavSection :
    { badge : Html Msg
    , extra : List (Html Msg)
    , borderColor : String
    , content : List (Html Msg)
    , hasPrev : Bool
    , hasNext : Bool
    }
    -> Html Msg
viewNavSection { badge, extra, borderColor, content, hasPrev, hasNext } =
    div
        [ style "display" "flex"
        , style "flex-direction" "column"
        , style "flex" "1"
        , style "min-height" "0"
        ]
        [ div
            [ style "display" "flex"
            , style "justify-content" "space-between"
            , style "align-items" "center"
            , style "margin-bottom" "0.5rem"
            , style "flex-shrink" "0"
            ]
            [ div
                [ style "display" "flex"
                , style "gap" "0.35rem"
                ]
                [ navArrow hasPrev FirstSection "«"
                , navArrow hasPrev PrevSection "‹"
                ]
            , div
                [ style "display" "flex"
                , style "align-items" "center"
                , style "gap" "0.6rem"
                ]
                (badge :: extra)
            , div
                [ style "display" "flex"
                , style "gap" "0.35rem"
                ]
                [ navArrow hasNext NextSection "›"
                , navArrow hasNext LastSection "»"
                ]
            ]
        , div
            [ id "action-content"
            , style "border-left" ("3px solid " ++ borderColor)
            , style "padding-left" "0.75rem"
            , style "overflow-y" "auto"
            , style "flex" "1"
            , style "min-height" "0"
            ]
            content
        ]


navArrow : Bool -> Msg -> String -> Html Msg
navArrow visible msg symbol =
    button
        [ onClick msg
        , style "visibility"
            (if visible then
                "visible"

             else
                "hidden"
            )
        , style "background" "none"
        , style "border" "none"
        , style "cursor" "pointer"
        , style "font-size" "1rem"
        , style "color" "#718096"
        , style "padding" "0"
        , style "line-height" "1"
        ]
        [ text symbol ]


viewActionGroup : ViewContext -> ( Int, Int ) -> Maybe Replay.Players -> Dict String CardData -> Action.ActionGroup -> Action.ActionGroup -> List (Html Msg)
viewActionGroup ctx position players cache group correctedGroup =
    viewActionGroupBody ctx position players cache group correctedGroup
        ++ (if ctx.debug && not (List.isEmpty correctedGroup.moves && List.all (\t -> t.label == "") correctedGroup.targets) then
                [ viewMovesDebug players correctedGroup.moves correctedGroup.targets ]

            else
                []
           )


{-| Debug view: the card movements Enrich worked out for a group. Moves it had
to guess (rather than read from the log) are marked orange. -}
viewMovesDebug : Maybe Replay.Players -> List Action.Move -> List Action.PokemonTarget -> Html Msg
viewMovesDebug players moves targets =
    let
        -- Same colours as the player's side of the board.
        hlColor name =
            case players of
                Just p ->
                    if name == p.red then
                        "#2c5282"

                    else
                        "#c53030"

                Nothing ->
                    "#ed8936"

        zoneName zone =
            case zone of
                Action.ZHand ->
                    "hand"

                Action.ZDeck ->
                    "deck"

                Action.ZDiscard ->
                    "discard"

                Action.ZPrizes ->
                    "prizes"

                Action.ZActive ->
                    "active"

                Action.ZBench ->
                    "bench"

                Action.ZBuried ->
                    "buried"

                Action.ZStadium ->
                    "stadium"

                Action.ZUnknown ->
                    "?"

        -- The id only helps tell apart Pokémon with the same name.
        targetName t =
            if t.copies > 1 then
                t.card.name ++ " #" ++ String.fromInt t.instance

            else
                t.card.name

        viewTarget t =
            div
                [ style "font-family" "monospace"
                , style "font-size" "0.7rem"
                , style "color" "#718096"
                , style "padding-left" "6px"
                , style "border-left" "3px solid #cbd5e0"
                , style "cursor" "pointer"
                , Html.Attributes.attribute "data-hl" (String.fromInt t.instance)
                , Html.Attributes.attribute "data-hl-color" (hlColor t.player)
                ]
                [ text (t.player ++ ": " ++ targetName t ++ " — " ++ t.label) ]

        viewMove m =
            div
                ([ style "font-family" "monospace"
                 , style "cursor"
                    (if m.target == Nothing then
                        "default"

                     else
                        "pointer"
                    )
                 , style "font-size" "0.7rem"
                 , style "color" "#718096"
                 , style "padding-left" "6px"
                 , style "border-left" "3px solid #cbd5e0"
                 ]
                    ++ (if m.inferred then
                            [ style "border-left-color" "#ed8936", style "background-color" "rgba(237, 137, 54, 0.1)" ]

                        else
                            []
                       )
                    ++ (case m.target of
                            Just t ->
                                [ Html.Attributes.attribute "data-hl" (String.fromInt t.instance)
                                , Html.Attributes.attribute "data-hl-color" (hlColor m.player)
                                ]

                            Nothing ->
                                []
                       )
                )
                [ text
                    (m.player
                        ++ ": "
                        ++ zoneName m.from
                        ++ " → "
                        ++ zoneName m.to
                        ++ " ×"
                        ++ String.fromInt m.count
                        ++ (if List.isEmpty m.cards then
                                ""

                            else
                                "  " ++ String.join ", " (List.map .name m.cards)
                           )
                        ++ (case m.target of
                                Just t ->
                                    "  → " ++ targetName t

                                Nothing ->
                                    ""
                           )
                    )
                ]
    in
    div [ style "margin" "0.15rem 0 0.3rem 0.5rem" ]
        (List.map viewMove moves ++ List.map viewTarget (List.filter (\t -> t.label /= "") targets))


{-| `group` is the raw group from the log, `correctedGroup` the enriched one (the
one to display); they differ only where Enrich corrected a line. -}
viewActionGroupBody : ViewContext -> ( Int, Int ) -> Maybe Replay.Players -> Dict String CardData -> Action.ActionGroup -> Action.ActionGroup -> List (Html Msg)
viewActionGroupBody ctx ( sectionNumber, groupNumber ) players cache group correctedGroup =
    let
        topHighlight =
            case group.action of
                Action.UsedAttack { attacker, move } ->
                    let
                        cleaned =
                            let
                                trimmed =
                                    String.trim move
                            in
                            if String.endsWith "." trimmed then
                                String.dropRight 1 trimmed

                            else
                                trimmed

                        cardId =
                            attacker.card.id

                        kind =
                            case Dict.get cardId cache of
                                Just cardData ->
                                    if List.any (\a -> a.name == cleaned) cardData.abilities then
                                        Just IsAbility

                                    else if List.any (\a -> a.name == cleaned) cardData.attacks then
                                        Just IsAttack

                                    else
                                        Nothing

                                Nothing ->
                                    Nothing
                    in
                    Just { phrase = cleaned, kind = kind, cardId = cardId }

                _ ->
                    Nothing

        -- Per-detail flag: True when correctGroupPlayers changed the raw text.
        wasDetailCorrected =
            List.map2 (\orig corr -> orig.raw /= corr.raw) group.details correctedGroup.details

        -- Hovering a log line highlights the Pokémon it concerns on the board.
        hoverOnly line html =
            case List.filter (\t -> t.line == line) correctedGroup.targets of
                [] ->
                    html

                first :: _ as ts ->
                    div
                        [ Html.Attributes.attribute "data-hl" (String.join "," (List.map (\t -> String.fromInt t.instance) ts))
                        , Html.Attributes.attribute "data-hl-color" (hlColorOf players first.player)
                        ]
                        [ html ]

        -- A line naming one of several same-name Pokémon gets a chooser under it,
        -- and a line that doesn't add up with our picture of the board says so.
        hoverLine line html =
            let
                notes =
                    List.map (viewChoice players sectionNumber groupNumber) (List.filter (\cp -> cp.line == line) correctedGroup.choicePoints)
                        ++ List.map viewProblem (List.filter (\p -> p.line == line) correctedGroup.problems)
            in
            if List.isEmpty notes then
                hoverOnly line html

            else
                div [] (hoverOnly line html :: notes)

        topLine content =
            hoverLine 0 (viewLine players topHighlight (Replay.TopLine content))

        viewDetailLines ( lineNo, wasCorrected, detail ) =
            let
                detailLine =
                    hoverLine lineNo (viewLine players Nothing (Replay.DetailLine detail.raw))

                wrappedLine =
                    if ctx.debug && wasCorrected then
                        div
                            [ style "background-color" "rgba(237, 137, 54, 0.15)"
                            , style "border-left" "3px solid #ed8936"
                            , style "padding-left" "4px"
                            , style "margin-left" "-4px"
                            ]
                            [ detailLine ]

                    else
                        detailLine
            in
            wrappedLine :: List.map (\bullet -> viewLine players Nothing (Replay.BulletLine bullet.raw)) detail.bullets

        indexedDetails =
            List.map3 (\a b c -> ( a, b, c )) (List.range 1 (List.length correctedGroup.details)) wasDetailCorrected correctedGroup.details

        normalDetails =
            List.concatMap viewDetailLines indexedDetails
    in
    case group.action of
        Action.UsedAttack { target, modifier } ->
            case target of
                Just { damage } ->
                    if modifier /= Nothing || (List.head correctedGroup.details |> Maybe.map (\d -> d.raw == "Damage breakdown:") |> Maybe.withDefault False) then
                        let
                            -- Split the raw line at "for X damage." to isolate the modifier sentence
                            forDamage =
                                " for " ++ String.fromInt damage ++ " damage."

                            prefixIdx =
                                String.indexes forDamage group.raw |> List.head

                            attackPrefixRaw =
                                case prefixIdx of
                                    Just i ->
                                        String.left i group.raw

                                    Nothing ->
                                        group.raw

                            breakdownLines =
                                correctedGroup.details
                                    |> List.filter (\d -> d.raw == "Damage breakdown:")
                                    |> List.concatMap (\detail -> detail.raw :: List.map .raw detail.bullets)

                            damageInfo =
                                { breakdownLines = breakdownLines }

                            nonBreakdownDetails =
                                List.concatMap viewDetailLines indexedDetails
                        in
                        hoverLine 0
                            (div
                                [ style "padding" "0.2rem 0"
                                , style "font-size" "0.9rem"
                                , style "color" "#2d3748"
                                , style "line-height" "1.5"
                                ]
                                (viewInlineText players topHighlight attackPrefixRaw
                                    ++ [ text " for "
                                       , viewDamageChip damage damageInfo
                                       ]
                                )
                            )
                            :: nonBreakdownDetails

                    else
                        topLine group.raw :: normalDetails

                Nothing ->
                    topLine group.raw :: normalDetails

        _ ->
            topLine group.raw :: normalDetails


{-| A line the log and our picture of the board disagree about. -}
viewProblem : Action.Problem -> Html Msg
viewProblem problem =
    div
        [ style "margin" "0.1rem 0 0.3rem 1.25rem"
        , style "padding" "0.25rem 0.5rem"
        , style "font-size" "0.75rem"
        , style "line-height" "1.4"
        , style "color" "#9b2c2c"
        , style "background" "#fff5f5"
        , style "border-left" "4px solid #e53e3e"
        , style "border-radius" "0 6px 6px 0"
        ]
        [ text ("⚠ " ++ problem.message) ]


{-| "Which Drakloak?" with one button per copy in play. The one in effect is
filled; while nobody has chosen it is Enrich's guess and says so. Hovering a
button shows that Pokémon on the board. Clicking the chosen one takes the
choice back. -}
viewChoice : Maybe Replay.Players -> Int -> Int -> Action.ChoicePoint -> Html Msg
viewChoice players sectionNumber groupNumber cp =
    let
        color =
            hlColorOf players cp.player

        key =
            choiceKey sectionNumber groupNumber cp.line cp.role

        button c =
            let
                isChosen =
                    c.instance == cp.chosen

                label =
                    c.slot
                        ++ (if isChosen && not cp.decided then
                                " (guess)"

                            else
                                ""
                           )
            in
            Html.button
                [ onClick (ChoiceMade key c.instance)
                , Html.Attributes.attribute "data-hl" (String.fromInt c.instance)
                , Html.Attributes.attribute "data-hl-color" color
                , style "cursor" "pointer"
                , style "font-size" "0.72rem"
                , style "padding" "0.1rem 0.5rem"
                , style "border-radius" "999px"
                , style "border" ("1.5px solid " ++ color)
                , style "background"
                    (if isChosen then
                        color

                     else
                        "transparent"
                    )
                , style "color"
                    (if isChosen then
                        "white"

                     else
                        color
                    )
                , style "font-weight"
                    (if isChosen && cp.decided then
                        "700"

                     else
                        "500"
                    )
                ]
                [ text label ]
    in
    div
        ([ style "display" "flex"
         , style "flex-wrap" "wrap"
         , style "align-items" "center"
         , style "gap" "0.3rem"
         , style "margin" "0.1rem 0 0.3rem 1.25rem"
         ]
            ++ (if cp.decided then
                    [ style "padding" "0.1rem 0" ]

                else
                    -- Still a guess: stand out so it isn't missed.
                    [ style "padding" "0.3rem 0.5rem"
                    , style "background" "#fffaf0"
                    , style "border-left" "4px solid #ed8936"
                    , style "border-radius" "0 6px 6px 0"
                    , style "box-shadow" "0 0 0 1px rgba(237, 137, 54, 0.35)"
                    ]
               )
        )
        (span
            (if cp.decided then
                [ style "font-size" "0.72rem", style "color" "#718096" ]

             else
                [ style "font-size" "0.78rem", style "font-weight" "700", style "color" "#c05621" ]
            )
            [ text
                (if cp.decided then
                    "✓ " ++ cp.label

                 else
                    "⚠ " ++ cp.label ++ " (guessing, please choose)"
                )
            ]
            :: List.map button cp.candidates
        )


viewDamageChip : Int -> DamageInfo -> Html Msg
viewDamageChip damage info =
    span
        [ onClick (DamageClicked info)
        , style "cursor" "pointer"
        , style "font-size" "0.8em"
        , style "font-weight" "600"
        , style "background" "#fed7d7"
        , style "color" "#9b2c2c"
        , style "padding" "0.1em 0.45em"
        , style "border-radius" "999px"
        , style "white-space" "nowrap"
        ]
        [ text (String.fromInt damage ++ " damage") ]


viewSectionBadge : String -> String -> Html Msg
viewSectionBadge color label =
    span
        [ style "background" color
        , style "color" "white"
        , style "font-size" "0.7rem"
        , style "font-weight" "700"
        , style "letter-spacing" "0.08em"
        , style "text-transform" "uppercase"
        , style "padding" "0.2rem 0.55rem"
        , style "border-radius" "4px"
        ]
        [ text label ]


viewLine : Maybe Replay.Players -> Maybe MoveHighlight -> Replay.ReplayLine -> Html Msg
viewLine players highlight line =
    case line of
        Replay.TopLine content ->
            div
                [ style "padding" "0.2rem 0"
                , style "font-size" "0.9rem"
                , style "color" "#2d3748"
                , style "line-height" "1.5"
                ]
                (viewInlineText players highlight content)

        Replay.DetailLine content ->
            div
                [ style "padding" "0.15rem 0 0.15rem 1.25rem"
                , style "font-size" "0.875rem"
                , style "color" "#4a5568"
                , style "line-height" "1.5"
                ]
                (viewInlineText players highlight content)

        Replay.BulletLine content ->
            div
                [ style "padding" "0.1rem 0 0.1rem 2.5rem"
                , style "font-size" "0.85rem"
                , style "color" "#718096"
                , style "line-height" "1.4"
                ]
                (viewInlineText players highlight content)



-- INLINE CARD REFERENCE PARSING


type TextSegment
    = PlainText String
    | CardRef String String (Maybe String) -- id, name, optional player color
    | PlayerRef String String -- player name, css color
    | MoveRef String (Maybe MoveKind) String -- name, kind, cardId


viewInlineText : Maybe Replay.Players -> Maybe MoveHighlight -> String -> List (Html Msg)
viewInlineText players highlight str =
    segmentText players str
        |> applyHighlights highlight
        |> List.map viewSegment


viewSegment : TextSegment -> Html Msg
viewSegment seg =
    case seg of
        PlainText str ->
            text str

        CardRef id name maybeColor ->
            span
                [ onClick (CardClicked id name)
                , style "font-size" "0.8em"
                , style "font-weight" "600"
                , style "background" (Maybe.withDefault "#e2e8f0" maybeColor)
                , style "color"
                    (if maybeColor == Nothing then
                        "#4a5568"

                     else
                        "white"
                    )
                , style "padding" "0.1em 0.45em"
                , style "border-radius" "999px"
                , style "white-space" "nowrap"
                , style "cursor" "pointer"
                ]
                [ text
                    (if String.isEmpty name then
                        id

                     else
                        name
                    )
                ]

        MoveRef name kind cardId ->
            span
                [ onClick (MoveClicked cardId name)
                , style "cursor" "pointer"
                , style "font-size" "0.8em"
                , style "font-weight" "600"
                , style "padding" "0.1em 0.45em"
                , style "border-radius" "999px"
                , style "white-space" "nowrap"
                , case kind of
                    Just IsAbility ->
                        style "background" "#9f7aea"

                    Just IsAttack ->
                        style "background" "#ed8936"

                    Nothing ->
                        style "background" "#e2e8f0"
                , case kind of
                    Nothing ->
                        style "color" "#4a5568"

                    _ ->
                        style "color" "white"
                ]
                [ text name ]

        PlayerRef name color ->
            span
                [ style "background" color
                , style "color" "white"
                , style "font-size" "0.78em"
                , style "font-weight" "700"
                , style "padding" "0.1em 0.45em"
                , style "border-radius" "999px"
                , style "white-space" "nowrap"
                , style "vertical-align" "middle"
                ]
                [ text name ]


{-| Shared chrome for the discard / prize modals: dimmed backdrop (click to
close) plus a white panel with a title and scrollable body. -}
viewPileModalShell : String -> Html Msg -> Html Msg
viewPileModalShell title body =
    div
        [ style "position" "fixed"
        , style "inset" "0"
        , style "z-index" "1000"
        , style "display" "flex"
        , style "align-items" "center"
        , style "justify-content" "center"
        ]
        [ div
            [ onClick CloseCard
            , style "position" "absolute"
            , style "inset" "0"
            , style "background" "rgba(0,0,0,0.6)"
            , style "cursor" "pointer"
            ]
            []
        , div
            [ style "position" "relative"
            , style "background" "white"
            , style "border-radius" "8px"
            , style "padding" "1rem 1.25rem"
            , style "width" "min(90vw, 760px)"
            , style "max-height" "80vh"
            , style "display" "flex"
            , style "flex-direction" "column"
            , style "box-shadow" "0 8px 32px rgba(0,0,0,0.5)"
            ]
            [ div
                [ style "font-weight" "700"
                , style "color" "#2d3748"
                , style "margin-bottom" "0.75rem"
                , style "flex-shrink" "0"
                ]
                [ text title ]
            , body
            ]
        ]


{-| One of the six prize positions, laid out as 2 columns x 3 rows (row-major,
indices 0..5). SlotTaken k holds the k-th prize taken. -}
type PrizeSlot
    = SlotTaken Int
    | SlotUnknown
    | SlotEmpty


{-| Positions are taken from the bottom row first, left to right. -}
prizeTakeOrder : List Int
prizeTakeOrder =
    [ 4, 5, 2, 3, 0, 1 ]


prizeSlots : Int -> Int -> List PrizeSlot
prizeSlots takenCount remaining =
    let
        takeIndex position =
            prizeTakeOrder
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, p ) -> p == position)
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault 0
    in
    List.map
        (\position ->
            let
                k =
                    takeIndex position
            in
            if k < takenCount then
                SlotTaken k

            else if k < takenCount + remaining then
                SlotUnknown

            else
                SlotEmpty
        )
        (List.range 0 5)


{-| A player's prize cards as a 2-column, 3-row grid. Prizes are taken from the
bottom row first. A taken prize is face up when its identity is known (the
recorder's own), an empty slot when it isn't (the opponent's); prizes still to
be taken are face down. -}
viewPrizesModal : Dict String CardData -> String -> List (Maybe Action.CardRef) -> Int -> Html Msg
viewPrizesModal cache playerName taken remaining =
    let
        tileW =
            "110px"

        tileH =
            "154px"

        emptySlot =
            div
                [ style "width" tileW
                , style "height" tileH
                , style "border-radius" "5px"
                , style "box-sizing" "border-box"
                , style "border" "2px dashed #cbd5e0"
                ]
                []

        viewTaken card =
            div
                [ style "width" tileW
                , style "height" tileH
                , style "cursor" "pointer"
                , onClick (PileCardClicked card.id card.name)
                ]
                [ case cachedThumbUrl 240 cache card of
                    Just u ->
                        pictureOverPlaceholder
                            [ style "width" "100%", style "height" "100%", style "border-radius" "5px" ]
                            card.name
                            u
                            "center"

                    Nothing ->
                        viewNoImageCard
                            [ style "width" "100%", style "height" "100%", style "border-radius" "5px", style "box-sizing" "border-box" ]
                            card.name
                ]

        viewSlot slot =
            case slot of
                SlotTaken k ->
                    case List.drop k taken |> List.head |> Maybe.andThen identity of
                        Just card ->
                            viewTaken card

                        Nothing ->
                            emptySlot

                SlotUnknown ->
                    viewUnknownCardBack tileW tileH False 1

                SlotEmpty ->
                    emptySlot
    in
    viewPileModalShell
        (playerName
            ++ "'s prize cards"
            ++ (if List.isEmpty taken && remaining == 0 then
                    ""

                else
                    " (" ++ String.fromInt remaining ++ " left)"
               )
        )
        (if List.isEmpty taken && remaining == 0 then
            div [ style "color" "#718096", style "font-size" "0.9rem" ] [ text "No prize cards laid out yet." ]

         else
            div
                [ style "display" "grid"
                , style "grid-template-columns" ("repeat(2, " ++ tileW ++ ")")
                , style "gap" "14px"
                , style "justify-content" "center"
                , style "overflow-y" "auto"
                , style "padding" "8px"
                ]
                (List.map viewSlot (prizeSlots (List.length taken) remaining))
        )


{-| Which discard-pile section a card belongs in: 0 Pokémon, 1 Trainer, 2 Energy.
Uses the cached API category; for a card that isn't cached yet it falls back to
the name (Energy) and otherwise assumes Pokémon. -}
discardKind : Dict String CardData -> Action.CardRef -> Int
discardKind cache card =
    kindOfCategory (Dict.get card.id cache |> Maybe.andThen .category) card


{-| The same from a card's category, when it is known. -}
kindOfCategory : Maybe String -> Action.CardRef -> Int
kindOfCategory maybeCategory card =
    let
        byName =
            if String.contains "energy" (String.toLower card.name) then
                2

            else
                0
    in
    case maybeCategory of
        Just category ->
            case String.toLower category of
                "pokemon" ->
                    0

                "trainer" ->
                    1

                "energy" ->
                    2

                _ ->
                    byName

        Nothing ->
            byName


{-| Group cards by a key, keeping first-appearance order. -}
groupCardsBy : (Action.CardRef -> String) -> List Action.CardRef -> List ( Action.CardRef, Int )
groupCardsBy key cards =
    List.foldl
        (\card acc ->
            if List.any (\( c, _ ) -> key c == key card) acc then
                List.map
                    (\( c, n ) ->
                        if key c == key card then
                            ( c, n + 1 )

                        else
                            ( c, n )
                    )
                    acc

            else
                acc ++ [ ( card, 1 ) ]
        )
        []
        cards


{-| Group a discard pile: by card id, except Basic Energies, which are the same
card whatever their id. -}
groupDiscard : List Action.CardRef -> List ( Action.CardRef, Int )
groupDiscard =
    groupCardsBy
        (\c ->
            if basicEnergyImageUrl c.name /= Nothing then
                c.name

            else
                c.id
        )


viewDiscardModal : Dict String CardData -> String -> List Action.CardRef -> Html Msg
viewDiscardModal cache playerName cards =
    viewPileModalShell
        (playerName ++ "'s discard pile (" ++ String.fromInt (List.length cards) ++ ")")
        (viewCardSections cache "No cards in the discard pile." cards)


{-| A card back as a tile of the pile modals, with the count in the corner like the other tiles. -}
viewHiddenCardsTile : Int -> Html Msg
viewHiddenCardsTile count =
    div
        [ style "position" "relative"
        , style "width" "96px"
        , style "height" "134px"
        , style "flex-shrink" "0"
        ]
        [ viewUnknownCardBack "100%" "100%" False 1
        , div
            [ style "position" "absolute"
            , style "top" "-6px"
            , style "right" "-6px"
            , style "min-width" "24px"
            , style "height" "24px"
            , style "padding" "0 4px"
            , style "box-sizing" "border-box"
            , style "border-radius" "12px"
            , style "background" "#1a202c"
            , style "color" "white"
            , style "border" "1.5px solid rgba(255,255,255,0.85)"
            , style "box-shadow" "0 1px 3px rgba(0,0,0,0.35)"
            , style "font-size" "0.75rem"
            , style "font-weight" "700"
            , style "display" "flex"
            , style "align-items" "center"
            , style "justify-content" "center"
            , style "pointer-events" "none"
            ]
            [ text (String.fromInt count) ]
        ]


{-| Cards as tiles in Pokémon / Trainer / Energy sections, equal cards stacked with a count. -}
viewCardSections : Dict String CardData -> String -> List Action.CardRef -> Html Msg
viewCardSections cache emptyText cards =
    viewCardsWith False 0 cache emptyText cards


{-| The same without sections: one grid, Pokémon then Trainers then Energy, cards the replay never showed last. -}
viewCardGrid : Dict String CardData -> Int -> List Action.CardRef -> Html Msg
viewCardGrid cache hidden cards =
    viewCardsWith True hidden cache "" cards


viewCardsWith : Bool -> Int -> Dict String CardData -> String -> List Action.CardRef -> Html Msg
viewCardsWith flat hidden cache emptyText cards =
    let
        tileW =
            "96px"

        tileH =
            "134px"

        viewTile ( card, count ) =
            let
                tileStyles =
                    [ style "width" "100%"
                    , style "height" "100%"
                    , style "border-radius" "5px"
                    , style "box-sizing" "border-box"
                    ]
            in
            div
                [ style "position" "relative"
                , style "width" tileW
                , style "height" tileH
                , style "flex-shrink" "0"
                , style "cursor" "pointer"
                , onClick (PileCardClicked card.id card.name)
                ]
                ([ case cachedThumbUrl 240 cache card of
                    Just u ->
                        pictureOverPlaceholder tileStyles card.name u "center"

                    Nothing ->
                        viewNoImageCard tileStyles card.name
                 ]
                    ++ (if count > 1 then
                            [ div
                                [ style "position" "absolute"
                                , style "top" "-6px"
                                , style "right" "-6px"
                                , style "min-width" "24px"
                                , style "height" "24px"
                                , style "padding" "0 4px"
                                , style "box-sizing" "border-box"
                                , style "border-radius" "12px"
                                , style "background" "#1a202c"
                                , style "color" "white"
                                , style "border" "1.5px solid rgba(255,255,255,0.85)"
                                , style "box-shadow" "0 1px 3px rgba(0,0,0,0.35)"
                                , style "font-size" "0.75rem"
                                , style "font-weight" "700"
                                , style "display" "flex"
                                , style "align-items" "center"
                                , style "justify-content" "center"
                                , style "pointer-events" "none"
                                ]
                                [ text (String.fromInt count) ]
                            ]

                        else
                            []
                       )
                )

        grouped =
            groupDiscard cards

        viewSection ( title, kind ) =
            case List.filter (\( c, _ ) -> discardKind cache c == kind) grouped of
                [] ->
                    Nothing

                entries ->
                    Just
                        (div []
                            [ div
                                [ style "font-size" "0.7rem"
                                , style "font-weight" "700"
                                , style "letter-spacing" "0.05em"
                                , style "text-transform" "uppercase"
                                , style "color" "#718096"
                                , style "margin-bottom" "0.5rem"
                                ]
                                [ text (title ++ " (" ++ String.fromInt (List.sum (List.map Tuple.second entries)) ++ ")") ]
                            , div
                                [ style "display" "flex"
                                , style "flex-wrap" "wrap"
                                , style "gap" "14px"
                                ]
                                (List.map viewTile entries)
                            ]
                        )
    in
    if List.isEmpty cards then
        div [ style "color" "#718096", style "font-size" "0.9rem" ] [ text emptyText ]

    else if flat then
        let
            -- A card with no id was never shown by the replay: it has no picture, so it goes last.
            ordered =
                List.sortBy (\( c, _ ) -> ( if String.startsWith "?" c.id then 1 else 0, discardKind cache c )) grouped
        in
        div
            [ style "display" "flex"
            , style "flex-wrap" "wrap"
            , style "gap" "14px"
            , style "padding" "8px 8px 4px 4px"
            ]
            (List.map viewTile ordered
                ++ (if hidden > 0 then
                        [ viewHiddenCardsTile hidden ]

                    else
                        []
                   )
            )

    else
        div
            [ style "display" "flex"
            , style "flex-direction" "column"
            , style "gap" "1rem"
            , style "padding" "8px 8px 4px 4px"
            ]
            (List.filterMap viewSection
                [ ( "Pokémon", 0 ), ( "Trainer", 1 ), ( "Energy", 2 ) ]
            )


-- DECK KNOWLEDGE


{-| What the log shows a player to be in their deck, and what is left unknown. -}
type alias DeckKnowledge =
    { -- Cards seen earlier and no longer visible: shuffled back, so in the deck (never Prized).
      known : List ( Action.CardRef, Int )
    , -- Copies visible now, by card name key.
      visibleNow : Dict String Int
    , -- A card the player has seen at some point so far, by card name key (for its picture).
      refs : Dict String Action.CardRef
    , deckCount : Int
    , prizes : Int
    }


{-| Every card the player can see: in play, attached, under Pokémon, known hand, discard, their Stadium. -}
visibleCards : Replay.Players -> Known -> String -> List Action.CardRef
visibleCards players known player =
    let
        isRed =
            player == players.red

        hand =
            if isRed then
                known.hand.red

            else
                known.hand.blue

        discard =
            if isRed then
                known.discard.red

            else
                known.discard.blue

        pokemon slot =
            slot.card :: preEvolutions known.instances slot.instance ++ lookupAttachments known.attachments slot.instance

        inPlay =
            (activeSlot known.instances player |> Maybe.map List.singleton |> Maybe.withDefault [])
                ++ benchSlots known.instances player

        stadium =
            case known.stadiumCard of
                Just st ->
                    if st.player == player then
                        st.card :: st.others

                    else
                        []

                Nothing ->
                    []
    in
    List.concatMap pokemon inPlay ++ List.filterMap identity hand ++ discard ++ stadium


{-| The cards known to be in the player's deck at a position: for each card, the most copies ever visible at one
step, minus the copies visible now (the rest went back by a shuffle). -}
deckKnowledgeAt : Replay.Players -> Dict String Int -> Replay.Replay -> Int -> Int -> String -> DeckKnowledge
deckKnowledgeAt players choices replay sectionIndex groupIndex player =
    let
        countsOf cards =
            List.foldl
                (\c -> Dict.update (Odds.nameKey c.name) (\m -> Just ( c, 1 + (Maybe.map Tuple.second m |> Maybe.withDefault 0) )))
                Dict.empty
                cards

        ( finalKnown, ever ) =
            collectAllGroups replay sectionIndex groupIndex
                |> withNext
                |> List.foldl
                    (\( entry, following ) ( before, best ) ->
                        let
                            ( _, nextKnown ) =
                                enrichStepAhead (Maybe.map .raw following) players entry.isSetup (groupChoicesFor choices entry.section entry.group) before entry.raw

                            seen =
                                countsOf (visibleCards players nextKnown player)
                        in
                        ( nextKnown
                        , Dict.merge Dict.insert (\_ a b -> Dict.insert (Odds.nameKey (Tuple.first a).name) (if Tuple.second a >= Tuple.second b then a else b)) Dict.insert seen best Dict.empty
                        )
                    )
                    ( emptyKnown, Dict.empty )

        now =
            countsOf (visibleCards players finalKnown player)

        visibleNow =
            Dict.map (\_ ( _, n ) -> n) now

        known =
            ever
                |> Dict.toList
                |> List.filterMap
                    (\( key, ( card, most ) ) ->
                        let
                            back =
                                most - Maybe.withDefault 0 (Dict.get key visibleNow)
                        in
                        if back > 0 then
                            Just ( card, back )

                        else
                            Nothing
                    )

        isRed =
            player == players.red
    in
    { known = known
    , visibleNow = visibleNow
    , refs = Dict.map (\_ ( card, _ ) -> card) ever
    , deckCount =
        if isRed then
            finalKnown.piles.deckRed

        else
            finalKnown.piles.deckBlue
    , prizes = prizesRemaining players finalKnown.piles player
    }


withoutLeadingZeros : String -> String
withoutLeadingZeros number =
    case String.uncons number of
        Just ( '0', rest ) ->
            if rest == "" then
                number

            else
                withoutLeadingZeros rest

        _ ->
            number


{-| The card of a decklist line that names a print ("MEG 992" is "meg_992"), with the line's count. -}
deckLineRefs : String -> List ( Action.CardRef, Int )
deckLineRefs decklist =
    Odds.decklistLines decklist
        |> List.filterMap
            (\line ->
                line.print
                    |> Maybe.map (\( set, number ) -> ( { id = String.toLower set ++ "_" ++ withoutLeadingZeros number, name = line.name }, line.count ))
            )


{-| Ask the card API for the decklist's cards that are not in the cache yet. -}
fetchDeckCards : Dict String CardData -> String -> Cmd Msg
fetchDeckCards cache decklist =
    deckLineRefs decklist
        |> List.map Tuple.first
        |> List.filter (\ref -> not (Dict.member ref.id cache))
        |> fetchCards


viewDeckModal : Dict String CardData -> DeckTab -> String -> String -> DeckKnowledge -> Html Msg
viewDeckModal cache tab playerName decklist knowledge =
    let

        knownCount =
            List.sum (List.map Tuple.second knowledge.known)

        knownByKey =
            knowledge.known
                |> List.map (\( c, n ) -> ( Odds.nameKey c.name, n ))
                |> Dict.fromList

        deck =
            Odds.parseDecklist decklist

        listed =
            not (List.isEmpty deck.cards)

        -- Per decklist card: copies neither visible now nor known to be in the deck (in the deck or the Prizes).
        unknownRows =
            deck.cards
                |> List.filterMap
                    (\c ->
                        let
                            key =
                                Odds.nameKey c.name

                            left =
                                c.count - Maybe.withDefault 0 (Dict.get key knowledge.visibleNow) - Maybe.withDefault 0 (Dict.get key knownByKey)
                        in
                        if left > 0 then
                            Just ( c.name, left )

                        else
                            Nothing
                    )

        unknownTotal =
            knowledge.deckCount + knowledge.prizes - knownCount

        prints =
            deckLineRefs decklist
                |> List.map (\( ref, _ ) -> ( Odds.nameKey ref.name, ref ))
                |> Dict.fromList

        -- A card the replay showed, else the print the decklist names, else only its name.
        refFor name =
            case Dict.get (Odds.nameKey name) knowledge.refs of
                Just card ->
                    card

                Nothing ->
                    Dict.get (Odds.nameKey name) prints |> Maybe.withDefault { id = "?" ++ name, name = name }

        seenUnknown =
            unknownRows
                |> List.concatMap (\( name, n ) -> List.repeat n (refFor name))

        -- The decklist as written: each line is the print it names, else the card the replay showed, else only a name.
        deckCards =
            Odds.decklistLines decklist
                |> List.concatMap
                    (\line ->
                        List.repeat line.count
                            (case line.print of
                                Just ( set, number ) ->
                                    { id = String.toLower set ++ "_" ++ withoutLeadingZeros number, name = line.name }

                                Nothing ->
                                    refFor line.name
                            )
                    )

        tabButton which label =
            button
                [ onClick (DeckTabChosen which)
                , style "padding" "0.3rem 0.8rem"
                , style "border-radius" "6px"
                , style "border" "1px solid #cbd5e0"
                , style "cursor" "pointer"
                , style "font-weight" "600"
                , style "background"
                    (if which == tab then
                        "#1e40af"

                     else
                        "white"
                    )
                , style "color"
                    (if which == tab then
                        "white"

                     else
                        "#2d3748"
                    )
                ]
                [ text label ]

        heading txt =
            div
                [ style "font-size" "0.7rem"
                , style "font-weight" "700"
                , style "letter-spacing" "0.05em"
                , style "text-transform" "uppercase"
                , style "color" "#718096"
                , style "margin" "0.25rem 0 0.5rem 0"
                ]
                [ text txt ]
    in
    viewPileModalShell
        (playerName ++ "'s deck (" ++ String.fromInt knowledge.deckCount ++ ")")
        (div
            [ style "display" "flex"
            , style "flex-direction" "column"
            , style "gap" "0.75rem"
            , style "overflow-y" "auto"
            ]
            ([ div [ style "font-size" "0.85rem", style "color" "#4a5568" ]
                [ text
                    (String.fromInt knowledge.deckCount
                        ++ " cards in the deck, "
                        ++ String.fromInt knowledge.prizes
                        ++ " Prize cards left."
                    )
                ]
            , div [ style "display" "flex", style "gap" "0.5rem" ]
                [ tabButton KnownTab ("Known (" ++ String.fromInt knownCount ++ ")")
                , tabButton UnknownTab ("Unknown (" ++ String.fromInt unknownTotal ++ ")")
                , tabButton DecklistTab
                    (if listed then
                        "Decklist (" ++ String.fromInt deck.total ++ ")"

                     else
                        "Decklist"
                    )
                ]
             ]
                ++ (case tab of
                        KnownTab ->
                            [ heading ("Known to be in the deck (" ++ String.fromInt knownCount ++ ")")
                            , viewCardSections cache "None: no card seen earlier has been shuffled back." (List.concatMap (\( c, n ) -> List.repeat n c) knowledge.known)

                            ]

                        UnknownTab ->
                            [ heading ("Unknown: in the deck or the Prizes (" ++ String.fromInt unknownTotal ++ ")")
                            , if listed then
                                viewCardSections cache "Every card of the decklist is accounted for." seenUnknown

                              else
                                div [ style "display" "flex", style "align-items" "center", style "gap" "1rem", style "padding" "8px 8px 4px 4px" ]
                                    [ viewHiddenCardsTile unknownTotal
                                    , div [ style "color" "#718096", style "font-size" "0.9rem" ]
                                        [ text "Add the decklist in the Decklist tab to see which cards these are." ]
                                    ]
                            ]

                        DecklistTab ->
                            [ heading "Decklist (saved in this browser for this player)"
                            , Html.textarea
                                [ value decklist
                                , onInput (DecklistChanged playerName)
                                , placeholder "4 Mega Kangaskhan ex\n10 Basic Fire Energy\n..."
                                , style "width" "100%"
                                , style "min-height" "8rem"
                                , style "box-sizing" "border-box"
                                , style "font-family" "monospace"
                                , style "font-size" "0.8rem"
                                ]
                                []

                            , if listed then
                                viewCardGrid cache (60 - List.length deckCards) deckCards

                              else
                                text ""
                            ]
                   )
            )
        )


{-| A Pokémon with everything attached to or under it: the selected card large,
the whole stack as a strip of thumbnails to pick from (or step with the arrow
keys): energies, tools, then the Pokémon in evolution order, itself last. -}
viewStackGallery : Dict String CardData -> List ( Action.CardRef, Int ) -> Int -> Html Msg
viewStackGallery cache cards index =
    let
        selected =
            cards |> List.drop index |> List.head |> Maybe.map Tuple.first

        label i card =
            -- The Pokémon itself is the last card of the stack.
            if i == List.length cards - 1 then
                "Pokémon"

            else
                case discardKind cache card of
                    0 ->
                        "Evolves from"

                    2 ->
                        "Energy"

                    _ ->
                        "Tool"

        bigImage =
            case selected of
                Just card ->
                    viewBigCard cache "62vh" card

                Nothing ->
                    text ""

        countBadge count =
            if count > 1 then
                [ div
                    [ style "position" "absolute"
                    , style "top" "-6px"
                    , style "right" "-6px"
                    , style "min-width" "24px"
                    , style "height" "24px"
                    , style "padding" "0 4px"
                    , style "box-sizing" "border-box"
                    , style "border-radius" "12px"
                    , style "background" "#1a202c"
                    , style "color" "white"
                    , style "border" "1.5px solid rgba(255,255,255,0.85)"
                    , style "box-shadow" "0 1px 3px rgba(0,0,0,0.35)"
                    , style "font-size" "0.75rem"
                    , style "font-weight" "700"
                    , style "display" "flex"
                    , style "align-items" "center"
                    , style "justify-content" "center"
                    , style "pointer-events" "none"
                    ]
                    [ text (String.fromInt count) ]
                ]

            else
                []

        thumb i ( card, count ) =
            let
                isSelected =
                    i == index
            in
            div
                [ stopClick (StackSelected i)
                , style "flex-shrink" "0"
                , style "display" "flex"
                , style "flex-direction" "column"
                , style "align-items" "center"
                , style "gap" "0.2rem"
                , style "cursor" "pointer"
                ]
                [ div
                    [ style "position" "relative"
                    , style "width" "78px"
                    , style "height" "109px"
                    , style "border-radius" "5px"
                    , style "box-sizing" "border-box"
                    , style "background-color" "#2d3748"
                    , style "background-size" "cover"
                    , style "background-position" "center"
                    , style "border"
                        (if isSelected then
                            "3px solid #f6ad55"

                         else
                            "3px solid transparent"
                        )
                    , style "opacity"
                        (if isSelected then
                            "1"

                         else
                            "0.7"
                        )
                    , style "background-image"
                        (case cachedThumbUrl 240 cache card of
                            Just url ->
                                "url('" ++ url ++ "')"

                            Nothing ->
                                "none"
                        )
                    ]
                    (countBadge count)
                , div
                    [ style "font-size" "0.65rem"
                    , style "color"
                        (if isSelected then
                            "#fbd38d"

                         else
                            "#cbd5e0"
                        )
                    , style "max-width" "80px"
                    , style "text-align" "center"
                    , style "line-height" "1.2"
                    ]
                    [ text (label i card) ]
                ]
    in
    div
        [ style "display" "flex"
        , style "flex-direction" "column"
        , style "align-items" "center"
        , style "gap" "0.9rem"
        , style "max-width" "95vw"
        ]
        [ bigImage
        , if List.length cards > 1 then
            div
                [ style "display" "flex"
                , style "gap" "0.6rem"
                , style "overflow-x" "auto"
                , style "max-width" "95vw"
                , style "padding" "0.2rem 0.5rem"
                ]
                (List.indexedMap thumb cards)

          else
            text ""
        ]


{-| A click that does not reach the modal backdrop (which would close it). -}
stopClick : msg -> Html.Attribute msg
stopClick msg =
    Html.Events.stopPropagationOn "click" (Decode.succeed ( msg, True ))


viewCardPopup : Dict String CardData -> CardPopup -> Html Msg
viewCardPopup cache popup =
    div
        [ onClick CloseCard
        , style "position" "fixed"
        , style "inset" "0"
        , style "background" "rgba(0,0,0,0.6)"
        , style "display" "flex"
        , style "align-items" "center"
        , style "justify-content" "center"
        , style "z-index" "1000"
        , style "cursor" "pointer"
        ]
        [ case popup of
            FetchingCard _ fallbackName ->
                div
                    [ style "color" "white"
                    , style "font-style" "italic"
                    , style "font-size" "1rem"
                    ]
                    [ text (fallbackName ++ "…") ]

            FetchingMove _ moveName ->
                div
                    [ style "color" "white"
                    , style "font-style" "italic"
                    , style "font-size" "1rem"
                    ]
                    [ text (moveName ++ "…") ]

            CardNotFound id ->
                div
                    [ style "background" "white"
                    , style "border-radius" "8px"
                    , style "padding" "1.5rem 2rem"
                    , style "color" "#4a5568"
                    , style "font-size" "0.95rem"
                    ]
                    [ text ("Card not found: " ++ id) ]

            ShowingCard _ cardData ->
                viewCardDetail cardData

            ShowingMove cardData moveName ->
                viewMoveDetail cardData moveName

            ShowingDamageInfo info ->
                viewDamageDetail info

            -- Rendered by viewDiscardModal instead (needs the discard contents).
            ShowingPile _ _ _ ->
                text ""

            -- Rendered by viewBoardImage instead (needs the whole replay).
            ShowingBoardImage ->
                text ""

            ShowingStack cards index ->
                viewStackGallery cache cards index

            ShowingHalves cards ->
                div
                    [ style "display" "flex"
                    , style "flex-wrap" "wrap"
                    , style "gap" "1.2rem"
                    , style "align-items" "center"
                    , style "justify-content" "center"
                    ]
                    [ div [ style "display" "flex", style "gap" "0" ]
                        (List.map
                            (\card ->
                                case cachedImageUrl cache card of
                                    Just u ->
                                        img
                                            [ src u
                                            , class "reveal"
                                            , style "max-height" "80vh"
                                            , style "max-width" "45vw"
                                            , style "display" "block"
                                            , style "box-shadow" "0 8px 32px rgba(0,0,0,0.5)"
                                            ]
                                            []

                                    Nothing ->
                                        text ""
                            )
                            cards
                        )
                    , case cards |> List.head |> Maybe.andThen (cachedCardData cache) of
                        Just data ->
                            viewCardInfo "80vh" data

                        Nothing ->
                            text ""
                    ]
        ]


viewMoveDetail : CardData -> String -> Html Msg
viewMoveDetail cardData moveName =
    let
        maybeAbility =
            List.head (List.filter (\a -> a.name == moveName) cardData.abilities)

        maybeAttack =
            List.head (List.filter (\a -> a.name == moveName) cardData.attacks)
    in
    div
        [ style "background" "white"
        , style "border-radius" "12px"
        , style "padding" "1.5rem 2rem"
        , style "max-width" "380px"
        , style "width" "90vw"
        , style "cursor" "default"
        , style "box-shadow" "0 8px 32px rgba(0,0,0,0.4)"
        ]
        [ case maybeAbility of
            Just ability ->
                viewAbilityDetail ability

            Nothing ->
                case maybeAttack of
                    Just attack ->
                        viewAttackDetail attack

                    Nothing ->
                        div [ style "font-size" "1rem", style "color" "#2d3748" ]
                            [ text moveName ]
        ]


viewAbilityDetail : CardAbility -> Html Msg
viewAbilityDetail ability =
    div []
        [ div
            [ style "display" "flex"
            , style "align-items" "center"
            , style "gap" "0.5rem"
            , style "margin-bottom" "0.75rem"
            ]
            [ span
                [ style "background" "#9f7aea"
                , style "color" "white"
                , style "font-size" "0.7rem"
                , style "font-weight" "700"
                , style "letter-spacing" "0.06em"
                , style "text-transform" "uppercase"
                , style "padding" "0.2rem 0.5rem"
                , style "border-radius" "4px"
                ]
                [ text ability.abilityType ]
            , span
                [ style "font-size" "1rem"
                , style "font-weight" "700"
                , style "color" "#2d3748"
                ]
                [ text ability.name ]
            ]
        , p
            [ style "font-size" "0.875rem"
            , style "color" "#4a5568"
            , style "line-height" "1.6"
            , style "margin" "0"
            ]
            (viewRichText ability.effect)
        ]


viewAttackDetail : CardAttack -> Html Msg
viewAttackDetail attack =
    div []
        [ div
            [ style "display" "flex"
            , style "align-items" "center"
            , style "justify-content" "space-between"
            , style "margin-bottom" "0.5rem"
            ]
            [ span
                [ style "font-size" "1rem"
                , style "font-weight" "700"
                , style "color" "#2d3748"
                ]
                [ text attack.name ]
            , if String.isEmpty attack.damage then
                text ""

              else
                span
                    [ style "font-size" "1.1rem"
                    , style "font-weight" "800"
                    , style "color" "#2d3748"
                    ]
                    [ text (attack.damage ++ " dmg") ]
            ]
        , if List.isEmpty attack.cost then
            text ""

          else
            div
                [ style "display" "flex"
                , style "gap" "0.3rem"
                , style "flex-wrap" "wrap"
                , style "margin-bottom" "0.6rem"
                ]
                (List.map viewEnergyCost attack.cost)
        , if String.isEmpty attack.effect then
            text ""

          else
            p
                [ style "font-size" "0.875rem"
                , style "color" "#4a5568"
                , style "line-height" "1.6"
                , style "margin" "0"
                ]
                (viewRichText attack.effect)
        ]


{-| The card's name, attacks, abilities and rule text in the reader's language,
when it has been fetched. -}
localizedView : CardData -> CardData
localizedView data =
    case data.localized of
        Just text ->
            { data | name = Just text.name, attacks = text.attacks, abilities = text.abilities, rule = text.rule }

        Nothing ->
            data


{-| The big card: the picture and, beside it, what the card does, with only what
matters in a game (no ids, numbers or rarity). -}
viewCardDetail : CardData -> Html Msg
viewCardDetail data =
    viewCardDetailSized "80vh" data


viewCardDetailSized : String -> CardData -> Html Msg
viewCardDetailSized maxHeight shownData =
    let
        data =
            localizedView shownData

        -- The picture's box is sized before the picture arrives (cards are
        -- 733 x 1024), so the text beside it does not jump when it loads.
        pictureHeight =
            "min(" ++ maxHeight ++ ", calc(min(90vw, 28rem) * 1024 / 733))"
    in
    div
        [ style "display" "flex"
        , style "flex-wrap" "wrap"
        , style "gap" "1.2rem"
        , style "align-items" "center"
        , style "justify-content" "center"
        , style "max-width" "95vw"
        ]
        [ case data.imageUrl of
            Just imageUrl ->
                img
                    [ src imageUrl
                    , alt (Maybe.withDefault "" data.name)
                    , class "reveal"
                    , style "height" pictureHeight
                    , style "aspect-ratio" "733 / 1024"
                    , style "object-fit" "contain"
                    , style "border-radius" "8px"
                    , style "box-shadow" "0 8px 32px rgba(0,0,0,0.5)"
                    , style "display" "block"
                    ]
                    []

            Nothing ->
                div [ style "height" pictureHeight, style "aspect-ratio" "733 / 1024" ] []
        , viewCardInfo maxHeight data
        ]


viewCardInfo : String -> CardData -> Html Msg
viewCardInfo maxHeight shownData =
    let
        data =
            localizedView shownData

        -- The lettering the cards print on their banners: coloured for Trainers
        -- and ACE SPEC, grey for Pokémon stages and Energy.
        badgeColour label =
            case label of
                "Item" ->
                    "#1b6ac9"

                "Supporter" ->
                    "#e8651b"

                "Stadium" ->
                    "#2f9e3f"

                "Pokémon Tool" ->
                    "#5b3fb0"

                "ACE SPEC" ->
                    "#d6247f"

                _ ->
                    "#4a5058"

        stageBadge label =
            span
                [ style "font-size" "0.8rem"
                , style "font-weight" "800"
                , style "font-style" "italic"
                , style "padding" "0.1rem 0.6rem"
                , style "border-radius" "4px"
                , style "background" "linear-gradient(#f4f6f8, #cdd3da)"
                , style "border" "1px solid #b8c0c9"
                , style "color" (badgeColour label)
                ]
                [ text label ]

        badgeLabel subtype =
            case subtype of
                "Basic Stage" ->
                    "Basic"

                "Tool" ->
                    "Pokémon Tool"

                _ ->
                    subtype

        panel =
            [ style "background" "white"
            , style "color" "#2d3748"
            , style "border-radius" "10px"
            , style "padding" "1rem 1.1rem"
            , style "width" "min(90vw, 26rem)"
            , style "max-height" maxHeight
            , style "overflow-y" "auto"
            , style "box-shadow" "0 8px 32px rgba(0,0,0,0.5)"
            , style "cursor" "default"
            , style "box-sizing" "border-box"
            , -- A click on the text is not a click on the backdrop.
              Html.Events.stopPropagationOn "click" (Decode.succeed ( NoOp, True ))
            ]

        energyIcons size types =
            List.map (\t -> viewEnergyCostSized size t) types

        header =
            div [ style "margin-bottom" "0.8rem" ]
                [ div
                    [ style "display" "flex"
                    , style "align-items" "center"
                    , style "justify-content" "space-between"
                    , style "gap" "0.6rem"
                    ]
                    [ div
                        [ style "display" "flex"
                        , style "flex-wrap" "wrap"
                        , style "align-items" "center"
                        , style "gap" "0.35rem"
                        ]
                        (data.subtypes
                            |> List.filter (\t -> String.toLower t /= "trainer-owned")
                            |> List.map (badgeLabel >> stageBadge)
                        )
                    , case
                        if List.member "Basic Energy" data.subtypes then
                            Nothing

                        else
                            data.regulation
                      of
                        Just mark ->
                            span
                                [ Html.Attributes.title ("Regulation mark " ++ mark)
                                , style "display" "inline-flex"
                                , style "align-items" "center"
                                , style "justify-content" "center"
                                , style "min-width" "1.2rem"
                                , style "height" "1.2rem"
                                , style "box-sizing" "border-box"
                                , style "padding" "0 0.2rem"
                                , style "border" "1.5px solid #2d3748"
                                , style "border-radius" "3px"
                                , style "font-size" "0.75rem"
                                , style "font-weight" "800"
                                , style "color" "#2d3748"
                                , style "line-height" "1"
                                ]
                                [ text mark ]

                        Nothing ->
                            text ""
                    ]
                , div
                    [ style "display" "flex"
                    , style "align-items" "center"
                    , style "justify-content" "space-between"
                    , style "gap" "0.6rem"
                    , style "margin-top" "0.35rem"
                    ]
                    [ span [ style "font-size" "1.25rem", style "font-weight" "800" ] [ text (Maybe.withDefault "" data.name) ]
                    , case data.stats of
                        Just stats ->
                            span
                                [ style "display" "inline-flex"
                                , style "align-items" "center"
                                , style "gap" "0.35rem"
                                , style "white-space" "nowrap"
                                ]
                                (List.filterMap identity
                                    [ stats.hp
                                        |> Maybe.map
                                            (\hp ->
                                                span [ style "display" "inline-flex", style "align-items" "baseline", style "gap" "0.2rem" ]
                                                    [ span [ style "font-size" "0.65rem", style "font-weight" "800", style "color" "#4a5568" ] [ text "HP" ]
                                                    , span [ style "font-size" "1.5rem", style "font-weight" "800", style "line-height" "1" ] [ text hp ]
                                                    ]
                                            )
                                    ]
                                    ++ energyIcons 20 stats.types
                                )

                        Nothing ->
                            text ""
                    ]
                , case data.stats |> Maybe.andThen .evolvesFrom of
                    Just from ->
                        div [ style "font-size" "0.8rem", style "color" "#718096", style "margin-top" "0.3rem" ]
                            [ text ("Evolves from " ++ from) ]

                    Nothing ->
                        text ""
                ]

        block children =
            div
                [ style "background" "#f7fafc"
                , style "border" "1px solid #e2e8f0"
                , style "border-radius" "8px"
                , style "padding" "0.6rem 0.75rem"
                , style "margin-bottom" "0.55rem"
                ]
                children

        description effect =
            if String.isEmpty effect then
                text ""

            else
                p
                    [ style "margin" "0.4rem 0 0 0"
                    , style "font-size" "0.85rem"
                    , style "line-height" "1.5"
                    , style "color" "#4a5568"
                    ]
                    (viewRichText effect)

        abilityBlock ability =
            block
                [ div [ style "display" "flex", style "align-items" "center", style "gap" "0.5rem" ]
                    [ span
                        [ style "background" "#c53030"
                        , style "color" "white"
                        , style "font-size" "0.65rem"
                        , style "font-weight" "800"
                        , style "letter-spacing" "0.05em"
                        , style "text-transform" "uppercase"
                        , style "padding" "0.12rem 0.5rem"
                        , style "border-radius" "999px"
                        ]
                        [ text "Ability" ]
                    , span [ style "font-weight" "700", style "color" "#c53030" ] [ text ability.name ]
                    ]
                , description ability.effect
                ]

        attackBlock attack =
            block
                [ div [ style "display" "flex", style "align-items" "center", style "gap" "0.5rem" ]
                    [ div [ style "display" "flex", style "gap" "2px" ] (List.map viewEnergyCost attack.cost)
                    , span [ style "font-weight" "700", style "flex" "1" ] [ text attack.name ]
                    , span [ style "font-weight" "800" ] [ text attack.damage ]
                    ]
                , description attack.effect
                ]

        matchupText label matchup =
            div [ style "display" "flex", style "flex-wrap" "wrap", style "align-items" "center", style "justify-content" "center", style "gap" "0.1rem 0.3rem", style "font-size" "0.8rem" ]
                [ span [ style "color" "#718096", style "text-transform" "uppercase", style "font-size" "0.6rem", style "font-weight" "700", style "letter-spacing" "0.03em" ] [ text label ]
                , case matchup of
                    Just m ->
                        span [ style "display" "inline-flex", style "align-items" "center", style "gap" "0.2rem", style "font-weight" "700", style "white-space" "nowrap" ]
                            [ viewEnergyCostSized 18 m.energy, text m.value ]

                    Nothing ->
                        text ""
                ]

        footer stats =
            div
                [ style "display" "grid"
                , style "grid-template-columns" "repeat(3, minmax(0, 1fr))"
                , style "gap" "0.4rem 0.5rem"
                , style "border-top" "1px solid #e2e8f0"
                , style "padding-top" "0.6rem"
                , style "margin-top" "0.2rem"
                ]
                [ matchupText "Weakness" stats.weakness
                , matchupText "Resistance" stats.resistance
                , div [ style "display" "flex", style "flex-wrap" "wrap", style "align-items" "center", style "justify-content" "center", style "gap" "0.1rem 0.3rem", style "font-size" "0.8rem" ]
                    [ span [ style "color" "#718096", style "text-transform" "uppercase", style "font-size" "0.6rem", style "font-weight" "700", style "letter-spacing" "0.03em" ] [ text "Retreat" ]
                    , if List.isEmpty stats.retreat then
                        text ""

                      else
                        span [ style "display" "inline-flex", style "gap" "2px" ] (List.map (viewEnergyCostSized 18) stats.retreat)
                    ]
                ]
    in
    div panel
        (header
            :: List.map abilityBlock data.abilities
            ++ List.map attackBlock data.attacks
            ++ (case data.rule of
                    Just rule ->
                        [ block [ p [ style "margin" "0", style "font-size" "0.88rem", style "line-height" "1.5" ] (viewRichText rule) ] ]

                    Nothing ->
                        []
               )
            ++ (case data.stats of
                    Just stats ->
                        [ footer stats ]

                    Nothing ->
                        []
               )
        )


viewEnergyCostSized : Int -> String -> Html Msg
viewEnergyCostSized size energyType =
    case CardSource.energyIconUrl energyType of
        Just icon ->
            viewEnergyIcon size energyType icon

        Nothing ->
            text energyType


viewEnergyCost : String -> Html Msg
viewEnergyCost energyType =
    case CardSource.energyIconUrl energyType of
        Just icon ->
            viewEnergyIcon 20 energyType icon

        Nothing ->
            span
                [ style "font-size" "0.72em"
                , style "font-weight" "600"
                , style "background" "#e2e8f0"
                , style "color" "#4a5568"
                , style "padding" "0.15em 0.4em"
                , style "border-radius" "999px"
                , style "white-space" "nowrap"
                ]
                [ text energyType ]


{-| An Energy type's icon, `size` pixels square; `title` says which type. -}
viewEnergyIcon : Int -> String -> String -> Html Msg
viewEnergyIcon size title icon =
    img
        [ src icon
        , alt title
        , Html.Attributes.title title
        , style "width" (String.fromInt size ++ "px")
        , style "height" (String.fromInt size ++ "px")
        , style "vertical-align" "middle"
        , style "flex-shrink" "0"
        ]
        []


{-| Card text with its Energy tokens (`{R}`) shown as the type's little icon, in
the text's own size. -}
viewRichText : String -> List (Html Msg)
viewRichText text_ =
    case String.split "{" text_ of
        [] ->
            []

        first :: rest ->
            text first
                :: List.concatMap
                    (\piece ->
                        case String.split "}" piece of
                            token :: after :: more ->
                                let
                                    afterText =
                                        String.join "}" (after :: more)
                                in
                                case CardSource.energyIconUrl token of
                                    Just icon ->
                                        [ img
                                            [ src icon
                                            , alt token
                                            , style "height" "1.15em"
                                            , style "width" "1.15em"
                                            , style "vertical-align" "-0.2em"
                                            , style "margin" "0 0.05em"
                                            ]
                                            []
                                        , text afterText
                                        ]

                                    Nothing ->
                                        [ text (token ++ afterText) ]

                            _ ->
                                [ text ("{" ++ piece) ]
                    )
                    rest


viewDamageDetail : DamageInfo -> Html Msg
viewDamageDetail info =
    div
        [ style "background" "white"
        , style "border-radius" "12px"
        , style "padding" "1.25rem 1.75rem"
        , style "max-width" "360px"
        , style "width" "90vw"
        , style "cursor" "default"
        , style "box-shadow" "0 8px 32px rgba(0,0,0,0.4)"
        ]
        [ div []
            (List.map
                (\line ->
                    div
                        [ style "font-size" "0.875rem"
                        , style "color" "#2d3748"
                        , style "padding" "0.15rem 0"
                        , style "line-height" "1.5"
                        ]
                        [ text line ]
                )
                info.breakdownLines
            )
        ]


segmentText : Maybe Replay.Players -> String -> List TextSegment
segmentText players str =
    case String.split "(" str of
        [] ->
            []

        first :: rest ->
            (segmentPlayers players first ++ List.concatMap (parseParen players) rest)
                |> colorPokemonPills


{-| After segmentation, any CardRef that immediately follows PlayerRef + "'s " gets
the player's color so it renders as a tinted Pokémon pill instead of plain gray.
-}
colorPokemonPills : List TextSegment -> List TextSegment
colorPokemonPills segs =
    case segs of
        [] ->
            []

        (PlayerRef name color) :: rest ->
            case rest of
                (PlainText possessive) :: (CardRef id cname Nothing) :: further ->
                    if String.endsWith "'s " possessive then
                        PlayerRef name color
                            :: PlainText possessive
                            :: CardRef id cname (Just color)
                            :: colorPokemonPills further

                    else
                        PlayerRef name color :: colorPokemonPills rest

                _ ->
                    PlayerRef name color :: colorPokemonPills rest

        seg :: rest ->
            seg :: colorPokemonPills rest


parseParen : Maybe Replay.Players -> String -> List TextSegment
parseParen players str =
    case String.split ")" str of
        id :: remainderParts ->
            if isCardId id then
                let
                    remainder =
                        String.join ")" remainderParts

                    ( name, rest ) =
                        extractCardName remainder
                in
                CardRef id name Nothing :: segmentPlayers players rest

            else
                segmentPlayers players ("(" ++ str)

        [] ->
            segmentPlayers players ("(" ++ str)


segmentPlayers : Maybe Replay.Players -> String -> List TextSegment
segmentPlayers maybePlayers str =
    case maybePlayers of
        Nothing ->
            if String.isEmpty str then
                []

            else
                [ PlainText str ]

        Just players ->
            splitByPlayer players.red "#2c5282" str
                |> List.concatMap
                    (\seg ->
                        case seg of
                            PlainText s ->
                                splitByPlayer players.blue "#c53030" s

                            other ->
                                [ other ]
                    )


splitByPlayer : String -> String -> String -> List TextSegment
splitByPlayer playerName color str =
    if String.isEmpty playerName then
        if String.isEmpty str then
            []

        else
            [ PlainText str ]

    else
        case String.split playerName str of
            [] ->
                []

            [ only ] ->
                if String.isEmpty only then
                    []

                else
                    [ PlainText only ]

            parts ->
                let
                    interleave ps =
                        case ps of
                            [] ->
                                []

                            [ last ] ->
                                if String.isEmpty last then
                                    []

                                else
                                    [ PlainText last ]

                            first :: rest ->
                                (if String.isEmpty first then
                                    []

                                 else
                                    [ PlainText first ]
                                )
                                    ++ (PlayerRef playerName color :: interleave rest)
                in
                interleave parts


applyHighlights : Maybe MoveHighlight -> List TextSegment -> List TextSegment
applyHighlights maybeHighlight segs =
    case maybeHighlight of
        Nothing ->
            segs

        Just highlight ->
            List.concatMap
                (\seg ->
                    case seg of
                        PlainText str ->
                            splitByPhrase highlight str

                        other ->
                            [ other ]
                )
                segs


splitByPhrase : MoveHighlight -> String -> List TextSegment
splitByPhrase highlight str =
    let
        phrase =
            highlight.phrase
    in
    if String.isEmpty phrase then
        if String.isEmpty str then
            []

        else
            [ PlainText str ]

    else
        case String.split phrase str of
            [] ->
                []

            [ only ] ->
                if String.isEmpty only then
                    []

                else
                    [ PlainText only ]

            parts ->
                let
                    interleave ps =
                        case ps of
                            [] ->
                                []

                            [ last ] ->
                                if String.isEmpty last then
                                    []

                                else
                                    [ PlainText last ]

                            first :: rest ->
                                (if String.isEmpty first then
                                    []

                                 else
                                    [ PlainText first ]
                                )
                                    ++ (MoveRef phrase highlight.kind highlight.cardId :: interleave rest)
                in
                interleave parts


{-| Extract a human-readable card name from the text that follows a card ID.

The content is the remainder after `)`, e.g. `" Yveltal to the Active Spot."`.
Returns `(name, rest)` where name is the Title-Case card name (e.g. `"Yveltal"`)
and rest is everything after the name in the original content.

Name tokens are words that start with an uppercase letter, or exactly "ex".
Collection stops at the first word that is neither, or when a word ends with
"," or "." (terminal punctuation – the stripped word becomes the final name token).
A trailing ":" on the assembled name is stripped (handles "Binding Mochi:").

-}
extractCardName : String -> ( String, String )
extractCardName content =
    let
        leadingSpace =
            if String.startsWith " " content then
                1

            else
                0

        body =
            String.dropLeft leadingSpace content

        words =
            String.words body

        ( nameWords, hadTerminalPunct ) =
            collectName words

        rawName =
            String.join " " nameWords

        name =
            trimTrailingColon rawName

        offset =
            leadingSpace
                + String.length rawName
                + (if hadTerminalPunct then
                    1

                   else
                    0
                  )

        rest =
            String.dropLeft offset content
    in
    ( name, rest )


{-| Collect name-token words, returning (words, hadTerminalPunct).

Normal stop: first word that is neither a name token nor a connector.
Connectors ("of", "at") are included only when the immediately following word
is a name token — this handles "Forest of Vitality", "Academy at Night".

Terminal punctuation ("," or ".") on the last name token is stripped and
hadTerminalPunct is True, so the caller can account for the extra character
in the offset.  Exception: if the next word is also a name token, the period
is treated as an abbreviation dot (e.g. "Exp. Share") and kept as-is.

-}
collectName : List String -> ( List String, Bool )
collectName words =
    case words of
        [] ->
            ( [], False )

        word :: rest ->
            let
                ( stripped, hadPunct ) =
                    stripTerminalPunct word
            in
            if isNameToken stripped then
                if hadPunct then
                    -- Decide whether "." is an abbreviation dot or a sentence-ending period.
                    --
                    -- Abbreviation rule: apply only when ALL of:
                    --   • stripped word is ≤ 3 chars (short abbreviation like "Exp")
                    --   • stripped word is not "ex" ("ex." is always the Pokémon-type
                    --     suffix at the end of a name, never a mid-name abbreviation)
                    --   • the next word is a name token
                    --
                    -- This lets "Exp. Share" through while keeping "Lunatone." and
                    -- "ex." (e.g. "Bloodmoon Ursaluna ex.") as sentence-ending periods.
                    case rest of
                        nextWord :: _ ->
                            let
                                ( nextStripped, _ ) =
                                    stripTerminalPunct nextWord
                            in
                            if
                                stripped /= "ex"
                                    && String.length stripped <= 3
                                    && isNameToken nextStripped
                            then
                                let
                                    ( moreWords, finalHadPunct ) =
                                        collectName rest
                                in
                                ( word :: moreWords, finalHadPunct )

                            else
                                ( [ stripped ], True )

                        [] ->
                            ( [ stripped ], True )

                else
                    let
                        ( moreWords, finalHadPunct ) =
                            collectName rest
                    in
                    ( stripped :: moreWords, finalHadPunct )

            else if isVersionToken stripped then
                -- Version-number suffix (e.g. "3.0" in "Pokégear 3.0").
                -- Use the stripped form so a sentence-ending "." is not included
                -- in the name; propagate hadPunct so the offset is adjusted.
                ( [ stripped ], hadPunct )

            else if isConnector word then
                -- Include this connector only if the next word is a name token
                case rest of
                    nextWord :: _ ->
                        let
                            ( nextStripped, _ ) =
                                stripTerminalPunct nextWord
                        in
                        if isNameToken nextStripped then
                            let
                                ( moreWords, finalHadPunct ) =
                                    collectName rest
                            in
                            ( word :: moreWords, finalHadPunct )

                        else
                            ( [], False )

                    [] ->
                        ( [], False )

            else
                ( [], False )


{-| A word is a name token if it can be part of a Pokemon card name.

Rules:
  - "ex" (the lowercase card-type suffix) is always a name token.
  - Otherwise the word must start with an uppercase letter AND pass two checks:
      1. safeDigits: at most one digit, and only as the very last character
         ("Porygon2" ✓, "Alannvs86" ✗, "Mom3nt" ✗).
      2. not hasCamelCase: no uppercase letter immediately following a lowercase
         letter.  A hyphen resets the "previous was lower" flag, so hyphenated
         names like "Buddy-Buddy", "Ting-Lu", "Roto-Stick" are fine.
         Mixed-CamelCase player names like "NoxFoxEX" are rejected.

-}
isNameToken : String -> Bool
isNameToken word =
    word == "ex"
        || (case String.uncons word of
                Nothing ->
                    False

                Just ( c, _ ) ->
                    Char.isUpper c
                        && safeDigits word
                        && not (hasCamelCase word)
           )


{-| True when the word's digits (if any) consist of exactly one digit at the end.

"Porygon2" → True   "Alannvs86" → False (two digits)   "Mom3nt" → False (mid-word)

-}
safeDigits : String -> Bool
safeDigits word =
    let
        digits =
            String.filter Char.isDigit word
    in
    String.isEmpty digits
        || (String.length digits == 1 && String.endsWith digits word)


{-| True when the word contains an uppercase letter immediately following a
lowercase letter — the defining pattern of CamelCase player names like "NoxFoxEX".
A hyphen is treated as a separator (resets the "previous was lower" flag), so
"Buddy-Buddy" and "Ting-Lu" are NOT considered CamelCase.
-}
hasCamelCase : String -> Bool
hasCamelCase word =
    let
        ( _, found ) =
            List.foldl
                (\c ( prevWasLower, acc ) ->
                    ( Char.isLower c, acc || (Char.isUpper c && prevWasLower) )
                )
                ( False, False )
                (String.toList word)
    in
    found


{-| Short lowercase connector words that can appear inside card names.

Used by collectName to allow "Forest of Vitality", "Academy at Night" etc.
A connector is included only when the word immediately following it is a name token.

-}
isConnector : String -> Bool
isConnector word =
    word == "of" || word == "at"


{-| True for version-number tokens like "3.0" in "Pokégear 3.0".

Must start with a digit, contain at least one ".", and consist only of digits
and dots.  The dot requirement excludes bare numbers (turn counts, damage
values etc.) from being mistakenly absorbed into the card name.

-}
isVersionToken : String -> Bool
isVersionToken word =
    case String.uncons word of
        Nothing ->
            False

        Just ( c, _ ) ->
            Char.isDigit c
                && String.contains "." word
                && String.all (\ch -> Char.isDigit ch || ch == '.') word


{-| Strip a trailing "," or "." from a word, returning (strippedWord, True) if found. -}
stripTerminalPunct : String -> ( String, Bool )
stripTerminalPunct word =
    if String.endsWith "," word || String.endsWith "." word then
        ( String.dropRight 1 word, True )

    else
        ( word, False )


{-| Strip a trailing ":" from an assembled name (e.g. "Binding Mochi:" → "Binding Mochi"). -}
trimTrailingColon : String -> String
trimTrailingColon s =
    if String.endsWith ":" s then
        String.dropRight 1 s

    else
        s


isCardId : String -> Bool
isCardId s =
    not (String.isEmpty s)
        && String.contains "_" s
        && String.all (\c -> Char.isAlpha c || Char.isDigit c || c == '_' || c == '-') s
