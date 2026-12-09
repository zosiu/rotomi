port module StateExport exposing (main)

{-| The replay's game state as JSON, for the MCP server (mcp/). A Node process
loads this as an Elm worker, sends it requests through `request` and reads the
answers from `response`. Everything about the game and its cards lives in Elm;
the Node side only talks MCP, fetches and caches files.

A request is `{ id, kind, ... }`; the answer is `{ id, ok : True, result }` or
`{ id, ok : False, error }`. A replay request also has `log`, `choices`,
`section` and `group`. The log is parsed and enriched once per (log, choices)
and kept, so asking about several positions of one game is cheap.

Kinds about the replay:

  - `snapshot` the position after one step (with `changes`: an alternative, see `WhatIf`)
  - `render` that position as an SVG picture
  - `odds` draw odds from a decklist
  - `timeline`, `search`, `getLog`, `review` readable views of the game (see `GameLog`)

Kinds about cards and documents (no replay): `cardLines`, `parseCards`,
`pictureUrls`, `energyIcons`, `rules`.

-}

import Action
import BoardImage
import Chain
import CardBrief
import CardSource
import Dict
import Docs
import GameLog
import Instances
import Json.Decode as Decode exposing (Decoder, Value)
import LegalActions
import Json.Encode as Encode
import Main exposing (Known)
import Odds
import PlanCheck
import Situation
import Platform
import Position exposing (Position)
import Replay
import WhatIf


port request : (Value -> msg) -> Sub msg


port response : Value -> Cmd msg


main : Program () Model Msg
main =
    Platform.worker
        { init = \_ -> ( { key = "", prepared = Nothing }, Cmd.none )
        , update = update
        , subscriptions = \_ -> request GotRequest
        }



-- MODEL


type alias Model =
    { -- What `prepared` was made from: the log and the choices.
      key : String
    , prepared : Maybe Prepared
    }


type alias Prepared =
    { replay : Replay.Replay
    , players : Replay.Players
    , entries : List Entry
    }


{-| One enriched step, and what is known about the game right after it. -}
type alias Entry =
    { section : Int
    , group : Int
    , enriched : Action.ActionGroup
    , known : Known
    }


type Msg
    = GotRequest Value


type alias Request =
    { id : Int
    , kind : String
    , log : String
    , choices : String
    , section : Int
    , group : Int
    , -- For `render`: a picture address by card id, and the category ("pokemon", "trainer", "energy") of each card.
      images : Dict.Dict String String
    , categories : Dict.Dict String String
    , -- The whole request, for what only some kinds need (`changes`, `decklist`, `query`, ...).
      params : Value
    }


requestDecoder : Decoder Request
requestDecoder =
    Decode.map2 (\base params -> { base | params = params })
        baseRequestDecoder
        Decode.value


baseRequestDecoder : Decoder Request
baseRequestDecoder =
    Decode.map8 (\i k l c s g im cat -> { id = i, kind = k, log = l, choices = c, section = s, group = g, images = im, categories = cat, params = Encode.null })
        (Decode.field "id" Decode.int)
        (Decode.field "kind" Decode.string)
        (Decode.field "log" Decode.string)
        (Decode.oneOf [ Decode.field "choices" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.field "section" Decode.int, Decode.succeed 0 ])
        (Decode.oneOf [ Decode.field "group" Decode.int, Decode.succeed 0 ])
        (Decode.oneOf [ Decode.field "images" (Decode.dict Decode.string), Decode.succeed Dict.empty ])
        (Decode.oneOf [ Decode.field "categories" (Decode.dict Decode.string), Decode.succeed Dict.empty ])


{-| A parameter of the request, or `fallback` when it is missing. -}
param : Request -> String -> Decoder a -> a -> a
param req name decoder fallback =
    Decode.decodeValue (Decode.field name decoder) req.params |> Result.withDefault fallback


optionalParam : Request -> String -> Decoder a -> Maybe a
optionalParam req name decoder =
    Decode.decodeValue (Decode.field name decoder) req.params |> Result.toMaybe


update : Msg -> Model -> ( Model, Cmd Msg )
update (GotRequest value) model =
    case cardRequest value of
        Just reply ->
            ( model, response reply )

        Nothing ->
            updateReplay value model


{-| An odds question about a situation with no replay behind it. -}
freeRequest : Int -> Value -> (Request -> Result String Value) -> Maybe Value
freeRequest id value run =
    let
        req =
            { id = id
            , kind = ""
            , log = ""
            , choices = ""
            , section = 0
            , group = 0
            , images = Dict.empty
            , categories = Dict.empty
            , params = value
            }
    in
    Just
        (case run req of
            Ok result ->
                success id result

            Err message ->
                failure id message
        )


{-| Requests that need no replay: what to ask the card API for and how to read its
answer, the pictures of cards, the rules text. Nothing if it is another kind. -}
cardRequest : Value -> Maybe Value
cardRequest value =
    let
        id =
            Decode.decodeValue (Decode.field "id" Decode.int) value |> Result.withDefault -1

        kind =
            Decode.decodeValue (Decode.field "kind" Decode.string) value |> Result.withDefault ""
    in
    case kind of
        "cardLines" ->
            Decode.decodeValue
                (Decode.map2 Tuple.pair
                    (Decode.field "cards" (Decode.list (Decode.map2 (\i n -> { id = i, name = n }) (Decode.field "id" Decode.string) (Decode.field "name" Decode.string))))
                    (Decode.oneOf [ Decode.field "lang" Decode.string, Decode.succeed "en" ])
                )
                value
                |> Result.map (\( cards, lang ) -> success id (encodeCardLines lang cards))
                |> Result.withDefault (failure id "cardLines needs cards [{id, name}].")
                |> Just

        "pictureUrls" ->
            -- The picture of each card as { small, full } (small: CardSource.smallPictureUrl, where the card server has one).
            -- An alternate print is taken from its own id (CardSource.exactImageFor), any other card from the address the card API gave.
            let
                cardDecoder =
                    Decode.map3 (\cardId name image -> ( { id = cardId, name = name }, image ))
                        (Decode.field "id" Decode.string)
                        (Decode.oneOf [ Decode.field "name" Decode.string, Decode.succeed "" ])
                        (Decode.oneOf [ Decode.field "image" Decode.string, Decode.succeed "" ])

                full ( ref, image ) =
                    case CardSource.exactImageFor ref of
                        Just exact ->
                            exact

                        Nothing ->
                            image

                picture entry =
                    let
                        url =
                            full entry
                    in
                    Encode.object
                        [ ( "full", Encode.string url )
                        , ( "small", Encode.string (CardSource.smallPictureUrl url |> Maybe.withDefault url) )
                        ]
            in
            Decode.decodeValue (Decode.field "cards" (Decode.list cardDecoder)) value
                |> Result.map (\entries -> success id (Encode.list picture entries))
                |> Result.withDefault (failure id "pictureUrls needs cards [{id, name, image}].")
                |> Just

        "energyIcons" ->
            -- The icon address of each Energy type the picture knows (BoardImage.energyTypes).
            Just
                (success id
                    (Encode.object
                        (BoardImage.energyTypes
                            |> List.filterMap
                                (\energyKind ->
                                    CardSource.energyIconUrl (String.toUpper (String.left 1 energyKind) ++ String.dropLeft 1 energyKind)
                                        |> Maybe.map (\url -> ( "icon:" ++ energyKind, Encode.string url ))
                                )
                        )
                    )
                )

        "parseCards" ->
            Decode.decodeValue (Decode.field "body" Decode.string) value
                |> Result.toMaybe
                |> Maybe.andThen CardSource.decodeResponse
                |> Maybe.map (\r -> success id (Encode.object [ ( "cards", Encode.list encodeApiCard r.cards ), ( "errors", Encode.list Encode.string r.errors ) ]))
                |> Maybe.withDefault (failure id "The card API answer could not be read.")
                |> Just

        "oddsFree" ->
            freeRequest id value (\req -> odds (Ok (hypotheticalScene req)) req)

        "chainFree" ->
            freeRequest id value (\req -> chain (Ok (hypotheticalScene req)) req)

        "planFree" ->
            freeRequest id value (\req -> planFree req)

        "legalFree" ->
            freeRequest id value (\req -> legalFree req)

        "rules" ->
            -- The rules document, whole or one section of it. `markdown` is the document's text.
            Decode.decodeValue (Decode.field "markdown" Decode.string) value
                |> Result.map
                    (\markdown ->
                        let
                            result =
                                Docs.rules markdown (Decode.decodeValue (Decode.field "section" Decode.string) value |> Result.toMaybe)
                        in
                        success id
                            (Encode.object
                                [ ( "text", Encode.string result.text )
                                , ( "titles", Encode.list Encode.string result.titles )
                                , ( "found", Encode.bool result.found )
                                ]
                            )
                    )
                |> Result.withDefault (failure id "rules needs the markdown text.")
                |> Just

        _ ->
            Nothing


{-| For each card: the request line for its own id (`primary`) and what to fall
back on when the API does not know that id (`fallback`: the basic Energy of its
type, or the card's name alone, matched by `CardSource.nameKey`). -}
encodeCardLines : String -> List Action.CardRef -> Value
encodeCardLines lang cards =
    let
        lookup l =
            Encode.object [ ( "key", Encode.string l.key ), ( "line", Encode.string l.line ) ]

        orNull =
            Maybe.map lookup >> Maybe.withDefault Encode.null

        fallbackFor card =
            case CardSource.energyLookup card of
                Just l ->
                    Encode.object [ ( "key", Encode.string l.key ), ( "line", Encode.string l.line ), ( "byName", Encode.bool False ) ]

                Nothing ->
                    let
                        l =
                            CardSource.nameLookup card
                    in
                    Encode.object [ ( "key", Encode.string (CardSource.nameKey card.name) ), ( "line", Encode.string l.line ), ( "byName", Encode.bool True ) ]
    in
    Encode.object
        [ ( "cards"
          , Encode.list
                (\card ->
                    Encode.object
                        [ ( "id", Encode.string card.id )
                        , ( "name", Encode.string card.name )
                        , ( "primary", orNull (CardSource.lookupFor card) )
                        , ( "fallback", fallbackFor card )
                        ]
                )
                cards
          )
        , ( "lang", Encode.string lang )
        ]


{-| The card as the API gave it, plus `brief`: what is shown to the model (see `CardBrief`). -}
encodeApiCard : CardSource.ApiCard -> Value
encodeApiCard card =
    let
        move m =
            Encode.object
                [ ( "name", Encode.string m.name )
                , ( "cost", Encode.list Encode.string m.cost )
                , ( "damage", Encode.string m.damage )
                , ( "text", Encode.string m.text )
                ]

        matchup =
            Maybe.map (\m -> Encode.object [ ( "type", Encode.string m.energy ), ( "value", Encode.string m.value ) ])
                >> Maybe.withDefault Encode.null

        text =
            Maybe.map Encode.string >> Maybe.withDefault Encode.null
    in
    Encode.object
        [ ( "key", Encode.string card.key )
        , ( "category", Encode.string card.category )
        , ( "name", Encode.string card.name )
        , ( "image", Encode.string card.image )
        , ( "regulation", text card.regulation )
        , ( "subtypes", Encode.list Encode.string card.subtypes )
        , ( "rule", text card.rule )
        , ( "hp", text card.hp )
        , ( "types", Encode.list Encode.string card.types )
        , ( "weakness", matchup card.weakness )
        , ( "resistance", matchup card.resistance )
        , ( "retreatCost", Encode.list Encode.string card.retreatCost )
        , ( "evolvesFrom", text card.evolvesFrom )
        , ( "abilities", Encode.list move card.abilities )
        , ( "attacks", Encode.list move card.attacks )
        , ( "brief", CardBrief.encode card )
        ]


updateReplay : Value -> Model -> ( Model, Cmd Msg )
updateReplay value model =
    case Decode.decodeValue requestDecoder value of
        Err err ->
            ( model, response (failure -1 ("Bad request: " ++ Decode.errorToString err)) )

        Ok req ->
            let
                key =
                    req.log ++ "\u{0000}" ++ req.choices

                next =
                    if key == model.key && model.prepared /= Nothing then
                        model

                    else
                        { key = key, prepared = prepare req.log req.choices }
            in
            case next.prepared of
                Nothing ->
                    ( { next | key = "" }, response (failure req.id "Could not read the replay: no players found in the log.") )

                Just prepared ->
                    case answer prepared req of
                        Ok result ->
                            ( next, response (success req.id result) )

                        Err message ->
                            ( next, response (failure req.id message) )


answer : Prepared -> Request -> Result String Value
answer prepared req =
    case req.kind of
        "snapshot" ->
            snapshot prepared req

        "render" ->
            render prepared req

        "odds" ->
            odds (sceneAt prepared req) req

        "oddsState" ->
            oddsState prepared req

        "legal" ->
            legal prepared req

        "reviewOptions" ->
            reviewOptions prepared req

        "tutoring" ->
            tutoringAnswer prepared req

        "plan" ->
            planAnswer prepared req

        "chain" ->
            chain (sceneAt prepared req) req

        "timeline" ->
            Ok
                (textAnswer
                    [ ( "players", Encode.object [ ( "red", Encode.string prepared.players.red ), ( "blue", Encode.string prepared.players.blue ) ] ) ]
                    (GameLog.timeline
                        { highlightsOnly = param req "highlightsOnly" Decode.bool False
                        , fromSection = param req "fromSection" Decode.int 0
                        , toSection = optionalParam req "toSection" Decode.int
                        }
                        (gameLog prepared)
                    )
                )

        "search" ->
            Ok
                (GameLog.encodeSearch
                    (GameLog.search { maxResults = param req "maxResults" Decode.int 40 } (param req "query" Decode.string "") (gameLog prepared))
                )

        "getLog" ->
            let
                from =
                    param req "fromSection" Decode.int 0
            in
            Ok
                (textAnswer []
                    (GameLog.range
                        { fromSection = from
                        , toSection = param req "toSection" Decode.int from
                        , maxLines = param req "maxLines" Decode.int 300
                        , ids = param req "ids" Decode.bool False
                        }
                        (gameLog prepared)
                    )
                )

        "review" ->
            let
                from =
                    param req "from" Decode.string ""

                to =
                    optionalParam req "to" Decode.string

                -- With `cards` (see `tutoring`), steps that took cards by choice get a note.
                notes =
                    case ( Decode.decodeValue (Decode.field "cards" sourceDecoder) req.params, GameLog.parsePosition (Maybe.withDefault from to) ) of
                        ( Ok sources, Ok ( endSection, endGroup ) ) ->
                            tutoring prepared sources endSection (Maybe.withDefault 1000000000 endGroup)
                                |> Tuple.second
                                |> List.map (\t -> ( ( t.section, t.group ), tutoringNote t ))

                        _ ->
                            []
            in
            GameLog.review { from = from, to = to, maxLines = param req "maxLines" Decode.int 400, notes = notes } (gameLog prepared)
                |> Result.map (textAnswer [])

        "reviewNeeds" ->
            let
                end =
                    GameLog.parsePosition (Maybe.withDefault (param req "from" Decode.string "") (optionalParam req "to" Decode.string))
            in
            case end of
                Ok ( endSection, endGroup ) ->
                    Ok (Encode.object [ ( "needCards", Encode.list encodeCard (Tuple.first (tutoring prepared Dict.empty endSection (Maybe.withDefault 1000000000 endGroup))) ) ])

                Err message ->
                    Err message

        other ->
            Err ("Unknown request kind: " ++ other)


textAnswer : List ( String, Value ) -> String -> Value
textAnswer extra text =
    Encode.object (extra ++ [ ( "text", Encode.string text ) ])


success : Int -> Value -> Value
success id result =
    Encode.object [ ( "id", Encode.int id ), ( "ok", Encode.bool True ), ( "result", result ) ]


failure : Int -> String -> Value
failure id message =
    Encode.object [ ( "id", Encode.int id ), ( "ok", Encode.bool False ), ( "error", Encode.string message ) ]



-- PREPARING


{-| Enrich every step of the log once, keeping what is known after each. -}
prepare : String -> String -> Maybe Prepared
prepare log choices =
    let
        replay =
            Replay.parse log
    in
    replay.players
        |> Maybe.map
            (\players ->
                let
                    chosen =
                        Main.decodeChoices choices
                in
                { replay = replay
                , players = players
                , entries =
                    Main.collectAllGroups replay (List.length replay.sections) 0
                        |> Main.withNext
                        |> List.foldl
                            (\( entry, following ) ( known, acc ) ->
                                let
                                    ( enriched, next ) =
                                        Main.enrichStepAhead (Maybe.map .raw following) players entry.isSetup (Main.groupChoicesFor chosen entry.section entry.group) known entry.raw
                                in
                                ( next, { section = entry.section, group = entry.group, enriched = enriched, known = next } :: acc )
                            )
                            ( Main.emptyKnown, [] )
                        |> Tuple.second
                        |> List.reverse
                }
            )



-- THE POSITION AFTER A STEP


{-| One step and the position right after it. -}
type alias Moment =
    { entry : Entry
    , position : Position
    }


momentAt : Prepared -> Int -> Int -> Result String Moment
momentAt prepared sectionIndex groupIndex =
    let
        upTo =
            prepared.entries
                |> List.filter (\e -> compare ( e.section, e.group ) ( sectionIndex, groupIndex ) /= GT)
    in
    case List.filter (\e -> e.section == sectionIndex && e.group == groupIndex) upTo |> List.head of
        Nothing ->
            Err (missingStep prepared sectionIndex groupIndex)

        Just current ->
            let
                groups =
                    List.map .enriched upTo

                prizes =
                    Main.computePrizeCards prepared.players groups

                conditions =
                    Main.computeConditions prepared.players groups

                known =
                    current.known

                players =
                    prepared.players
            in
            Ok
                { entry = current
                , position =
                    { red = sideOf known conditions players.red (Just prizes.red) known.hand.red known.piles.deckRed known.piles.discardRed known.discard.red known.piles.prizesRed known.piles.buriedRed
                    , blue = sideOf known conditions players.blue (Just prizes.blue) known.hand.blue known.piles.deckBlue known.piles.discardBlue known.discard.blue known.piles.prizesBlue known.piles.buriedBlue
                    , stadium = known.stadiumCard |> Maybe.map (\st -> { player = st.player, card = st.card, otherHalves = st.others })
                    }
                }


{-| One player's side of the table. -}
sideOf :
    Known
    -> Main.ConditionState
    -> String
    -> Maybe (List (Maybe Action.CardRef))
    -> List (Maybe Action.CardRef)
    -> Int
    -> Int
    -> List Action.CardRef
    -> Int
    -> Int
    -> Position.Side
sideOf known conditions player takenPrizes hand deck discardCount discardCards prizesLeft buried =
    let
        pokemon slot =
            { instance = slot.instance
            , card = slot.card
            , evolvedFrom = Instances.preEvolutions known.instances slot.instance
            , attached = Main.lookupAttachments known.attachments slot.instance
            , damage = Dict.get slot.instance known.damage |> Maybe.withDefault 0
            , conditions = Main.lookupConditions conditions slot.instance
            }
    in
    { player = player
    , active = Instances.activeSlot known.instances player |> Maybe.map pokemon
    , bench = List.map pokemon (Instances.benchSlots known.instances player)
    , hand = { known = List.filterMap identity hand, unknown = List.length (List.filter (\c -> c == Nothing) hand) }
    , deck = deck
    , discardCount = discardCount
    , discard = discardCards
    , prizesLeft = prizesLeft
    , prizesTaken = Maybe.withDefault [] takenPrizes
    , buried = buried
    }


{-| The position with the request's `changes` applied (an alternative play), and a sentence for each change. -}
edited : Request -> Position -> Result String ( Position, List String )
edited req position =
    case Decode.decodeValue (Decode.field "changes" Decode.value) req.params of
        Err _ ->
            Ok ( position, [] )

        Ok raw ->
            case Decode.decodeValue WhatIf.changesDecoder raw of
                Err err ->
                    Err ("The changes could not be read: " ++ Decode.errorToString err)

                Ok [] ->
                    Ok ( position, [] )

                Ok changes ->
                    WhatIf.apply changes position



-- SNAPSHOT


snapshot : Prepared -> Request -> Result String Value
snapshot prepared req =
    momentAt prepared req.section req.group
        |> Result.andThen
            (\moment ->
                edited req moment.position
                    |> Result.map
                        (\( position, notes ) ->
                            let
                                players =
                                    prepared.players
                            in
                            Encode.object
                                ([ ( "position"
                                   , Encode.object
                                        [ ( "section", Encode.int req.section )
                                        , ( "group", Encode.int req.group )
                                        , ( "sectionTitle", Encode.string (sectionTitle prepared.replay req.section) )
                                        , ( "turnRules", Encode.string (turnRules prepared.replay req.section) )
                                        , ( "sectionCount", Encode.int (List.length prepared.replay.sections) )
                                        , ( "groupsInSection", Encode.int (List.length (List.filter (\e -> e.section == req.section) prepared.entries)) )
                                        ]
                                   )
                                 , ( "players", Encode.object [ ( "red", Encode.string players.red ), ( "blue", Encode.string players.blue ) ] )
                                 , ( "recorder", Encode.string players.red )
                                 , ( "step", encodeStep moment.entry.enriched )
                                 ]
                                    ++ Position.encode position
                                    ++ [ ( "cardRefs", Encode.list encodeCard (uniqueCards (Position.cardRefs position ++ stepCards moment.entry.enriched)) ) ]
                                    ++ (if List.isEmpty notes then
                                            []

                                        else
                                            [ ( "edited", Encode.bool True ), ( "notes", Encode.list Encode.string notes ) ]
                                       )
                                )
                        )
            )


missingStep : Prepared -> Int -> Int -> String
missingStep prepared sectionIndex groupIndex =
    "There is no step at section "
        ++ String.fromInt sectionIndex
        ++ ", group "
        ++ String.fromInt groupIndex
        ++ ". The replay has "
        ++ String.fromInt (List.length prepared.replay.sections)
        ++ " sections (0 to "
        ++ String.fromInt (List.length prepared.replay.sections - 1)
        ++ ")."


{-| The cards a step moves and the cards it was unsure about. -}
stepCards : Action.ActionGroup -> List Action.CardRef
stepCards group =
    List.concatMap .cards group.moves ++ List.map .card group.choicePoints


uniqueCards : List Action.CardRef -> List Action.CardRef
uniqueCards cards =
    cards
        |> List.foldl
            (\card ( seen, acc ) ->
                if List.member card.id seen then
                    ( seen, acc )

                else
                    ( card.id :: seen, card :: acc )
            )
            ( [], [] )
        |> Tuple.second
        |> List.reverse



-- RENDER


{-| The position (or an alternative to it) as a picture. -}
render : Prepared -> Request -> Result String Value
render prepared req =
    momentAt prepared req.section req.group
        |> Result.andThen
            (\moment ->
                edited req moment.position
                    |> Result.map
                        (\( position, notes ) ->
                            let
                                step =
                                    String.fromInt req.section ++ "." ++ String.fromInt req.group

                                title =
                                    sectionTitle prepared.replay req.section

                                label =
                                    param req "label" Decode.string ""

                                ( heading, subheading ) =
                                    if List.isEmpty notes then
                                        ( title ++ "  ·  step " ++ step, List.head (stepLines moment.entry.enriched) |> Maybe.withDefault "" )

                                    else
                                        ( "What if  ·  " ++ title ++ "  ·  instead of step " ++ step
                                        , if label == "" then
                                            String.join "; " notes

                                          else
                                            label
                                        )
                            in
                            Encode.object
                                [ ( "svg", Encode.string (BoardImage.render req.images (boardOf req.categories heading subheading position)) )
                                , ( "width", Encode.int BoardImage.width )
                                , ( "height", Encode.int BoardImage.height )
                                , ( "sectionTitle", Encode.string title )
                                , ( "notes", Encode.list Encode.string notes )
                                ]
                        )
            )


{-| A picture's data from a position: the recorder's side below, the opponent's above. -}
boardOf : Dict.Dict String String -> String -> String -> Position -> BoardImage.Board
boardOf categories title subtitle position =
    let
        order c =
            ( Main.kindOfCategory (Dict.get c.id categories) c, Main.cardIdOrder c.id )

        pokemon p =
            { card = p.card, evolvedFrom = p.evolvedFrom, attached = p.attached, damage = p.damage, conditions = p.conditions }

        side s =
            { player = s.player
            , active = Maybe.map pokemon s.active
            , bench = List.map pokemon s.bench
            , handKnown = List.sortBy order s.hand.known
            , handHidden = s.hand.unknown
            , deck = s.deck
            , discardCount = s.discardCount
            , prizes = s.prizesLeft
            }
    in
    { title = title
    , subtitle = subtitle
    , opponent = side position.blue
    , recorder = side position.red
    , stadium =
        position.stadium
            |> Maybe.map (\st -> { player = st.player, cards = Main.stadiumCardsInOrder { player = st.player, card = st.card, others = st.otherHalves } })
    }



-- ODDS


-- FACTS ABOUT WHERE CARDS ARE (shared by draw_odds and draw_chain)


factsOf : Request -> Odds.Facts
factsOf req =
    let
        fetch =
            Decode.map2 (\card count -> { card = card, count = count })
                (Decode.field "card" Decode.string)
                (Decode.oneOf [ Decode.field "count" Decode.int, Decode.succeed 1 ])

        located =
            Decode.map3 (\card count depth -> { card = card, count = count, depth = depth })
                (Decode.field "card" Decode.string)
                (Decode.oneOf [ Decode.field "count" Decode.int, Decode.succeed 1 ])
                (Decode.field "depth" Decode.int)
    in
    { prizes = optionalParam req "prizes" Decode.int
    , prized = param req "prized" (Decode.list fetch) []
    , inDeck = param req "inDeck" (Decode.list fetch) []
    , top = param req "knownTop" (Decode.list Decode.string) []
    , bottom = param req "knownBottom" (Decode.list Decode.string) []
    , inTop = param req "inTop" (Decode.list located) []
    , inBottom = param req "inBottom" (Decode.list located) []
    , notInTop = param req "notInTop" (Decode.list located) []
    , notInBottom = param req "notInBottom" (Decode.list located) []
    , notInDeck = param req "notInDeck" (Decode.list Decode.string) []
    , notPrized = param req "notPrized" (Decode.list Decode.string) []
    , copies = param req "copies" (Decode.list fetch) []
    }


{-| What the odds are computed on: a position and how to name it in the answer. -}
type alias Scene =
    { position : Position, positionField : ( String, Value ) }


sceneAt : Prepared -> Request -> Result String Scene
sceneAt prepared req =
    momentAt prepared req.section req.group
        |> Result.map
            (\moment ->
                { position = moment.position
                , positionField =
                    ( "position"
                    , Encode.object
                        [ ( "section", Encode.int req.section )
                        , ( "group", Encode.int req.group )
                        , ( "sectionTitle", Encode.string (sectionTitle prepared.replay req.section) )
                        ]
                    )
                }
            )


{-| A table with no replay behind it, from what the question says: the deck size, the cards in hand, in play and in the discard
pile. Used when someone asks about a situation (a hypothetical, or a game that is not in a log). -}
hypotheticalScene : Request -> Scene
hypotheticalScene req =
    let
        counted =
            Decode.map2 Tuple.pair (Decode.field "card" Decode.string) (Decode.oneOf [ Decode.field "count" Decode.int, Decode.succeed 1 ])

        cardsOf name =
            param req name (Decode.list counted) []
                |> List.concatMap (\( card, count ) -> List.repeat (max 1 count) card)
                |> List.indexedMap (\i card -> { id = name ++ String.fromInt i, name = card })

        inPlay =
            cardsOf "inPlay"

        side player =
            { player = player
            , active =
                if List.isEmpty inPlay then
                    Nothing

                else
                    Just { instance = 0, card = { id = "play", name = "(in play)" }, evolvedFrom = [], attached = inPlay, damage = 0, conditions = [] }
            , bench = []
            , hand = { known = cardsOf "hand", unknown = param req "handUnknown" Decode.int 0 }
            , deck = param req "deckSize" Decode.int 0
            , discardCount = List.length (cardsOf "discard")
            , discard = cardsOf "discard"
            , prizesLeft =
                -- The tools call it `prizes`; `prizesLeft` is the position field's own name.
                case optionalParam req "prizesLeft" Decode.int of
                    Just n ->
                        n

                    Nothing ->
                        optionalParam req "prizes" Decode.int |> Maybe.withDefault 0
            , prizesTaken = []
            , buried = 0
            }
    in
    { position = { red = side "you", blue = side "opponent", stadium = Nothing }
    , positionField = ( "position", Encode.object [ ( "hypothetical", Encode.bool True ) ] )
    }


{-| The position as input for the odds tools. -}
oddsState : Prepared -> Request -> Result String Value
oddsState prepared req =
    momentAt prepared req.section req.group
        |> Result.map
            (\moment ->
                let
                    player =
                        optionalParam req "player" Decode.string

                    side =
                        Odds.chosenSide moment.position player

                    upTo =
                        prepared.entries |> List.filter (\e -> compare ( e.section, e.group ) ( req.section, req.group ) /= GT)

                    -- The card the log shows being put on top of the deck, if nothing has drawn or shuffled it away since.
                    knownTop =
                        case Dict.get side.player moment.entry.known.deckTop of
                            Nothing ->
                                []

                            Just cardId ->
                                upTo
                                    |> List.concatMap (\e -> e.enriched.action :: List.map .action e.enriched.details)
                                    |> List.filterMap
                                        (\a ->
                                            case a of
                                                Action.PutOnTop t ->
                                                    if t.card.id == cardId then
                                                        Just t.card.name

                                                    else
                                                        Nothing

                                                _ ->
                                                    Nothing
                                        )
                                    |> List.reverse
                                    |> List.take 1

                    -- The most copies of each card the player could see at any step so far (in hand, play, discard, Stadium).
                    everSeen =
                        let
                            conditions =
                                Main.computeConditions prepared.players (List.map .enriched upTo)

                            seenAt e =
                                let
                                    known =
                                        e.known

                                    players =
                                        prepared.players

                                    position =
                                        { red = sideOf known conditions players.red Nothing known.hand.red known.piles.deckRed known.piles.discardRed known.discard.red known.piles.prizesRed known.piles.buriedRed
                                        , blue = sideOf known conditions players.blue Nothing known.hand.blue known.piles.deckBlue known.piles.discardBlue known.discard.blue known.piles.prizesBlue known.piles.buriedBlue
                                        , stadium = known.stadiumCard |> Maybe.map (\st -> { player = st.player, card = st.card, otherHalves = st.others })
                                        }
                                in
                                Odds.seenCounts (Odds.chosenSide position player) position.stadium
                        in
                        upTo
                            |> List.foldl
                                (\e acc -> Dict.merge Dict.insert (\k a b -> Dict.insert k (max a b)) Dict.insert (seenAt e) acc Dict.empty)
                                Dict.empty
                in
                Encode.object
                    (( "position"
                     , Encode.object
                        [ ( "section", Encode.int req.section )
                        , ( "group", Encode.int req.group )
                        , ( "sectionTitle", Encode.string (sectionTitle prepared.replay req.section) )
                        ]
                     )
                        :: Odds.stateOf { position = moment.position, decklist = param req "decklist" Decode.string "", player = player, knownTop = knownTop, everSeen = everSeen }
                    )
            )


odds : Result String Scene -> Request -> Result String Value
odds scene req =
    scene
        |> Result.andThen
            (\moment ->
                let
                    facts =
                        factsOf req

                    asked =
                        { position = moment.position
                        , decklist = param req "decklist" Decode.string ""
                        , targets = param req "targets" (Decode.list Decode.string) []
                        , draws = param req "draws" (Decode.list Decode.int) [ 1, 2, 3, 5, 7, 10 ]
                        , player = optionalParam req "player" Decode.string
                        }
                in
                (if Odds.hasFacts facts then
                    Odds.drawOddsWithFacts { position = asked.position, decklist = asked.decklist, targets = asked.targets, draws = asked.draws, player = asked.player, facts = facts }

                 else
                    Odds.drawOdds asked
                )
                    |> Result.map
                        (\fields ->
                            Encode.object (moment.positionField :: fields)
                        )
            )


{-| What the rules forbid in a player's first turn, for the first two turns of a game ("" for the rest).
The first player (turn 1) cannot play a Supporter or attack; neither player can evolve on their own first turn. -}
turnRules : Replay.Replay -> Int -> String
turnRules replay index =
    case replay.sections |> List.drop index |> List.head of
        Just (Replay.TurnSection turn _) ->
            if turn.number == 1 then
                "first player's first turn: NO Supporter, NO attack, NO evolving"

            else if turn.number == 2 then
                "second player's first turn: no evolving (Supporter and attack are allowed)"

            else
                ""

        _ ->
            ""


-- LEGAL ACTIONS


type alias LegalStep =
    { turnInfo : Replay.Turn
    , cur : Entry
    , position : Position
    , turn : LegalActions.Turn
    , result : { options : List LegalActions.Option, notes : List String }
    , played : Maybe LegalActions.Played
    , listed : Maybe Bool
    , needs : List Action.CardRef
    }


{-| The legal options right BEFORE the step at `section`/`group` (so: the position after the step before it), the move
actually played there, and whether it is among the options (`Nothing` when the hand has cards the log does not show).
`facts` may be empty to learn only which cards are needed (`needs`). -}
legalStep : Prepared -> Dict.Dict String LegalActions.Facts -> Int -> Int -> Result String LegalStep
legalStep prepared facts section group =
    case List.drop section prepared.replay.sections |> List.head of
        Just (Replay.TurnSection turnInfo _) ->
            let
                entries =
                    prepared.entries

                index =
                    entries |> List.indexedMap Tuple.pair |> List.filter (\( _, e ) -> e.section == section && e.group == group) |> List.head |> Maybe.map Tuple.first
            in
            case index of
                Nothing ->
                    Err (missingStep prepared section group)

                Just 0 ->
                    Err "There is nothing before the first step of the game."

                Just i ->
                    let
                        thisTurnBefore =
                            entries |> List.filter (\e -> e.section == section && e.group < group)

                        startOfTurn =
                            entries |> List.filter (\e -> e.section < section) |> List.reverse |> List.head
                    in
                    Maybe.map2
                        (\cur prior ->
                            momentAt prepared prior.section prior.group
                                |> Result.map
                                    (\moment ->
                                        let
                                            position =
                                                moment.position

                                            turn =
                                                turnState facts prepared turnInfo thisTurnBefore (startOfTurn |> Maybe.map (instancesOf turnInfo.player) |> Maybe.withDefault [])

                                            result =
                                                LegalActions.legalActions facts turn position

                                            played =
                                                playedAt facts turnInfo.player cur.enriched.action
                                        in
                                        { turnInfo = turnInfo
                                        , cur = cur
                                        , position = position
                                        , turn = turn
                                        , result = result
                                        , played = played
                                        , listed =
                                            case played of
                                                Just p ->
                                                    if hiddenCards position turnInfo.player > 0 && List.member p.kind [ "attach", "bench", "evolve", "item", "supporter", "tool", "stadium" ] then
                                                        Nothing

                                                    else
                                                        Just (LegalActions.isListed result.options p)

                                                Nothing ->
                                                    Nothing
                                        , needs = uniqueCards (Position.cardRefs position ++ List.concatMap (\e -> stepCards e.enriched ++ topCards e.enriched.action) (thisTurnBefore ++ [ cur ]))
                                        }
                                    )
                        )
                        (List.drop i entries |> List.head)
                        (List.drop (i - 1) entries |> List.head)
                        |> Maybe.withDefault (Err "There is no step before that one.")

        _ ->
            Err ("Section " ++ String.fromInt section ++ " (" ++ sectionTitle prepared.replay section ++ ") is not a player's turn: legal actions are for a turn's steps.")


{-| What the player whose turn it is could do right BEFORE the step at `section`/`group`, and whether the move actually
played at that step is among the options. `cards` is the card data of the cards involved, as `parseCards` returns it, by card id. -}
legal : Prepared -> Request -> Result String Value
legal prepared req =
    let
        asked =
            Decode.decodeValue (Decode.field "cards" LegalActions.factsDecoder) req.params

        -- Without `cards` the answer is the list of cards whose data is needed (`needCards`); ask again with it.
        wantsCards =
            Result.toMaybe asked == Nothing
    in
    legalStep prepared (Result.withDefault Dict.empty asked) req.section req.group
        |> Result.map
            (\step ->
                if wantsCards then
                    Encode.object [ ( "needCards", Encode.list encodeCard step.needs ) ]

                else
                    Encode.object
                        ([ ( "position"
                           , Encode.object
                                [ ( "section", Encode.int req.section )
                                , ( "group", Encode.int req.group )
                                , ( "sectionTitle", Encode.string (sectionTitle prepared.replay req.section) )
                                , ( "note", Encode.string "The options are those right BEFORE this step (the board after the step before it)." )
                                ]
                           )
                         , ( "player", Encode.string step.turnInfo.player )
                         , ( "turn", encodeTurn step.turn )
                         , ( "options", Encode.list LegalActions.encodeOption step.result.options )
                         , ( "notes", Encode.list Encode.string step.result.notes )
                         , ( "stepPlayed", Encode.string step.cur.enriched.raw )
                         ]
                            ++ (case step.played of
                                    Just p ->
                                        [ ( "played"
                                          , Encode.object
                                                [ ( "move", LegalActions.encodePlayed p )
                                                , ( "listed", Maybe.map Encode.bool step.listed |> Maybe.withDefault Encode.null )
                                                ]
                                          )
                                        ]

                                    Nothing ->
                                        []
                               )
                        )
            )


{-| `review` with the options before each step: the steps from `from` to `to` that are a player's moves, each with a
line of what was possible (`?` marks what needs the card text checked), what was played and whether it was among them. -}
reviewOptions : Prepared -> Request -> Result String Value
reviewOptions prepared req =
    let
        asked =
            Decode.decodeValue (Decode.field "cards" LegalActions.factsDecoder) req.params

        facts =
            Result.withDefault Dict.empty asked

        from =
            param req "from" Decode.string ""

        maxSteps =
            param req "maxSteps" Decode.int 40
    in
    Result.map2 Tuple.pair (GameLog.parsePosition from) (GameLog.parsePosition (Maybe.withDefault from (optionalParam req "to" Decode.string)))
        |> Result.andThen
            (\( start, end ) ->
                let
                    startKey =
                        ( Tuple.first start, Maybe.withDefault 0 (Tuple.second start) )

                    endKey =
                        ( Tuple.first end, Maybe.withDefault 1000000000 (Tuple.second end) )

                    inRange e =
                        compare ( e.section, e.group ) startKey /= LT && compare ( e.section, e.group ) endKey /= GT

                    steps =
                        prepared.entries
                            |> List.filter inRange
                            |> List.filterMap (\e -> legalStep prepared facts e.section e.group |> Result.toMaybe)
                in
                if Result.toMaybe asked == Nothing then
                    Ok (Encode.object [ ( "needCards", Encode.list encodeCard (uniqueCards (List.concatMap .needs steps)) ) ])

                else
                    let
                        line s =
                            LegalActions.summary s.result.options
                                |> (\options ->
                                        String.padRight 6 ' ' (String.fromInt s.cur.section ++ "." ++ String.fromInt s.cur.group)
                                            ++ " "
                                            ++ s.turnInfo.player
                                            ++ " could: "
                                            ++ (if String.isEmpty options then "pass" else options ++ "; pass")
                                            ++ (case s.played of
                                                    Just p ->
                                                        "\n       played: " ++ playedText p ++ (case s.listed of
                                                            Just True -> " (listed)"
                                                            Just False -> " (NOT listed: tier-1 rules or card data missing)"
                                                            Nothing -> " (hand not fully known)")

                                                    Nothing ->
                                                        ""
                                               )
                                   )

                        shown =
                            List.take maxSteps moves

                        moves =
                            List.filter (\s -> s.played /= Nothing) steps
                    in
                    Ok
                        (textAnswer []
                            (String.join "\n"
                                ([ "Options before each move (tier 1, rules only; `?` = depends on card text, see legal_actions for details):" ]
                                    ++ List.map line shown
                                    ++ (if List.length moves > maxSteps then
                                            [ "(stopped after " ++ String.fromInt maxSteps ++ " steps; narrow the range)" ]

                                        else
                                            []
                                       )
                                )
                            )
                        )
            )


playedText : LegalActions.Played -> String
playedText p =
    String.join " " (p.kind :: List.filterMap identity [ p.card, Maybe.map (\t -> "→ " ++ t) p.target ])


{-| How many cards of a player's hand the log does not show (the opponent's hand, and cards the recorder drew without seeing them). -}
hiddenCards : Position -> String -> Int
hiddenCards position player =
    if player == position.red.player then
        position.red.hand.unknown

    else
        position.blue.hand.unknown


{-| The cards a step's own move names (the ones whose kind decides what the move was). -}
topCards : Action.Action -> List Action.CardRef
topCards action =
    case action of
        Action.Attached x ->
            [ x.item ]

        Action.PlayedTrainer x ->
            [ x.card ]

        Action.UsedAttack x ->
            [ x.attacker.card ]

        _ ->
            []


{-| The instances of a player's Active and Benched Pokémon right after an entry. -}
instancesOf : String -> Entry -> List Int
instancesOf player entry =
    let
        known =
            entry.known

        slots =
            Maybe.withDefault [] (Maybe.map List.singleton (Instances.activeSlot known.instances player)) ++ Instances.benchSlots known.instances player
    in
    List.map .instance slots


turnState : Dict.Dict String LegalActions.Facts -> Prepared -> Replay.Turn -> List Entry -> List Int -> LegalActions.Turn
turnState facts prepared turnInfo steps atStart =
    let
        firstPlayer =
            prepared.replay.sections
                |> List.filterMap
                    (\s ->
                        case s of
                            Replay.TurnSection t _ ->
                                if t.number == 1 then
                                    Just t.player

                                else
                                    Nothing

                            _ ->
                                Nothing
                    )
                |> List.head
                |> Maybe.withDefault turnInfo.player

        subtype name card =
            Dict.get card.id facts |> Maybe.map (\f -> List.member name f.subtypes) |> Maybe.withDefault False

        category name card =
            Dict.get card.id facts |> Maybe.map (\f -> f.category == name) |> Maybe.withDefault False

        topLevel =
            List.map (\e -> e.enriched.action) steps

        used test =
            List.any test topLevel

        mine player =
            player == turnInfo.player

        attachedEnergy action =
            case action of
                Action.Attached x ->
                    mine x.player && category "energy" x.item

                _ ->
                    False

        playedSupporter action =
            case action of
                Action.PlayedTrainer x ->
                    mine x.player && subtype "Supporter" x.card

                _ ->
                    False

        playedStadium action =
            case action of
                Action.PlayedStadium x ->
                    mine x.player

                _ ->
                    False

        retreated action =
            case action of
                Action.Retreated x ->
                    mine x.player

                _ ->
                    False

        attacked action =
            case action of
                Action.UsedAttack x ->
                    mine x.attacker.player && isAttackName facts x.attacker.card x.move

                _ ->
                    False
    in
    { player = turnInfo.player
    , number = turnInfo.number
    , firstPlayer = firstPlayer
    , energyAttached = used attachedEnergy
    , supporterPlayed = used playedSupporter
    , stadiumPlayed = used playedStadium
    , retreated = used retreated
    , attacked = used attacked
    , evolved =
        steps
            |> List.concatMap (\e -> allActions e.enriched)
            |> List.filterMap
                (\a ->
                    case a of
                        Action.Evolved x ->
                            x.instance

                        _ ->
                            Nothing
                )
    , inPlayAtStart = atStart
    }


{-| Whether a move name is one of the card's attacks (the log says "used" for Abilities too). -}
isAttackName : Dict.Dict String LegalActions.Facts -> Action.CardRef -> String -> Bool
isAttackName facts card move =
    Dict.get card.id facts |> Maybe.map (\f -> List.any (\a -> a.name == move) f.attacks) |> Maybe.withDefault False


{-| The step's own move (not the effects it caused) in the terms of an option, when it is one of those. -}
playedAt : Dict.Dict String LegalActions.Facts -> String -> Action.Action -> Maybe LegalActions.Played
playedAt facts player action =
    let
        subtypeOf card =
            Dict.get card.id facts |> Maybe.map .subtypes |> Maybe.withDefault []

        categoryOf card =
            Dict.get card.id facts |> Maybe.map .category |> Maybe.withDefault ""

        played kind card target =
            Just { kind = kind, card = card, target = target }
    in
    case action of
        Action.Attached x ->
            if x.player /= player then
                Nothing

            else if categoryOf x.item == "energy" then
                played "attach" (Just x.item.name) (Just x.target.card.name)

            else if List.member "Tool" (subtypeOf x.item) then
                played "tool" (Just x.item.name) (Just x.target.card.name)

            else
                Nothing

        Action.PlayedPokemon x ->
            if x.player /= player || x.position /= Action.BenchSpot then
                Nothing

            else if Dict.get x.card.id facts |> Maybe.andThen .evolvesFrom |> (/=) Nothing then
                -- An evolution card put on the Bench was put there by an Ability (some work from the hand).
                played "ability" Nothing Nothing

            else
                played "bench" (Just x.card.name) Nothing

        Action.Evolved x ->
            if x.player == player then
                played "evolve" (Just x.to.name) (Just x.from.name)

            else
                Nothing

        Action.PlayedStadium x ->
            if x.player == player then
                played "stadium" (Just x.card.name) Nothing

            else
                Nothing

        Action.PlayedTrainer x ->
            if x.player /= player then
                Nothing

            else if List.member "Supporter" (subtypeOf x.card) then
                played "supporter" (Just x.card.name) Nothing

            else if List.member "Item" (subtypeOf x.card) then
                played "item" (Just x.card.name) Nothing

            else
                Nothing

        Action.Retreated x ->
            if x.player == player then
                played "retreat" (Just x.card.name) Nothing

            else
                Nothing

        Action.UsedAttack x ->
            if x.attacker.player /= player then
                Nothing

            else if isAttackName facts x.attacker.card x.move then
                played "attack" (Just x.move) Nothing

            else if Dict.get x.attacker.card.id facts |> Maybe.map (\f -> List.any (\a -> a.name == x.move) f.abilities) |> Maybe.withDefault False then
                -- The log says "used" for Abilities too.
                played "ability" (Just x.move) Nothing

            else
                -- Neither an attack nor an Ability of the card: one given to it by another card (a Tool, say).
                played "effect" Nothing Nothing

        Action.TurnEnded x ->
            if x.player == player then
                played "pass" Nothing Nothing

            else
                Nothing

        _ ->
            Nothing


encodeTurn : LegalActions.Turn -> Value
encodeTurn turn =
    Encode.object
        [ ( "player", Encode.string turn.player )
        , ( "number", Encode.int turn.number )
        , ( "firstPlayer", Encode.string turn.firstPlayer )
        , ( "alreadyThisTurn"
          , Encode.object
                [ ( "energyAttached", Encode.bool turn.energyAttached )
                , ( "supporterPlayed", Encode.bool turn.supporterPlayed )
                , ( "stadiumPlayed", Encode.bool turn.stadiumPlayed )
                , ( "retreated", Encode.bool turn.retreated )
                , ( "attacked", Encode.bool turn.attacked )
                ]
          )
        , ( "stillAllowedThisTurn", Encode.list Encode.string (PlanCheck.remaining turn) )
        ]


sectionTitle : Replay.Replay -> Int -> String
sectionTitle replay index =
    case replay.sections |> List.drop index |> List.head of
        Just (Replay.SetupSection _) ->
            "Setup"

        Just (Replay.TurnSection turn _) ->
            "Turn " ++ String.fromInt turn.number ++ " — " ++ turn.player

        Just (Replay.CheckupSection _) ->
            "Pokémon Checkup"

        Just (Replay.ResultSection result) ->
            "Result: " ++ result.winner ++ " won (" ++ result.reason ++ ")"

        Nothing ->
            ""


{-| The step itself: its log lines, where each card went, and anything the
viewer is unsure about. -}
encodeStep : Action.ActionGroup -> Value
encodeStep group =
    Encode.object
        [ ( "lines", Encode.list Encode.string (stepLines group) )
        , ( "moves", Encode.list encodeMove group.moves )
        , ( "problems"
          , Encode.list
                (\p -> Encode.object [ ( "line", Encode.int p.line ), ( "message", Encode.string p.message ) ])
                group.problems
          )
        , ( "ambiguities", Encode.list encodeChoicePoint group.choicePoints )
        ]


{-| The step's log lines as the log shows them: the top line, then its detail
lines ("- ...") and their bullets ("  • ..."). -}
stepLines : Action.ActionGroup -> List String
stepLines group =
    group.raw
        :: List.concatMap
            (\detail ->
                ("- " ++ detail.raw)
                    :: List.map (\bullet -> "   • " ++ bullet.raw) detail.bullets
            )
            group.details


{-| Every action in a step: its own, its details' and their bullets'. -}
allActions : Action.ActionGroup -> List Action.Action
allActions group =
    group.action
        :: List.concatMap (\detail -> detail.action :: List.map .action detail.bullets) group.details


{-| Short tags for what matters in a step, to find it again in a long game. -}
markers : Action.ActionGroup -> List String
markers group =
    let
        tag action =
            case action of
                Action.UsedAttack a ->
                    Just
                        -- The log says "used" for attacks and Abilities alike.
                        ("used "
                            ++ a.move
                            ++ (case a.target of
                                    Just t ->
                                        " (" ++ String.fromInt t.damage ++ " damage)"

                                    Nothing ->
                                        ""
                               )
                        )

                Action.KnockedOut p ->
                    Just ("KO " ++ p.pokemon.card.name)

                Action.TookPrize p ->
                    Just ("prize x" ++ String.fromInt p.count)

                Action.PlayedStadium c ->
                    Just ("stadium " ++ c.card.name)

                Action.Evolved e ->
                    Just ("evolve " ++ e.to.name)

                Action.Retreated r ->
                    Just ("retreat " ++ r.card.name)

                _ ->
                    Nothing
    in
    List.filterMap tag (allActions group)
        ++ (if List.isEmpty group.problems then
                []

            else
                [ "problem" ]
           )


{-| The whole game as sections of steps, for the readable views (see `GameLog`). -}
gameLog : Prepared -> GameLog.Log
gameLog prepared =
    let
        -- Each step with what was known before it, to tell what the step changed.
        withBefore =
            List.map2 Tuple.pair (Main.emptyKnown :: List.map .known prepared.entries) prepared.entries
    in
    { sections =
        List.range 0 (List.length prepared.replay.sections - 1)
            |> List.map
                (\index ->
                    { index = index
                    , title =
                        sectionTitle prepared.replay index
                            ++ (case turnRules prepared.replay index of
                                    "" ->
                                        ""

                                    rules ->
                                        " [" ++ rules ++ "]"
                               )
                    , steps =
                        withBefore
                            |> List.filter (\( _, e ) -> e.section == index)
                            |> List.map
                                (\( before, e ) ->
                                    { group = e.group
                                    , lines = stepLines e.enriched
                                    , markers = markers e.enriched
                                    , moves = List.map gameLogMove e.enriched.moves
                                    , damage = damageChanges before e.known
                                    , counts = countsOf prepared.players e.known
                                    , problems = List.map .message e.enriched.problems
                                    , ambiguities = List.length e.enriched.choicePoints
                                    }
                                )
                    }
                )
    }


gameLogMove : Action.Move -> GameLog.Move
gameLogMove move =
    { player = move.player
    , cards = List.map .name move.cards
    , count = move.count
    , from = zoneName move.from
    , to = zoneName move.to
    , inferred = move.inferred
    }


{-| How each Pokémon's damage changed in a step: its name, the change and the damage it has now.
A Pokémon that left play shows the damage it lost. -}
damageChanges : Known -> Known -> List GameLog.DamageChange
damageChanges before after =
    let
        name iid =
            case Instances.cardOf after.instances iid of
                Just card ->
                    card.name

                Nothing ->
                    Instances.cardOf before.instances iid |> Maybe.map .name |> Maybe.withDefault "?"

        total iid =
            Dict.get iid after.damage |> Maybe.withDefault 0
    in
    Dict.keys (Dict.union before.damage after.damage)
        |> List.filterMap
            (\iid ->
                let
                    delta =
                        total iid - (Dict.get iid before.damage |> Maybe.withDefault 0)
                in
                if delta == 0 then
                    Nothing

                else
                    Just { pokemon = name iid, delta = delta, total = total iid }
            )


{-| Hand, deck, discard and Prize counts of both players after a step. -}
countsOf : Replay.Players -> Known -> List ( String, GameLog.Counts )
countsOf players known =
    let
        side hand deck discard prizes =
            { hand = List.length hand, deck = deck, discard = discard, prizes = prizes }
    in
    [ ( players.red, side known.hand.red known.piles.deckRed known.piles.discardRed known.piles.prizesRed )
    , ( players.blue, side known.hand.blue known.piles.deckBlue known.piles.discardBlue known.piles.prizesBlue )
    ]


encodeMove : Action.Move -> Value
encodeMove move =
    Encode.object
        [ ( "player", Encode.string move.player )
        , ( "cards", Encode.list encodeCard move.cards )
        , ( "count", Encode.int move.count )
        , ( "from", Encode.string (zoneName move.from) )
        , ( "to", Encode.string (zoneName move.to) )
        , ( "inferred", Encode.bool move.inferred )
        ]


zoneName : Action.Zone -> String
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
            "under a Pokémon"

        Action.ZStadium ->
            "stadium"

        Action.ZUnknown ->
            "unknown"


encodeChoicePoint : Action.ChoicePoint -> Value
encodeChoicePoint point =
    Encode.object
        [ ( "line", Encode.int point.line )
        , ( "player", Encode.string point.player )
        , ( "card", encodeCard point.card )
        , ( "question", Encode.string point.label )
        , ( "options", Encode.list (\c -> Encode.object [ ( "instance", Encode.int c.instance ), ( "slot", Encode.string c.slot ) ]) point.candidates )
        , ( "assumed", Encode.int point.chosen )
        , ( "decidedByUser", Encode.bool point.decided )
        ]


encodeCard : Action.CardRef -> Value
encodeCard card =
    Encode.object [ ( "id", Encode.string card.id ), ( "name", Encode.string card.name ) ]


-- TUTORING: cards fetched by choice


type alias Tutoring =
    { section : Int
    , group : Int
    , player : String
    , source : String
    , kind : String
    , count : Int
    , cards : List String
    , disrupted : List String
    }


type alias SourceCard =
    { rule : Maybe String
    , moves : List ( String, String )
    }


sourceDecoder : Decoder (Dict.Dict String SourceCard)
sourceDecoder =
    let
        moveList field =
            Decode.oneOf
                [ Decode.field field
                    (Decode.list
                        (Decode.map2 Tuple.pair
                            (Decode.field "name" Decode.string)
                            (Decode.oneOf [ Decode.field "text" Decode.string, Decode.succeed "" ])
                        )
                    )
                , Decode.succeed []
                ]
    in
    Decode.dict
        (Decode.map3 (\rule attacks abilities -> { rule = rule, moves = attacks ++ abilities })
            (Decode.oneOf [ Decode.field "rule" (Decode.nullable Decode.string), Decode.succeed Nothing ])
            (moveList "attacks")
            (moveList "abilities")
        )


{-| The card and the text of what a step's own move did: a Trainer's rule text, or the text of the attack or Ability used. -}
stepSource : Dict.Dict String SourceCard -> Action.Action -> Maybe ( Action.CardRef, String, String )
stepSource sources action =
    case action of
        Action.PlayedTrainer x ->
            Just ( x.card, x.card.name, Dict.get x.card.id sources |> Maybe.andThen .rule |> Maybe.withDefault "" )

        Action.UsedAttack x ->
            Just
                ( x.attacker.card
                , x.move
                , Dict.get x.attacker.card.id sources
                    |> Maybe.map .moves
                    |> Maybe.andThen (List.filter (\( n, _ ) -> n == x.move) >> List.head)
                    |> Maybe.map Tuple.second
                    |> Maybe.withDefault ""
                )

        _ ->
            Nothing


{-| Which kind of choice the text gives: it searches the deck, or lets the player take from the top cards. -}
searchKind : String -> Maybe String
searchKind text =
    let
        lower =
            String.toLower text
    in
    if String.contains "search your deck" lower then
        Just "search"

    else if String.contains "look at the top" lower && String.contains "hand" lower then
        Just "look-at-top"

    else
        Nothing


{-| Cards a player took from their deck into their hand BY CHOICE up to a step (the card text says search), with what the
log shows of them and later steps that may have emptied that hand. `sources` may be empty to learn which cards are needed. -}
tutoring : Prepared -> Dict.Dict String SourceCard -> Int -> Int -> ( List Action.CardRef, List Tutoring )
tutoring prepared sources section group =
    let
        upTo =
            prepared.entries |> List.filter (\e -> compare ( e.section, e.group ) ( section, group ) /= GT)

        playerOf e =
            case List.drop e.section prepared.replay.sections |> List.head of
                Just (Replay.TurnSection t _) ->
                    Just t.player

                _ ->
                    Nothing

        toHand player e =
            List.filter (\m -> m.player == player && m.from == Action.ZDeck && m.to == Action.ZHand) e.enriched.moves

        candidates =
            upTo
                |> List.filterMap
                    (\e ->
                        playerOf e
                            |> Maybe.andThen
                                (\player ->
                                    if List.isEmpty (toHand player e) then
                                        Nothing

                                    else
                                        stepSource sources e.enriched.action |> Maybe.map (\s -> ( e, player, s ))
                                )
                    )

        later e player =
            upTo
                |> List.filter (\x -> compare ( x.section, x.group ) ( e.section, e.group ) == GT)
                |> List.filterMap
                    (\x ->
                        let
                            mine =
                                List.filter (\m -> m.player == player && m.from == Action.ZHand) x.enriched.moves

                            into target =
                                mine |> List.filter (\m -> m.to == target) |> List.map .count |> List.sum

                            shuffled =
                                into Action.ZDeck

                            thrown =
                                into Action.ZDiscard
                        in
                        if shuffled > 0 then
                            Just (String.fromInt x.section ++ "." ++ String.fromInt x.group ++ ": " ++ String.fromInt shuffled ++ " card(s) from the hand shuffled into the deck")

                        else if thrown >= 3 then
                            Just (String.fromInt x.section ++ "." ++ String.fromInt x.group ++ ": " ++ String.fromInt thrown ++ " card(s) discarded from the hand")

                        else
                            Nothing
                    )
    in
    ( candidates |> List.map (\( _, _, ( card, _, _ ) ) -> card) |> uniqueCards
    , candidates
        |> List.filterMap
            (\( e, player, ( _, name, text ) ) ->
                searchKind text
                    |> Maybe.map
                        (\kind ->
                            let
                                moves =
                                    toHand player e
                            in
                            { section = e.section
                            , group = e.group
                            , player = player
                            , source = name
                            , kind = kind
                            , count = List.sum (List.map .count moves)
                            , cards = List.concatMap (\m -> List.map .name m.cards) moves
                            , disrupted = later e player
                            }
                        )
            )
    )


encodeTutoring : Tutoring -> Value
encodeTutoring t =
    Encode.object
        ([ ( "position", Encode.string (String.fromInt t.section ++ "." ++ String.fromInt t.group) )
         , ( "player", Encode.string t.player )
         , ( "source", Encode.string t.source )
         , ( "kind", Encode.string t.kind )
         , ( "count", Encode.int t.count )
         , ( "cards"
           , if List.length t.cards == t.count then
                Encode.list Encode.string t.cards

             else
                Encode.null
           )
         ]
            ++ (if List.isEmpty t.disrupted then
                    []

                else
                    [ ( "possiblyDisruptedBy", Encode.list Encode.string t.disrupted ) ]
               )
        )


tutoringAnswer : Prepared -> Request -> Result String Value
tutoringAnswer prepared req =
    case Decode.decodeValue (Decode.field "cards" sourceDecoder) req.params of
        Err _ ->
            Ok (Encode.object [ ( "needCards", Encode.list encodeCard (Tuple.first (tutoring prepared Dict.empty req.section req.group)) ) ])

        Ok sources ->
            Ok (Encode.object [ ( "tutoring", Encode.list encodeTutoring (Tuple.second (tutoring prepared sources req.section req.group)) ) ])


{-| The line under a step of a review that took cards by choice. -}
tutoringNote : Tutoring -> String
tutoringNote t =
    "SEARCH "
        ++ t.player
        ++ " chose by "
        ++ t.source
        ++ " ("
        ++ t.kind
        ++ "): "
        ++ (if List.length t.cards == t.count then
                String.join ", " t.cards

            else
                String.fromInt t.count ++ " card(s), not named in the log"
           )
        ++ (if List.isEmpty t.disrupted then
                ""

            else
                "; hand possibly disrupted later (" ++ String.join "; " t.disrupted ++ ")"
           )


{-| Two-phase like the replay versions: without `cards` the answer is `needCards`. -}
planFree : Request -> Result String Value
planFree req =
    let
        scene =
            Situation.fromDescription req.params

        needs =
            uniqueCards (Position.cardRefs scene.position)

        asked =
            Decode.decodeValue (Decode.field "cards" LegalActions.factsDecoder) req.params

        moves =
            param req "steps" Situation.moves []
    in
    case asked of
        Err _ ->
            Ok (Encode.object [ ( "needCards", Encode.list encodeCard needs ) ])

        Ok facts ->
            let
                results =
                    PlanCheck.check facts scene.turn scene.position moves
            in
            Ok
                (Encode.object
                    [ ( "valid", Encode.bool (List.all .ok results) )
                    , ( "steps", Encode.list encodePlanStep results )
                    , ( "note", Encode.string "The state is as described in the question, not read from a log: every flag (Energy attached, Supporter played, which Pokémon came in this turn) is what was given. Card effects are not executed." )
                    ]
                )


legalFree : Request -> Result String Value
legalFree req =
    let
        scene =
            Situation.fromDescription req.params

        asked =
            Decode.decodeValue (Decode.field "cards" LegalActions.factsDecoder) req.params
    in
    case asked of
        Err _ ->
            Ok (Encode.object [ ( "needCards", Encode.list encodeCard (uniqueCards (Position.cardRefs scene.position)) ) ])

        Ok facts ->
            let
                result =
                    LegalActions.legalActions facts scene.turn scene.position
            in
            Ok (Encode.object [ ( "options", Encode.list LegalActions.encodeOption result.options ), ( "notes", Encode.list Encode.string result.notes ) ])


-- PLAN CHECK


{-| Several moves in a row from the position before `section`/`group`: each is checked against what the earlier ones used up.
Two-phase like `legal`: without `cards` the answer is `needCards`. -}
planAnswer : Prepared -> Request -> Result String Value
planAnswer prepared req =
    let
        asked =
            Decode.decodeValue (Decode.field "cards" LegalActions.factsDecoder) req.params

        moves =
            param req
                "steps"
                (Decode.list
                    (Decode.map5 (\kind card target gains discards -> { move = { kind = kind, card = card, target = target }, gains = gains, discards = discards })
                        (Decode.field "kind" Decode.string)
                        (Decode.oneOf [ Decode.field "card" (Decode.nullable Decode.string), Decode.succeed Nothing ])
                        (Decode.oneOf [ Decode.field "target" (Decode.nullable Decode.string), Decode.succeed Nothing ])
                        (Decode.oneOf [ Decode.field "gains" (Decode.list Decode.string), Decode.succeed [] ])
                        (Decode.oneOf [ Decode.field "discards" (Decode.list Decode.string), Decode.succeed [] ])
                    )
                )
                []
    in
    legalStep prepared (Result.withDefault Dict.empty asked) req.section req.group
        |> Result.map
            (\step ->
                case asked of
                    Err _ ->
                        Encode.object [ ( "needCards", Encode.list encodeCard step.needs ) ]

                    Ok facts ->
                        let
                            results =
                                PlanCheck.check facts step.turn step.position moves

                            firstBad =
                                results |> List.filter (\r -> not r.ok) |> List.head
                        in
                        Encode.object
                            [ ( "player", Encode.string step.turnInfo.player )
                            , ( "startsBefore", Encode.string (String.fromInt req.section ++ "." ++ String.fromInt req.group) )
                            , ( "valid", Encode.bool (firstBad == Nothing) )
                            , ( "steps", Encode.list encodePlanStep results )
                            , ( "note", Encode.string "Each move is checked against what the earlier moves of the plan used up. Card effects are not executed: after an Item, Supporter or Ability the real hand and board may differ, so re-check with legal_actions on the real position when a later move depends on the effect." )
                            ]
            )


encodePlanStep : PlanCheck.Step -> Value
encodePlanStep s =
    Encode.object
        (List.filterMap identity
            [ Just ( "n", Encode.int s.index )
            , Just ( "move", LegalActions.encodePlayed s.move )
            , Just ( "ok", Encode.bool s.ok )
            , if s.ok then
                Just
                    ( "certainty"
                    , Encode.string
                        (case s.certainty of
                            LegalActions.Certain ->
                                "certain"

                            LegalActions.CheckCardText ->
                                "check-card-text"
                        )
                    )

              else
                Nothing
            , Maybe.map (\p -> ( "problem", Encode.string p )) s.problem
            , Just ( "stillAllowedAfter", Encode.list Encode.string s.remaining )
            , if List.isEmpty s.notes then
                Nothing

              else
                Just ( "notes", Encode.list Encode.string s.notes )
            ]
        )


-- DRAW CHAIN


chain : Result String Scene -> Request -> Result String Value
chain scene req =
    let
        or name decoder fallback =
            Decode.oneOf [ Decode.field name decoder, Decode.succeed fallback ]

        -- `atLeast` defaults to 1, or to 0 when only `atMost` is given ("none of this card": {atMost: 0}).
        need =
            or "atMost" (Decode.nullable Decode.int) Nothing
                |> Decode.andThen
                    (\atMost ->
                        Decode.map4 (\card atLeast zone depth -> { card = card, atLeast = atLeast, atMost = atMost, zone = zone, depth = depth })
                            (or "card" Decode.string "")
                            (or "atLeast" Decode.int (if atMost == Nothing then 1 else 0))
                            (or "zone" (Decode.oneOf [ Decode.string, Decode.list Decode.string |> Decode.map (String.join "+") ]) "hand")
                            (or "depth" Decode.int 1)
                    )

        action =
            Decode.succeed (\kind card count from to name pile -> { kind = kind, card = card, count = count, from = from, to = to, name = name, pile = pile })
                |> andMap (Decode.field "do" Decode.string)
                |> andMap (or "card" Decode.string "")
                |> andMap (Decode.oneOf [ Decode.field "count" Decode.int, Decode.field "by" Decode.int, Decode.succeed 1 ])
                |> andMap (or "from" Decode.string "")
                |> andMap (or "to" Decode.string "")
                |> andMap (or "name" Decode.string "")
                |> andMap (or "pile" Decode.string "")

        fetch =
            Decode.map2 (\card count -> { card = card, count = count })
                (Decode.field "card" Decode.string)
                (or "count" Decode.int 1)

        pileDecoder =
            Decode.map2 (\name cards -> { name = name, cards = cards })
                (Decode.field "name" Decode.string)
                (or "cards" (Decode.list fetch) [])

        limit =
            Decode.map2 (\name max -> { name = name, max = max })
                (Decode.field "name" Decode.string)
                (or "max" Decode.int 1)

        event =
            Decode.succeed (\label actions optional when repeat once limits -> { label = label, actions = actions, optional = optional, when = when, repeat = repeat, once = once, limits = limits })
                |> andMap (or "label" Decode.string "")
                |> andMap (or "actions" (Decode.list action) [])
                |> andMap (or "optional" Decode.bool False)
                |> andMap (or "when" (Decode.list need) [])
                |> andMap (or "repeat" Decode.int 1)
                |> andMap (or "once" Decode.bool False)
                |> andMap (or "limits" (Decode.list limit) [])

        alternative =
            Decode.map2 Tuple.pair (or "label" Decode.string "") (Decode.field "events" (Decode.list event))

        facts =
            factsOf req

        -- What to do when a chain is too big to follow exactly: estimate by sampling ("auto"), refuse ("never"), or always estimate.
        options =
            { simulate =
                case param req "simulate" Decode.string "auto" of
                    "never" ->
                        Chain.Never

                    "always" ->
                        Chain.Always

                    "bounds" ->
                        Chain.Bounds

                    _ ->
                        Chain.Auto
            , samples = param req "samples" Decode.int Chain.defaultOptions.samples
            , seed = param req "seed" Decode.int Chain.defaultOptions.seed
            , exactTransitions = param req "exact_transitions" Decode.int 3000000
            , maxBoundsWidth = param req "max_bounds_width" Decode.float Chain.defaultOptions.maxBoundsWidth
            , project = param req "project" Decode.bool True
            }

        alternatives =
            param req "alternatives" (Decode.list alternative) []

        -- Without alternatives: the one chain in "events".
        chains =
            if List.isEmpty alternatives then
                [ ( "", param req "events" (Decode.list event) [] ) ]

            else
                alternatives

        playerOf moment =
            { position = moment.position
            , decklist = param req "decklist" Decode.string ""
            , player = optionalParam req "player" Decode.string
            , goals = param req "goals" (Decode.list need) []
            , includeHand = param req "includeHand" Decode.bool True
            }
    in
    scene
        |> Result.andThen
            (\moment ->
                let
                    base =
                        playerOf moment

                    results =
                        chains
                            |> List.map
                                (\( label, events ) ->
                                    Odds.chainOddsWith options { position = base.position, decklist = base.decklist, player = base.player, events = events, limits = param req "limits" (Decode.list limit) [], piles = param req "piles" (Decode.list pileDecoder) [], goals = base.goals, includeHand = base.includeHand, facts = facts }
                                        |> Result.map (\r -> ( label, r ))
                                )

                    positionField =
                        moment.positionField
                in
                case List.foldr (Result.map2 (::)) (Ok []) results of
                    Err message ->
                        Err message

                    Ok [ ( _, only ) ] ->
                        if List.isEmpty alternatives then
                            Ok (Encode.object (positionField :: only.fields))

                        else
                            Ok (alternativesAnswer positionField [ ( "", only ) ])

                    Ok many ->
                        Ok (alternativesAnswer positionField many)
            )


{-| Several ways to play it side by side, and which gives the first goal the best chance. -}
alternativesAnswer : ( String, Value ) -> List ( String, { fields : List ( String, Value ), objective : Float, how : String } ) -> Value
alternativesAnswer positionField many =
    let
        best =
            many |> List.foldl (\( label, r ) acc -> case acc of
                    Just ( _, bestValue ) -> if r.objective > bestValue + 1.0e-12 then Just ( label, r.objective ) else acc
                    Nothing -> Just ( label, r.objective )) Nothing
    in
    Encode.object
        ([ positionField
         , ( "alternatives", Encode.list (\( label, r ) -> Encode.object (( "label", Encode.string label ) :: r.fields)) many )
         ]
            ++ (if List.any (\( _, r ) -> r.how == "simulated") many && List.length many > 1 then
                    [ ( "comparisonWarning"
                      , Encode.string "At least one alternative is `simulated` (a whole-chain estimate). Its choices are made by noisy playouts, so its chance can sit several points BELOW the best play (measured gaps of 1 to 4 points on Judge / Lillie's / Stamp chains) although its standardError is small, while the other alternatives may be exact or bounded. Do not rank alternatives by a difference smaller than about 5 points here: split the question or simplify the chain until every alternative is exact or bounded, then compare."
                      )
                    ]

                else
                    []
               )
            ++ [ ( "best"
                 , case best of
                    Just ( label, chance ) ->
                        Encode.object [ ( "label", Encode.string label ), ( "chanceOfFirstGoal", Encode.float chance ) ]

                    Nothing ->
                        Encode.null
                 )
               ]
        )


andMap : Decoder a -> Decoder (a -> b) -> Decoder b
andMap value fn =
    Decode.map2 (\f x -> f x) fn value
