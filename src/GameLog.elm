module GameLog exposing
    ( Counts
    , DamageChange
    , Log
    , Move
    , Section
    , Step
    , encodeSearch
    , range
    , parsePosition
    , review
    , search
    , stripIds
    , timeline
    )

{-| Readable views of a whole game, for the MCP server: a timeline (one line per
step), a search (steps with a matching line), the log text of whole sections and
a step-by-step review of what each step changed.

The views work on plain data (`Log`) that `StateExport` builds from the enriched
replay, so they can be tested without a replay.

-}

import Json.Encode as Encode exposing (Value)


type alias Log =
    { sections : List Section }


type alias Section =
    { index : Int
    , title : String
    , steps : List Step
    }


type alias Step =
    { group : Int
    , lines : List String
    , markers : List String
    , moves : List Move
    , damage : List DamageChange
    , -- Per player, in a fixed order.
      counts : List ( String, Counts )
    , problems : List String
    , ambiguities : Int
    }


type alias Move =
    { player : String
    , cards : List String
    , count : Int
    , from : String
    , to : String
    , inferred : Bool
    }


type alias DamageChange =
    { pokemon : String
    , delta : Int
    , total : Int
    }


type alias Counts =
    { hand : Int
    , deck : Int
    , discard : Int
    , prizes : Int
    }



-- TEXT HELPERS


{-| "(sv1_173) Energy Switch" -> "Energy Switch": ids cost tokens and say nothing a name does not. -}
stripIds : String -> String
stripIds text =
    case String.uncons text of
        Nothing ->
            ""

        Just ( '(', rest ) ->
            case String.split ")" rest of
                inside :: _ :: _ ->
                    if isCardId inside then
                        stripIds (String.trimLeft (String.dropLeft (String.length inside + 1) rest))

                    else
                        "(" ++ stripIds rest

                _ ->
                    "(" ++ stripIds rest

        Just ( c, rest ) ->
            String.cons c (stripIds rest)


{-| `set_number` as the log writes it: a set code without underscore, an underscore, then the rest. -}
isCardId : String -> Bool
isCardId text =
    case String.split "_" text of
        set :: rest :: more ->
            String.length set
                > 0
                && String.all (\c -> Char.isAlphaNum c && Char.toCode c < 128 || c == '-') set
                && String.length (String.join "_" (rest :: more))
                > 0
                && String.all (\c -> Char.isAlphaNum c && Char.toCode c < 128 || c == '-' || c == '_') (String.join "_" (rest :: more))

        _ ->
            False


positionText : Int -> Int -> String
positionText section group =
    String.fromInt section ++ "." ++ String.fromInt group


{-| The position as the first column of a line: "7.4" padded to six. -}
column : Int -> Int -> String
column section group =
    String.padRight 6 ' ' (positionText section group)


signed : Int -> String
signed n =
    if n > 0 then
        "+" ++ String.fromInt n

    else
        String.fromInt n


firstLine : Step -> String
firstLine step =
    List.head step.lines |> Maybe.withDefault ""



-- TIMELINE


timeline : { highlightsOnly : Bool, fromSection : Int, toSection : Maybe Int } -> Log -> String
timeline options log =
    let
        inRange s =
            s.index >= options.fromSection && (Maybe.map (\to -> s.index <= to) options.toSection |> Maybe.withDefault True)

        sectionLines s =
            let
                shown =
                    if options.highlightsOnly then
                        List.filter (\g -> not (List.isEmpty g.markers)) s.steps

                    else
                        s.steps

                stepLine g =
                    let
                        tags =
                            if List.isEmpty g.markers then
                                ""

                            else
                                "   {" ++ String.join "; " g.markers ++ "}"
                    in
                    positionText s.index g.group ++ "  " ++ stripIds (firstLine g) ++ tags
            in
            ("## [" ++ String.fromInt s.index ++ "] " ++ s.title ++ " (" ++ String.fromInt (List.length s.steps) ++ " steps)")
                :: List.map stepLine shown
    in
    log.sections
        |> List.filter inRange
        |> List.concatMap sectionLines
        |> String.join "\n"



-- SEARCH


type alias Hit =
    { section : Int
    , group : Int
    , title : String
    , step : String
    , matches : List String
    }


type alias Found =
    { query : String
    , steps : Int
    , hits : List Hit
    }


search : { maxResults : Int } -> String -> Log -> Found
search options query log =
    let
        needle =
            String.toLower query

        matching step =
            List.filter (\l -> String.contains needle (String.toLower (stripIds l)) || String.contains needle (String.toLower l)) step.lines

        all =
            log.sections
                |> List.concatMap
                    (\s ->
                        List.filterMap
                            (\g ->
                                case matching g of
                                    [] ->
                                        Nothing

                                    lines ->
                                        Just { section = s.index, group = g.group, title = s.title, step = stripIds (firstLine g), matches = List.map stripIds (List.take 3 lines) }
                            )
                            s.steps
                    )
    in
    { query = query, steps = List.length all, hits = List.take options.maxResults all }


encodeSearch : Found -> Value
encodeSearch found =
    Encode.object
        [ ( "query", Encode.string found.query )
        , ( "steps", Encode.int found.steps )
        , ( "shown", Encode.int (List.length found.hits) )
        , ( "hits"
          , Encode.list
                (\h ->
                    Encode.object
                        [ ( "position", Encode.string (positionText h.section h.group) )
                        , ( "section", Encode.int h.section )
                        , ( "group", Encode.int h.group )
                        , ( "title", Encode.string h.title )
                        , ( "step", Encode.string h.step )
                        , ( "matches", Encode.list Encode.string h.matches )
                        ]
                )
                found.hits
          )
        ]



-- RANGE


{-| Full text of whole sections, from `fromSection` to `toSection` inclusive, capped by lines. -}
range : { fromSection : Int, toSection : Int, maxLines : Int, ids : Bool } -> Log -> String
range options log =
    let
        render line =
            if options.ids then
                line

            else
                stripIds line

        -- Lines are added one at a time; the first one over the cap stops everything.
        addLine s g i line ( out, cut ) =
            case cut of
                Just _ ->
                    ( out, cut )

                Nothing ->
                    if List.length out >= options.maxLines then
                        ( out, Just (positionText s.index g.group) )

                    else
                        let
                            lead =
                                if i == 0 then
                                    column s.index g.group

                                else
                                    "      "
                        in
                        ( (lead ++ " " ++ render line) :: out, Nothing )

        addSection s state =
            case Tuple.second state of
                Just _ ->
                    state

                Nothing ->
                    List.foldl
                        (\g acc -> List.foldl (\( i, line ) -> addLine s g i line) acc (List.indexedMap Tuple.pair g.lines))
                        ( ("## [" ++ String.fromInt s.index ++ "] " ++ s.title) :: Tuple.first state, Nothing )
                        s.steps

        ( lines, cutAt ) =
            log.sections
                |> List.filter (\s -> s.index >= options.fromSection && s.index <= options.toSection)
                |> List.foldl addSection ( [], Nothing )
    in
    (List.reverse lines
        ++ (case cutAt of
                Just at ->
                    [ "… cut at step " ++ at ++ " (maxLines " ++ String.fromInt options.maxLines ++ "). Ask again from the next section or raise max_lines." ]

                Nothing ->
                    []
           )
    )
        |> String.join "\n"



-- REVIEW


{-| "7" (a whole section) or "7.4" (one step): `Err` with what to write instead. -}
parsePosition : String -> Result String ( Int, Maybe Int )
parsePosition text =
    let
        bad =
            Err ("\"" ++ text ++ "\" is not a position: use \"7\" (a turn) or \"7.4\" (one step), as the timeline shows them.")

        whole s =
            if not (String.isEmpty s) && String.all Char.isDigit s then
                String.toInt s

            else
                Nothing
    in
    case String.split "." (String.trim text) of
        [ s ] ->
            whole s |> Maybe.map (\n -> Ok ( n, Nothing )) |> Maybe.withDefault bad

        [ s, g ] ->
            Maybe.map2 (\a b -> Ok ( a, Just b )) (whole s) (whole g) |> Maybe.withDefault bad

        _ ->
            bad


sideChanges : String -> Counts -> Maybe Counts -> Maybe String
sideChanges name now before =
    let
        part key pick =
            let
                delta =
                    pick now - (Maybe.map pick before |> Maybe.withDefault (pick now))
            in
            if delta == 0 then
                Nothing

            else
                Just (key ++ " " ++ String.fromInt (pick now) ++ " (" ++ signed delta ++ ")")

        parts =
            List.filterMap identity [ part "hand" .hand, part "deck" .deck, part "discard" .discard, part "prizes" .prizes ]
    in
    if List.isEmpty parts then
        Nothing

    else
        Just (name ++ ": " ++ String.join ", " parts)


moveText : Move -> String
moveText m =
    let
        cards =
            String.join ", " m.cards

        what =
            if List.isEmpty m.cards then
                String.fromInt m.count ++ " card(s)"

            else if m.count > 1 && List.length m.cards == 1 then
                String.fromInt m.count ++ "× " ++ cards

            else
                cards
    in
    m.player ++ ": " ++ m.from ++ " → " ++ m.to ++ ": " ++ what ++ (if m.inferred then " (inferred)" else "")


type alias ReviewState =
    { out : List String
    , outCount : Int
    , prior : Maybe (List ( String, Counts ))
    , cutAt : Maybe String
    , steps : Int
    , titled : Maybe Int
    }


{-| Each step from `from` to `to` with what it changed: the log lines, where cards went, damage and the counts that moved.
A bare section runs from its first to its last step. `notes` are extra lines under the step at that (section, group). Output is capped at `maxLines` and says where it stopped. -}
review : { from : String, to : Maybe String, maxLines : Int, notes : List ( ( Int, Int ), String ) } -> Log -> Result String String
review options log =
    Result.map2 Tuple.pair (parsePosition options.from) (parsePosition (Maybe.withDefault options.from options.to))
        |> Result.map
            (\( start, end ) ->
                let
                    startKey =
                        ( Tuple.first start, Maybe.withDefault 0 (Tuple.second start) )

                    endKey =
                        ( Tuple.first end, Maybe.withDefault 1000000000 (Tuple.second end) )

                    steps =
                        List.concatMap (\s -> List.map (Tuple.pair s) s.steps) log.sections

                    visit ( s, g ) state =
                        let
                            key =
                                ( s.index, g.group )

                            skipped =
                                { state | prior = Just g.counts }
                        in
                        if compare key startKey == LT || compare key endKey == GT || state.cutAt /= Nothing then
                            skipped

                        else
                            let
                                lines =
                                    List.concat
                                        [ if state.titled /= Just s.index then
                                            [ "## [" ++ String.fromInt s.index ++ "] " ++ s.title ]

                                          else
                                            []
                                        , List.indexedMap
                                            (\i l ->
                                                (if i == 0 then
                                                    column s.index g.group

                                                 else
                                                    "      "
                                                )
                                                    ++ " "
                                                    ++ stripIds l
                                            )
                                            g.lines
                                        , List.map (\m -> "       moves  " ++ moveText m) g.moves
                                        , List.map (\d -> "       damage " ++ d.pokemon ++ " " ++ signed d.delta ++ " (now " ++ String.fromInt d.total ++ ")") g.damage
                                        , case List.filterMap (\( name, now ) -> sideChanges name now (state.prior |> Maybe.andThen (lookup name))) g.counts of
                                            [] ->
                                                []

                                            changes ->
                                                [ "       counts " ++ String.join " | " changes ]
                                        , List.map (\p -> "       PROBLEM " ++ p) g.problems
                                        , options.notes |> List.filter (\( at, _ ) -> at == key) |> List.map (\( _, note ) -> "       " ++ note)
                                        , if g.ambiguities > 0 then
                                            [ "       ambiguous: " ++ String.fromInt g.ambiguities ++ " choice(s) the viewer had to guess" ]

                                          else
                                            []
                                        ]
                            in
                            if state.outCount + List.length lines > options.maxLines && state.steps > 0 then
                                { skipped | cutAt = Just (positionText s.index g.group), titled = Just s.index }

                            else
                                { skipped
                                    | out = List.reverse lines ++ state.out
                                    , outCount = state.outCount + List.length lines
                                    , steps = state.steps + 1
                                    , titled = Just s.index
                                }

                    final =
                        List.foldl visit { out = [], outCount = 0, prior = Nothing, cutAt = Nothing, steps = 0, titled = Nothing } steps
                in
                List.reverse final.out
                    ++ (if final.steps == 0 then
                            [ "No steps in that range." ]

                        else
                            []
                       )
                    ++ (case final.cutAt of
                            Just at ->
                                [ "… cut before step " ++ at ++ " (maxLines " ++ String.fromInt options.maxLines ++ "). Ask again from " ++ at ++ " or raise max_lines." ]

                            Nothing ->
                                []
                       )
                    |> String.join "\n"
            )


lookup : String -> List ( String, a ) -> Maybe a
lookup name pairs =
    pairs |> List.filter (\( n, _ ) -> n == name) |> List.head |> Maybe.map Tuple.second
