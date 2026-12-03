module GameLogTest exposing (suite)

import Expect
import GameLog exposing (Counts, Log, Step)
import Test exposing (Test, describe, test)


counts : Int -> Int -> Counts
counts hand deck =
    { hand = hand, deck = deck, discard = 0, prizes = 6 }


step : Int -> List String -> List String -> Step
step group lines markers =
    { group = group
    , lines = lines
    , markers = markers
    , moves = []
    , damage = []
    , counts = [ ( "zosiu", counts 5 40 ), ( "Dummy", counts 7 40 ) ]
    , problems = []
    , ambiguities = 0
    }


log : Log
log =
    { sections =
        [ { index = 0
          , title = "Setup"
          , steps = [ step 0 [ "zosiu drew 7 cards for the opening hand." ] [] ]
          }
        , { index = 1
          , title = "Turn 1 — zosiu"
          , steps =
                [ step 0 [ "zosiu drew (sve_5) Basic Psychic Energy." ] []
                , { group = 1
                  , lines = [ "zosiu played (sv1_173) Energy Switch.", "- zosiu attached (sve_2) Basic Fire Energy." ]
                  , markers = [ "used Talon Hunt (150 damage)" ]
                  , moves = [ { player = "zosiu", cards = [ "Energy Switch" ], count = 1, from = "hand", to = "discard", inferred = False } ]
                  , damage = [ { pokemon = "Dragapult ex", delta = 150, total = 150 } ]
                  , counts = [ ( "zosiu", counts 4 40 ), ( "Dummy", counts 7 40 ) ]
                  , problems = [ "unknown card" ]
                  , ambiguities = 1
                  }
                , step 2 [ "zosiu ended their turn." ] []
                ]
          }
        ]
    }


suite : Test
suite =
    describe "GameLog"
        [ test "stripIds removes card ids and keeps names" <|
            \_ ->
                Expect.equal
                    [ "zosiu played Energy Switch.", "took 2 Basic Fire Energy", "(not an id) stays", "(a_b" ]
                    (List.map GameLog.stripIds [ "zosiu played (sv1_173) Energy Switch.", "took 2 (sve_2) Basic Fire Energy", "(not an id) stays", "(a_b" ])
        , test "timeline lists every step, highlights only the marked ones" <|
            \_ ->
                let
                    full =
                        GameLog.timeline { highlightsOnly = False, fromSection = 0, toSection = Nothing } log

                    marked =
                        GameLog.timeline { highlightsOnly = True, fromSection = 0, toSection = Nothing } log
                in
                Expect.all
                    [ \_ -> Expect.greaterThan (List.length (String.lines marked)) (List.length (String.lines full))
                    , \_ -> Expect.equal True (String.contains "{used Talon Hunt (150 damage)}" marked)
                    , \_ -> Expect.equal False (String.contains "(sv1_173)" full)
                    , \_ -> Expect.equal True (String.startsWith "## [1] Turn 1" (GameLog.timeline { highlightsOnly = False, fromSection = 1, toSection = Just 1 } log))
                    ]
                    ()
        , test "search finds steps by a line's text, with a position" <|
            \_ ->
                let
                    found =
                        GameLog.search { maxResults = 40 } "energy switch" log
                in
                Expect.equal ( 1, [ ( 1, 1 ) ], [ "zosiu played Energy Switch." ] )
                    ( found.steps
                    , List.map (\h -> ( h.section, h.group )) found.hits
                    , List.concatMap .matches found.hits
                    )
        , test "search says how many steps match and caps what it shows" <|
            \_ ->
                let
                    found =
                        GameLog.search { maxResults = 1 } "zosiu" log
                in
                Expect.equal ( 4, 1 ) ( found.steps, List.length found.hits )
        , test "range gives the text of sections and says when it cut" <|
            \_ ->
                let
                    whole =
                        GameLog.range { fromSection = 1, toSection = 1, maxLines = 300, ids = False } log

                    cut =
                        GameLog.range { fromSection = 0, toSection = 1, maxLines = 3, ids = False } log
                in
                Expect.all
                    [ \_ -> Expect.equal True (String.startsWith "## [1] Turn 1" whole)
                    , \_ -> Expect.equal False (String.contains "cut at step" whole)
                    , \_ -> Expect.equal True (String.contains "cut at step 1.0" cut)
                    , \_ -> Expect.equal True (String.contains "1.1    zosiu played (sv1_173)" (GameLog.range { fromSection = 1, toSection = 1, maxLines = 300, ids = True } log))
                    ]
                    ()
        , test "review shows a step's moves, damage and count changes, and only that step" <|
            \_ ->
                let
                    text =
                        GameLog.review { from = "1.1", to = Nothing, maxLines = 400, notes = [] } log |> Result.withDefault ""
                in
                Expect.all
                    [ \t -> Expect.equal True (String.contains "## [1] Turn 1" t)
                    , \t -> Expect.equal True (String.contains "1.1    zosiu played Energy Switch." t)
                    , \t -> Expect.equal True (String.contains "moves  zosiu: hand → discard: Energy Switch" t)
                    , \t -> Expect.equal True (String.contains "damage Dragapult ex +150 (now 150)" t)
                    , \t -> Expect.equal True (String.contains "counts zosiu: hand 4 (-1)" t)
                    , \t -> Expect.equal True (String.contains "PROBLEM unknown card" t)
                    , \t -> Expect.equal True (String.contains "ambiguous: 1 choice(s)" t)
                    , \t -> Expect.equal False (String.contains "1.2" t)
                    ]
                    text
        , test "review of a whole turn lists every step" <|
            \_ ->
                let
                    text =
                        GameLog.review { from = "1", to = Nothing, maxLines = 400, notes = [] } log |> Result.withDefault ""
                in
                Expect.equal [ True, True, True ] (List.map (\p -> String.contains p text) [ "1.0 ", "1.1 ", "1.2 " ])
        , test "a note goes under its own step only, and only inside the range" <|
            \_ ->
                let
                    notes =
                        [ ( ( 1, 1 ), "SEARCH a chose by X (search): Y" ), ( ( 1, 2 ), "SEARCH out of range" ) ]

                    lines range =
                        GameLog.review { from = range, to = Just range, maxLines = 400, notes = notes } log |> Result.withDefault "" |> String.lines

                    after =
                        lines "1.1" |> List.drop 1 |> List.filter (String.contains "SEARCH")
                in
                Expect.equal ( [ "       SEARCH a chose by X (search): Y" ], [] ) ( after, lines "1.1" |> List.filter (String.contains "out of range") )
        , test "review stops at the cap, saying where" <|
            \_ ->
                let
                    text =
                        GameLog.review { from = "0", to = Just "1", maxLines = 6, notes = [] } log |> Result.withDefault ""
                in
                Expect.equal True (String.contains "… cut before step 1.1" text)
        , test "review rejects a position it cannot read, and reports an empty range" <|
            \_ ->
                Expect.equal
                    ( True, Ok "No steps in that range." )
                    ( String.contains "not a position" (GameLog.review { from = "turn 7", to = Nothing, maxLines = 400, notes = [] } log |> Result.withDefault "")
                        || (GameLog.review { from = "turn 7", to = Nothing, maxLines = 400, notes = [] } log |> isErr)
                    , GameLog.review { from = "99", to = Nothing, maxLines = 400, notes = [] } log
                    )
        ]


isErr : Result e a -> Bool
isErr result =
    case result of
        Err _ ->
            True

        Ok _ ->
            False
