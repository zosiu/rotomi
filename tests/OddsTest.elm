module OddsTest exposing (suite)

import Dict
import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Odds
import Position exposing (Card, Position)
import Test exposing (Test, describe, test)


close : Float -> Float -> Expect.Expectation
close expected actual =
    if abs (actual - expected) < 1.0e-4 then
        Expect.pass

    else
        Expect.fail (String.fromFloat actual ++ " is not " ++ String.fromFloat expected)


card : String -> Card
card name =
    { id = name, name = name }


position : { deck : Int, prizes : Int, hidden : Int, known : List String, discard : List String } -> Position
position spec =
    let
        side player =
            { player = player
            , active = Nothing
            , bench = []
            , hand = { known = List.map card spec.known, unknown = spec.hidden }
            , deck = spec.deck
            , discardCount = List.length spec.discard
            , discard = List.map card spec.discard
            , prizesLeft = spec.prizes
            , prizesTaken = []
            , buried = 0
            }
    in
    { red = side "me"
    , blue =
        { player = "them"
        , active = Nothing
        , bench = []
        , hand = { known = [], unknown = 7 }
        , deck = 30
        , discardCount = 0
        , discard = []
        , prizesLeft = 6
        , prizesTaken = []
        , buried = 0
        }
    , stadium = Nothing
    }


list : String
list =
    "4 Ultra Ball SVI 196\n56 Basic Fire Energy SVE 2"


odds : Position -> String -> List String -> List Int -> Maybe String -> Result String Encode.Value
odds pos decklist targets draws player =
    Odds.drawOdds { position = pos, decklist = decklist, targets = targets, draws = draws, player = player }
        |> Result.map Encode.object


float : List String -> Decode.Decoder Float
float path =
    Decode.at path Decode.float


int : List String -> Decode.Decoder Int
int path =
    Decode.at path Decode.int


read : Decode.Decoder a -> Result String Encode.Value -> Result String a
read decoder result =
    result |> Result.andThen (Decode.decodeValue decoder >> Result.mapError Decode.errorToString)


hasWarning : String -> Result String Encode.Value -> Bool
hasWarning fragment result =
    case read (Decode.field "warnings" (Decode.list Decode.string)) result of
        Ok warnings ->
            List.any (String.contains fragment) warnings

        Err _ ->
            False


suite : Test
suite =
    describe "Odds"
        [ test "printsOf reads the set and number of each line" <|
                \_ ->
                    Odds.printsOf "Energy: 15\n10 Basic Fire Energy MEG 992\n4 Pikachu ex SVI 57\n2 Judge"
                        |> Dict.toList
                        |> Expect.equal [ ( Odds.nameKey "Basic Fire Energy", ( "MEG", "992" ) ), ( Odds.nameKey "Pikachu ex", ( "SVI", "57" ) ) ]

        , test "decklistLines keeps each print of the same card apart" <|
            \_ ->
                Odds.decklistLines "Trainer: 4\n2 Legendary Pyroduct MEG 130\n2 Legendary Pyroduct MEG 131\n3 Judge"
                    |> List.map (\l -> ( l.name, l.count, l.print ))
                    |> Expect.equal
                        [ ( "Legendary Pyroduct", 2, Just ( "MEG", "130" ) )
                        , ( "Legendary Pyroduct", 2, Just ( "MEG", "131" ) )
                        , ( "Judge", 3, Nothing )
                        ]

        , test "decklist: PTCG Live export lines, headers, comments and totals" <|
            \_ ->
                let
                    deck =
                        Odds.parseDecklist "Pokémon: 8\n4 Pikachu ex SVI 57\n4 Raichu SVI 58\n# note\nTrainer: 4\n4x Boss's Orders SVI 172\n\nTotal Cards: 16"
                in
                Expect.equal
                    ( [ { name = "Pikachu ex", count = 4 }, { name = "Raichu", count = 4 }, { name = "Boss's Orders", count = 4 } ], 12, [] )
                    ( deck.cards, deck.total, deck.unreadable )
        , test "decklist: one card on two lines is merged, unreadable lines are reported" <|
            \_ ->
                let
                    deck =
                        Odds.parseDecklist "2 Fire Energy SVE 2\n2 Basic Fire Energy\nsomething odd"
                in
                Expect.equal ( [ { name = "Fire Energy", count = 4 } ], [ "something odd" ] ) ( deck.cards, deck.unreadable )
        , test "hypergeometric known values" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.within (Expect.Absolute 1) 386206920 (Odds.choose 60 7)
                    , \_ -> close 0.3995 (1 - Odds.pmf 60 4 7 0)
                    , \_ -> close 1 (List.sum (List.map (Odds.pmf 60 4 7) [ 0, 1, 2, 3, 4 ]))
                    ]
                    ()
        , test "odds subtract the seen cards by name and use deck + prizes as the pool" <|
            \_ ->
                let
                    result =
                        odds (position { deck = 52, prizes = 6, hidden = 0, known = [ "Ultra Ball" ], discard = [ "Fire Energy" ] }) list [ "Ultra Ball" ] [ 1, 3 ] Nothing

                    at path =
                        Decode.at ("results" :: "Ultra Ball" :: path)
                in
                Expect.all
                    [ \_ -> Expect.equal (Ok 58) (read (int [ "pool", "size" ]) result)
                    , \_ -> Expect.equal (Ok 3) (read (at [ "copiesUnseen" ] Decode.int) result)
                    , \_ -> read (at [ "byDraws" ] (Decode.index 0 (Decode.field "atLeastOne" Decode.float))) result |> Result.map (\x -> close (3 / 58) x) |> Result.withDefault (Expect.fail "no atLeastOne")
                    , \_ -> read (at [ "byDraws" ] (Decode.index 1 (Decode.field "expectedCopies" Decode.float))) result |> Result.map (\x -> close (9 / 58) x) |> Result.withDefault (Expect.fail "no expectedCopies")
                    , \_ -> Expect.equal False (hasWarning "" result)
                    , \_ -> read (at [ "prizes", "allCopiesInPrizes" ] Decode.float) result |> Result.map (\x -> close (Odds.choose 6 3 / Odds.choose 58 3) x) |> Result.withDefault (Expect.fail "no prizes")
                    ]
                    ()
        , test "a pool that does not match the game is warned about, not hidden" <|
            \_ ->
                Expect.equal True
                    (hasWarning "deck 40 + prizes 6"
                        (odds (position { deck = 40, prizes = 6, hidden = 0, known = [ "Ultra Ball" ], discard = [] }) list [ "Ultra Ball" ] [ 1 ] Nothing)
                    )
        , test "a seen card that is not in the decklist is warned about" <|
            \_ ->
                Expect.equal True
                    (hasWarning "Nest Ball"
                        (odds (position { deck = 52, prizes = 6, hidden = 0, known = [ "Nest Ball" ], discard = [] }) list [ "Ultra Ball" ] [ 1 ] Nothing)
                    )
        , test "a target not in the list is reported, and `A|B` means any of those" <|
            \_ ->
                let
                    result =
                        odds (position { deck = 52, prizes = 6, hidden = 0, known = [ "Ultra Ball", "Ultra Ball" ], discard = [] })
                            "2 Ultra Ball\n2 Nest Ball\n56 Fire Energy"
                            [ "Ultra Ball|Nest Ball", "Boss's Orders" ]
                            [ 1 ]
                            Nothing
                in
                Expect.equal
                    ( Ok 2, Ok [ "Boss's Orders" ], Ok 0 )
                    ( read (Decode.at [ "results", "Ultra Ball|Nest Ball", "copiesUnseen" ] Decode.int) result
                    , read (Decode.at [ "results", "Boss's Orders", "notInDecklist" ] (Decode.list Decode.string)) result
                    , read (Decode.at [ "results", "Boss's Orders", "copiesUnseen" ] Decode.int) result
                    )
        , test "the opponent's hidden hand is part of the pool" <|
            \_ ->
                let
                    result =
                        odds (position { deck = 30, prizes = 6, hidden = 0, known = [], discard = [] }) list [ "Ultra Ball" ] [ 1 ] (Just "blue")
                in
                Expect.equal ( Ok 43, Ok 7 ) ( read (int [ "pool", "size" ]) result, read (int [ "pool", "hiddenHand" ]) result )
        , test "an empty decklist is an error" <|
            \_ ->
                Expect.equal (Err "The decklist has no card lines (expected lines like `4 Boss's Orders`).")
                    (odds (position { deck = 1, prizes = 6, hidden = 0, known = [], discard = [] }) "" [ "X" ] [ 1 ] Nothing)
        ]
