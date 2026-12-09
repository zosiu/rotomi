module ChainTest exposing (suite)

import Chain exposing (Action(..), Condition, End(..), Event, Place(..), Zone(..))
import Dict
import Expect
import Test exposing (Test, describe, test)


event : List Action -> Event
event actions =
    { label = "", when = [], consumes = [], actions = actions, optional = False, once = False, slots = [] }


draw : Int -> Event
draw n =
    event [ Reveal FromTop n, Rest PHand ]


move : String -> Place -> Place -> Action
move name from to =
    Move { names = [ name ], count = 1, from = from, to = to }


need : String -> Zone -> Int -> Condition
need name zone atLeast =
    { names = [ name ], atLeast = atLeast, atMost = Nothing, zone = zone, depth = 0 }


inHand : String -> Int -> Condition
inHand name atLeast =
    need name InHand atLeast


close : Float -> Float -> Expect.Expectation
close expected actual =
    Expect.within (Expect.Absolute 1.0e-9) expected actual


noFacts : Chain.Region
noFacts =
    { has = [], forbid = [] }


type alias Setup =
    { pool : Int, prizes : Int, unseen : List ( String, Int ), sure : List ( String, Int ), prized : List ( String, Int ), top : List String, bottom : List String, topRegion : Chain.Region, bottomRegion : Chain.Region, hand : List ( String, Int ), board : List ( String, Int ), handSize : Int }


setup : Setup
setup =
    { pool = 60, prizes = 0, unseen = [], sure = [], prized = [], top = [], bottom = [], topRegion = noFacts, bottomRegion = noFacts, hand = [], board = [], handSize = 0 }


run : Setup -> List Event -> List Condition -> Result String Chain.Result_
run s events goals =
    Chain.run
        { pool = s.pool
        , prizes = s.prizes
        , unseen = Dict.fromList s.unseen
        , sure = Dict.fromList s.sure
        , prized = Dict.fromList s.prized
        , top = s.top
        , bottom = s.bottom
        , topRegion = s.topRegion
        , bottomRegion = s.bottomRegion
        , hand = Dict.fromList s.hand
        , board = Dict.fromList s.board
        , discard = Dict.empty
        , handSize = s.handSize
        , events = events
        , goals = goals
        , labels = Dict.empty
        }


goal : Result String Chain.Result_ -> Int -> Float
goal result index =
    case result of
        Ok r ->
            List.drop index r.goals |> List.head |> Maybe.withDefault -1

        Err _ ->
            -1


fired : Result String Chain.Result_ -> List Float
fired result =
    Result.map .fired result |> Result.withDefault []


suite : Test
suite =
    describe "Chain"
        [ test "one plain draw is the hypergeometric: at least 1 of 4 in the top 7 of 60" <|
            \_ ->
                let
                    r =
                        run { setup | unseen = [ ( "a", 4 ) ] } [ draw 7 ] [ inHand "a" 1 ]
                in
                close (1 - (List.product (List.map (\x -> toFloat (x - 4)) (List.range 54 60)) / List.product (List.map toFloat (List.range 54 60)))) (goal r 0)
        , test "an event that needs what the first draw hits happens half the time (2 of 4)" <|
            \_ ->
                let
                    r =
                        run { setup | pool = 4, unseen = [ ( "a", 2 ) ] } [ draw 1, { label = "", when = [ inHand "a" 1 ], consumes = [], actions = [ Reveal FromTop 1, Rest PHand ], optional = False, once = False, slots = [] } ] [ inHand "a" 2 ]
                in
                Expect.all [ \_ -> close 0.5 (fired r |> List.drop 1 |> List.head |> Maybe.withDefault -1), \_ -> close (1 / 6) (goal r 0) ] ()
        , test "the pool shrinks: one copy in a pool of 3, two single draws find it with probability 2/3" <|
            \_ ->
                close (2 / 3) (goal (run { setup | pool = 3, unseen = [ ( "a", 1 ) ] } [ draw 1, draw 1 ] [ inHand "a" 1 ]) 0)
        , test "using up a copy: one copy in hand allows the event once, not twice" <|
            \_ ->
                let
                    use =
                        { label = "", when = [], consumes = [ "a" ], actions = [ Reveal FromTop 1, Rest PHand ], optional = False, once = False, slots = [] }
                in
                Expect.equal [ 1, 0 ] (fired (run { setup | pool = 10, unseen = [ ( "a", 0 ) ], hand = [ ( "a", 1 ) ], handSize = 1 } [ use, use ] [ inHand "a" 1 ]))
        , test "once: an event with the same label happens at most once" <|
            \_ ->
                let
                    base =
                        draw 1

                    roar =
                        { base | label = "Roar", once = True }
                in
                Expect.equal [ 1, 0 ] (fired (run { setup | pool = 10, unseen = [ ( "a", 3 ) ] } [ roar, roar ] [ inHand "a" 1 ]))
        , test "optional + once: with no difference between playing now and later, it is played now" <|
            \_ ->
                let
                    base =
                        draw 1

                    free =
                        { base | label = "Free", optional = True, once = True, slots = [] }

                    r =
                        run { setup | pool = 10, unseen = [ ( "a", 3 ) ] } [ free, free ] [ inHand "a" 0 ]
                in
                Expect.equal [ 1, 0 ] (fired r)
        , test "a search finds the card unless every copy is a Prize card" <|
            \_ ->
                close 0.8 (goal (run { setup | pool = 10, prizes = 2, unseen = [ ( "a", 1 ) ] } [ event [ move "a" PDeck PHand ] ] [ inHand "a" 1 ]) 0)
        , test "with two copies the search fails only if both are prized: 1 - C(2,2)/C(10,2)" <|
            \_ ->
                close (1 - 1 / 45) (goal (run { setup | pool = 10, prizes = 2, unseen = [ ( "a", 2 ) ] } [ event [ move "a" PDeck PHand ] ] [ inHand "a" 1 ]) 0)
        , test "Ultra Ball: play it, discard 2 other cards, search a card, the deck is one smaller for the next draw" <|
            \_ ->
                let
                    ultraBall =
                        { label = ""
                        , when = [ inHand "ultra" 1, { names = [], atLeast = 3, atMost = Nothing, zone = HandSizeZ, depth = 0 } ]
                        , consumes = []
                        , actions = [ move "ultra" PHand PDiscard, DiscardAny 2, move "ray" PDeck PHand ]
                        , optional = False
                        , once = False
                        , slots = []
                        }

                    r =
                        run { setup | pool = 10, unseen = [ ( "ray", 1 ), ( "e", 3 ) ], hand = [ ( "ultra", 1 ) ], handSize = 4 } [ ultraBall, draw 2 ] [ inHand "ray" 1, inHand "e" 1 ]
                in
                -- the fetch is certain (no Prize cards), 9 cards are left with 3 Energy: P(>=1 Energy in 2) = 1 - C(6,2)/C(9,2)
                Expect.all [ \_ -> close 1 (goal r 0), \_ -> close (1 - 15 / 36) (goal r 1) ] ()
        , test "a condition on the hand size stops an event whose cost cannot be paid" <|
            \_ ->
                let
                    costly =
                        { label = "", when = [ { names = [], atLeast = 3, atMost = Nothing, zone = HandSizeZ, depth = 0 } ], consumes = [], actions = [ DiscardAny 2, move "ray" PDeck PHand ], optional = False, once = False, slots = [] }
                in
                Expect.equal [ 0 ] (fired (run { setup | pool = 10, unseen = [ ( "ray", 1 ) ], handSize = 2 } [ costly ] [ inHand "ray" 1 ]))
        , test "the board starts from the position and grows with what the chain puts there: 4 attached + 3 = 7" <|
            \_ ->
                let
                    attach =
                        event [ move "e" PHand PBoard ]

                    r =
                        run { setup | pool = 10, hand = [ ( "e", 3 ) ], handSize = 3, board = [ ( "e", 4 ) ] } [ attach, attach, attach ] [ need "e" OnBoard 7, need "e" OnBoard 8 ]
                in
                Expect.equal ( 1, 0 ) ( goal r 0, goal r 1 )
        , test "look at the top 4 and take a card: 2 of 10 copies, found with probability 2/3" <|
            \_ ->
                let
                    look =
                        event [ Reveal FromTop 4, move "a" PRevealed PHand, Rest PDeck ]

                    r =
                        run { setup | pool = 10, unseen = [ ( "a", 2 ) ] } [ look ] [ inHand "a" 1, inHand "a" 2 ]
                in
                Expect.all [ \_ -> close (2 / 3) (goal r 0), \_ -> close 0 (goal r 1) ] ()
        , test "put on the top, the next draw gets it; put on the bottom, it comes last" <|
            \_ ->
                let
                    -- everything in the deck is looked at; the card we follow goes to one end, the rest to the other
                    placed to =
                        event [ Reveal FromTop 3, move "a" PRevealed to, Rest (if to == PTop then PBottom else PTop) ]

                    afterDrawing n to =
                        run { setup | pool = 3, unseen = [ ( "a", 1 ) ] } [ placed to, draw n ] [ inHand "a" 1 ] |> (\r -> goal r 0)
                in
                Expect.equal [ 1, 0, 0, 1 ] [ afterDrawing 1 PTop, afterDrawing 1 PBottom, afterDrawing 2 PBottom, afterDrawing 3 PBottom ]
        , test "a shuffle forgets where the cards were put: the card is anywhere again (1 of 3)" <|
            \_ ->
                let
                    r =
                        run { setup | pool = 3, unseen = [ ( "a", 1 ) ] }
                            [ event [ Reveal FromTop 3, move "a" PRevealed PBottom, Rest PTop ], event [ Shuffle ], draw 1 ]
                            [ inHand "a" 1 ]
                in
                close (1 / 3) (goal r 0)
        , test "shuffling the hand into the deck: the held card is drawn again only by chance (4 of 10), and put cards are forgotten" <|
            \_ ->
                let
                    judge =
                        event [ ShuffleHand, Reveal FromTop 4, Rest PHand ]

                    held =
                        run { setup | pool = 9, hand = [ ( "a", 1 ) ], handSize = 1 } [ judge ] [ inHand "a" 1 ] |> (\r -> goal r 0)

                    -- the Roar put "b" on the bottom; after the hand reset it is among the 10 cards again (draw 10: certain)
                    forgotten =
                        run { setup | pool = 3, unseen = [ ( "b", 1 ) ], hand = [ ( "a", 1 ) ], handSize = 1 }
                            [ event [ Reveal FromTop 3, move "b" PRevealed PBottom, Rest PTop ], event [ ShuffleHand, Reveal FromTop 1, Rest PHand ] ]
                            [ inHand "b" 1 ]
                            |> (\r -> goal r 0)
                in
                Expect.all [ \_ -> close 0.4 held, \_ -> close 0.25 forgotten ] ()
        , test "events that use the same turn slot (one Supporter, one attachment) never both happen" <|
            \_ ->
                let
                    inSlot slot e =
                        { e | slots = [ slot ] }

                    chance events =
                        run { setup | pool = 10, unseen = [ ( "a", 1 ) ] } events [ inHand "a" 1 ] |> (\r -> goal r 0)
                in
                Expect.all
                    [ \_ -> close 0.2 (chance [ draw 1, draw 1 ])
                    , \_ -> close 0.1 (chance [ inSlot "supporter" (draw 1), inSlot "supporter" (draw 1) ])
                    , \_ -> close 0.2 (chance [ inSlot "supporter" (draw 1), inSlot "attach" (draw 1) ])
                    ]
                    ()
        , test "names that are always used together are merged: 8 names in 4 pairs fit under the limit of 6, with the same chance" <|
            \_ ->
                let
                    pair x y =
                        { names = [ x, y ], atLeast = 1, atMost = Nothing, zone = InHand, depth = 0 }

                    r =
                        run { setup | pool = 10, unseen = [ ( "a", 1 ), ( "b", 1 ), ( "c", 1 ), ( "d", 1 ), ( "e", 1 ), ( "f", 1 ), ( "g", 1 ), ( "h", 1 ) ] }
                            [ draw 2, { label = "", when = [ pair "c" "d", pair "e" "f", pair "g" "h" ], consumes = [], actions = [], optional = False, once = False, slots = [] } ]
                            [ pair "a" "b" ]

                    apart =
                        run { setup | pool = 10, unseen = [ ( "a", 1 ), ( "b", 1 ) ] } [ draw 2 ] [ pair "a" "b" ]
                in
                case ( r, apart ) of
                    ( Ok x, Ok y ) ->
                        Expect.all [ \_ -> close (17 / 45) (List.sum x.goals), \_ -> close (17 / 45) (List.sum y.goals) ] ()

                    ( Err message, _ ) ->
                        Expect.fail message

                    ( _, Err message ) ->
                        Expect.fail message
        , test "names that are used apart are not merged (7 names, one of them also asked alone)" <|
            \_ ->
                let
                    one x =
                        { names = [ x ], atLeast = 1, atMost = Nothing, zone = InHand, depth = 0 }

                    names7 =
                        [ "a", "b", "c", "d", "e", "f", "g" ]
                in
                case run { setup | pool = 10, unseen = List.map (\k -> ( k, 1 )) names7 } [ draw 2 ] (List.map one names7) of
                    Err message ->
                        Expect.equal True (String.contains "more than 6" message)

                    Ok _ ->
                        Expect.fail "expected the names error"
        , test "chances for the top and the bottom of the deck: unknown cards are anywhere, put ones are where they were put" <|
            \_ ->
                let
                    onTop depth =
                        { names = [ "a" ], atLeast = 1, atMost = Nothing, zone = TopOf, depth = depth }

                    atBottom =
                        { names = [ "a" ], atLeast = 1, atMost = Nothing, zone = BottomOf, depth = 1 }

                    unknown =
                        run { setup | pool = 10, unseen = [ ( "a", 1 ) ] } [ draw 0 ] [ onTop 3 ]

                    putOnBottom =
                        run { setup | pool = 10, unseen = [ ( "a", 1 ) ] } [ event [ Reveal FromTop 10, move "a" PRevealed PBottom, Rest PTop ] ] [ atBottom, onTop 9, onTop 10 ]
                in
                Expect.all
                    [ \_ -> close 0.3 (goal unknown 0)
                    , \_ -> close 1 (goal putOnBottom 0)
                    , \_ -> close 0 (goal putOnBottom 1)
                    , \_ -> close 1 (goal putOnBottom 2)
                    ]
                    ()
        , test "optimal choice: shuffle only when the other Energy was buried" <|
            \_ ->
                let
                    roar =
                        event [ Reveal FromTop 4, move "e" PRevealed PBoard, Rest PBottom ]

                    poffin =
                        { roar | label = "poffin", actions = [ Shuffle ], optional = True, once = False, slots = [] }

                    both =
                        run { setup | pool = 10, unseen = [ ( "e", 2 ) ] } [ roar, poffin, roar ] [ need "e" OnBoard 2 ]

                    never =
                        run { setup | pool = 10, unseen = [ ( "e", 2 ) ] } [ roar, roar ] [ need "e" OnBoard 2 ]

                    played =
                        case both of
                            Ok r ->
                                r.decisions |> List.concatMap .situations |> List.map .play

                            Err _ ->
                                []
                in
                Expect.all
                    [ \_ -> close (87.11111111111111 / 210) (goal both 0)
                    , \_ -> close (74.66666666666667 / 210) (goal never 0)
                    , \_ -> Expect.equal [ False, True ] (dedupe played |> List.sortBy (\b -> if b then 1 else 0))
                    ]
                    ()
        , test "Ultra Ball (discard 2, search a Pokemon, shuffle) is better before the Roars than between them" <|
            \_ ->
                let
                    roar =
                        event [ Reveal FromTop 4, move "e" PRevealed PBoard, Rest PBottom ]

                    ultra =
                        { label = "ultra"
                        , when = [ inHand "ultra" 1, { names = [], atLeast = 3, atMost = Nothing, zone = HandSizeZ, depth = 0 } ]
                        , consumes = []
                        , actions = [ move "ultra" PHand PDiscard, DiscardAny 2, move "mon" PDeck PHand, Shuffle ]
                        , optional = True
                        , once = False
                        , slots = []
                        }

                    s =
                        { setup | pool = 10, unseen = [ ( "e", 2 ), ( "mon", 1 ) ], hand = [ ( "ultra", 1 ) ], handSize = 3 }

                    go events =
                        goal (run s events [ need "e" OnBoard 2 ]) 0
                in
                Expect.all
                    [ \_ -> close (70 / 126 * 0.8) (go [ ultra, roar, roar ])
                    , \_ -> close (112 / 210 * 4 / 6 + 28 / 210 * 0.5) (go [ roar, ultra, roar ])
                    , \_ -> close (74.66666666666667 / 210) (go [ roar, roar ])
                    ]
                    ()
        , test "a card known to be in the deck is found by a search and drawn at the deck's odds, never taken for a Prize" <|
            \_ ->
                let
                    s =
                        { setup | pool = 16, prizes = 6, unseen = [ ( "mon", 1 ) ] }

                    search =
                        event [ move "mon" PDeck PHand ]

                    sureSearch =
                        run { s | sure = [ ( "mon", 1 ) ] } [ search ] [ inHand "mon" 1 ]

                    plainSearch =
                        run s [ search ] [ inHand "mon" 1 ]

                    sureDraw =
                        run { s | sure = [ ( "mon", 1 ) ] } [ draw 1 ] [ inHand "mon" 1 ]

                    prizeTake =
                        run { s | sure = [ ( "mon", 1 ) ] } [ event [ Prize 2, Rest PHand ] ] [ inHand "mon" 1 ]

                    prizeTakeUnknown =
                        run s [ event [ Prize 2, Rest PHand ] ] [ inHand "mon" 1 ]
                in
                Expect.all
                    [ \_ -> close 1 (goal sureSearch 0)
                    , \_ -> close (10 / 16) (goal plainSearch 0)
                    , \_ -> close 0.1 (goal sureDraw 0)
                    , \_ -> close 0 (goal prizeTake 0)
                    , \_ -> close (2 / 16) (goal prizeTakeUnknown 0)
                    ]
                    ()
        , test "Redeemable Ticket: Prize cards go to the bottom, the top of the deck becomes the new Prize cards" <|
            \_ ->
                let
                    ticket =
                        event [ Prize 2, Rest PBottom, Reveal FromTop 2, Rest PPrize ]

                    takeAll =
                        event [ Prize 2, Rest PHand ]

                    s =
                        { setup | pool = 6, prizes = 2, unseen = [ ( "e", 1 ) ] }

                    -- Not told where it is: the chance it is among the Prize cards stays 2/6.
                    unknown =
                        run s [ ticket, takeAll ] [ inHand "e" 1 ]

                    -- Known to be in the deck: it cannot be in the old Prize cards, so the new top 2 of 4 take it half the time.
                    inDeck =
                        run { s | sure = [ ( "e", 1 ) ] } [ ticket, takeAll ] [ inHand "e" 1 ]

                    -- And the old Prize cards are now at the bottom of a 6 card deck, not prized any more.
                    bottomDraw =
                        run { s | sure = [ ( "e", 1 ) ] } [ ticket, event [ Reveal FromBottom 2, Rest PHand ] ] [ inHand "e" 1 ]
                in
                Expect.all
                    [ \_ -> close (1 / 3) (goal unknown 0)
                    , \_ -> close 0.5 (goal inDeck 0)
                    , \_ -> close 0 (goal bottomDraw 0)
                    ]
                    ()
        , test "Redeemable Ticket moves what is known: X in the Prize cards goes to the bottom, Y on top goes to the Prize cards" <|
            \_ ->
                let
                    ticket =
                        event [ Prize 2, Rest PBottom, Reveal FromTop 2, Rest PPrize ]

                    -- Deck of 3 with y on top, 1 unknown Prize card, and x a known Prize card (not in the pool).
                    s =
                        { setup | pool = 4, prizes = 1, unseen = [ ( "y", 1 ) ], prized = [ ( "x", 1 ) ], top = [ "y" ] }

                    prizeY =
                        run s [ ticket, event [ Prize 2, Rest PHand ] ] [ inHand "y" 1 ]

                    bottomX =
                        run s [ ticket, event [ Reveal FromBottom 2, Rest PHand ] ] [ inHand "x" 1 ]
                in
                Expect.all [ \_ -> close 1 (goal prizeY 0), \_ -> close 1 (goal bottomX 0) ] ()
        , test "facts about a stretch of the deck: X is in the top 3, or none of the top 3 is X" <|
            \_ ->
                let
                    s =
                        { setup | pool = 10, unseen = [ ( "y", 1 ), ( "e", 2 ) ] }

                    yTop3 =
                        { s | topRegion = { has = [ ( "y", 3 ) ], forbid = [] } }

                    noETop3 =
                        { s | topRegion = { has = [], forbid = [ ( "e", 3 ) ] } }

                    yBottom2 =
                        { s | bottomRegion = { has = [ ( "y", 2 ) ], forbid = [] } }
                in
                Expect.all
                    [ \_ -> close (2 / 3) (goal (run yTop3 [ draw 2 ] [ inHand "y" 1 ]) 0)
                    , \_ -> close 1 (goal (run yTop3 [ draw 3 ] [ inHand "y" 1 ]) 0)
                    , \_ -> close 0 (goal (run noETop3 [ draw 3 ] [ inHand "e" 1 ]) 0)
                    , \_ -> close (2 / 7) (goal (run noETop3 [ draw 4 ] [ inHand "e" 1 ]) 0)
                    , \_ -> close 1 (goal (run yBottom2 [ event [ Reveal FromBottom 2, Rest PHand ] ] [ inHand "y" 1 ]) 0)
                    , \_ -> close 0 (goal (run yBottom2 [ draw 8 ] [ inHand "y" 1 ]) 0)
                    ]
                    ()
        , test "several facts at once: X in the top 3, Y in the top 5, Z in the bottom 6" <|
            \_ ->
                let
                    s =
                        { setup
                            | pool = 12
                            , unseen = [ ( "x", 1 ), ( "y", 1 ), ( "z", 1 ) ]
                            , topRegion = { has = [ ( "x", 3 ), ( "y", 5 ) ], forbid = [] }
                            , bottomRegion = { has = [ ( "z", 6 ) ], forbid = [] }
                        }

                    top2 =
                        event [ Reveal FromTop 2, Rest PHand ]

                    r =
                        run s [ top2 ] [ inHand "x" 1, inHand "y" 1, need "x" InHand 1 ]
                in
                Expect.all
                    [ \_ -> close (2 / 3) (goal r 0)
                    , \_ -> close (1 / 3) (goal r 1)
                    , \_ -> close 1 (goal (run s [ event [ Reveal FromTop 3, Rest PHand ] ] [ inHand "x" 1 ]) 0)
                    , \_ -> close 1 (goal (run s [ event [ Reveal FromTop 5, Rest PHand ] ] [ inHand "y" 1 ]) 0)
                    , \_ -> close 1 (goal (run s [ event [ Reveal FromBottom 6, Rest PHand ] ] [ inHand "z" 1 ]) 0)
                    , \_ -> close 0 (goal (run s [ event [ Reveal FromTop 6, Rest PHand ] ] [ inHand "z" 1 ]) 0)
                    ]
                    ()
        , test "X in the top 5 but not in the top 3 can only be 4th or 5th" <|
            \_ ->
                let
                    s =
                        { setup | pool = 10, unseen = [ ( "x", 1 ) ], topRegion = { has = [ ( "x", 5 ) ], forbid = [ ( "x", 3 ) ] } }

                    after n =
                        goal (run s [ event [ Reveal FromTop n, Rest PHand ] ] [ inHand "x" 1 ]) 0
                in
                Expect.all [ \_ -> close 0 (after 3), \_ -> close 0.5 (after 4), \_ -> close 1 (after 5) ] ()
        , test "an impossible set of facts is an error" <|
            \_ ->
                Expect.equal True
                    (isErr (run { setup | pool = 10, unseen = [ ( "x", 1 ), ( "y", 1 ) ], topRegion = { has = [ ( "x", 1 ), ( "y", 1 ) ], forbid = [] } } [ draw 1 ] [ inHand "x" 1 ]))
        , test "an empty pool is an error, and a chain over too many names is refused" <|
            \_ ->
                Expect.equal ( True, True )
                    ( run { setup | pool = 0 } [ draw 1 ] [ inHand "a" 1 ] |> isErr
                    , run setup [ draw 1 ] (List.map (\n -> inHand n 1) [ "a", "b", "c", "d", "e", "f", "g" ]) |> isErr
                    )
        , test "a pick after a reveal sees what was revealed: Lightning is taken whenever it is there (1 of 4 each, 2 revealed)" <|
            \_ ->
                let
                    pending =
                        need "" Pending 1

                    take name label =
                        { label = label, when = [ pending, need name InRevealed 1 ], consumes = [], actions = [ Release, move name PRevealed PBoard, Rest PBottom ], optional = True, once = False, slots = [] }

                    look =
                        { label = "look", when = [], consumes = [], actions = [ Reveal FromTop 2, Hold ], optional = False, once = False, slots = [] }

                    none =
                        { label = "none", when = [ pending ], consumes = [], actions = [ Release ], optional = False, once = False, slots = [] }

                    r =
                        run { setup | pool = 4, unseen = [ ( "fire", 1 ), ( "lightning", 1 ) ] } [ look, take "fire" "fire", take "lightning" "lightning", none ] [ need "lightning" OnBoard 1 ]
                in
                -- the first listed option is Fire: it is only worth playing when Lightning is not there; the policy skips it otherwise
                close 0.5 (goal r 0)
        , test "the too-many-names error says which names were counted" <|
            \_ ->
                case run setup [ draw 1 ] (List.map (\n -> inHand n 1) [ "a", "b", "c", "d", "e", "f", "g" ]) of
                    Err message ->
                        Expect.all [ \m -> Expect.equal True (String.contains "a, b, c, d, e, f, g" m), \m -> Expect.equal True (String.contains "any_discards" m) ] message

                    Ok _ ->
                        Expect.fail "expected the error"
        , test "a Pokémon only tested as in play (zone board) does not count towards the 6 names" <|
            \_ ->
                let
                    needsBoard =
                        { label = "", when = [ need "ray" OnBoard 1 ], consumes = [], actions = [ Reveal FromTop 1, Rest PHand ], optional = False, once = False, slots = [] }
                in
                run { setup | board = [ ( "ray", 1 ) ] } [ needsBoard ] (List.map (\n -> inHand n 1) [ "a", "b", "c", "d", "e", "f" ])
                    |> isErr
                    |> Expect.equal False
        , test "an in-play condition on a card that is not in play stops the event" <|
            \_ ->
                let
                    needsBoard =
                        { label = "", when = [ need "ray" OnBoard 1 ], consumes = [], actions = [ Reveal FromTop 1, Rest PHand ], optional = False, once = False, slots = [] }
                in
                fired (run setup [ needsBoard ] [ inHand "a" 1 ])
                    |> Expect.equal [ 0 ]
        ]


isErr : Result e a -> Bool
isErr result =
    case result of
        Err _ ->
            True

        Ok _ ->
            False


dedupe : List Bool -> List Bool
dedupe list =
    List.foldr
        (\x acc ->
            if List.member x acc then
                acc

            else
                x :: acc
        )
        []
        list
