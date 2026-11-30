module EnrichTest exposing (suite)

import Action exposing (Action(..), Effect(..), Move, Zone(..))
import Dict
import Enrich
import Expect
import Instances
import Instances exposing (InstanceState, activeSlot, applyGroupToInstances, benchSlots, emptyInstances)
import Main exposing (applyGroupToDiscard, applyGroupToHand, applyGroupToPiles, emptyDiscard, emptyHand, emptyKnown, emptyPiles, enrichStep)
import Replay exposing (ReplayLine(..))
import Test exposing (Test, describe, test)


{-| What Enrich is told about the game so far. -}
ctx : { isSetup : Bool, hand : List String, discard : List String, handSize : Int } -> Enrich.Context
ctx { isSetup, hand, discard, handSize } =
    { players = { red = "A", blue = "B" }
    , instances = emptyInstances
    , attachmentCount = \_ _ -> 0
    , isPreEvo = \_ -> False
    , isSetup = isSetup
    , handHas = \_ cardId -> List.member cardId hand
    , handSize = \_ -> handSize
    , handIdByName = \_ _ -> Nothing
    , stadiumName = Nothing
    , deckTop = \_ -> Nothing
    , discardHas = \_ cardId -> List.member cardId discard
    }


withPreEvos : List String -> Enrich.Context
withPreEvos ids =
    let
        base =
            ctx { isSetup = False, hand = [], discard = [], handSize = 0 }
    in
    { base | isPreEvo = \id -> List.member id ids }


quiet : Enrich.Context
quiet =
    ctx { isSetup = False, hand = [], discard = [], handSize = 0 }


movesOf : Enrich.Context -> List ReplayLine -> List Move
movesOf context lines =
    Enrich.groupSection lines
        |> List.concatMap (\g -> .moves (Enrich.enrichGroup context g))


{-| Run lines through the real pipeline (grouping, correction, target
resolution) and return the enriched groups. -}
enrichAll : List ReplayLine -> List Action.ActionGroup
enrichAll lines =
    Enrich.groupSection lines
        |> List.foldl
            (\g ( known, acc ) ->
                let
                    ( enriched, next ) =
                        enrichStep { red = "A", blue = "B" } False known g
                in
                ( next, acc ++ [ enriched ] )
            )
            ( emptyKnown, [] )
        |> Tuple.second


lastGroup : List ReplayLine -> Maybe Action.ActionGroup
lastGroup lines =
    enrichAll lines |> List.reverse |> List.head


{-| The board after running lines through the real pipeline. -}
boardAfter : List ReplayLine -> InstanceState
boardAfter lines =
    enrichAll lines |> List.foldl applyGroupToInstances emptyInstances


benchNames : InstanceState -> List String
benchNames inst =
    List.map (\s -> s.card.name) (benchSlots inst "A")


activeName : InstanceState -> Maybe String
activeName inst =
    activeSlot inst "A" |> Maybe.map (\s -> s.card.name)


two : List ReplayLine
two =
    [ TopLine "A played (aaa_1) Foo to the Bench."
    , TopLine "A played (aaa_1) Foo to the Active Spot."
    ]


{-| Just the zones and counts, for compact assertions. -}
leftActive : List Effect -> List Action.PokemonRef
leftActive =
    List.filterMap
        (\effect ->
            case effect of
                LeftActiveSpot p ->
                    Just p

                _ ->
                    Nothing
        )


effectsOf : List ReplayLine -> List Effect
effectsOf lines =
    Enrich.groupSection lines
        |> List.concatMap (\g -> .effects (Enrich.enrichGroup quiet g))


shape : List Move -> List ( Zone, Zone, Int )
shape =
    List.map (\m -> ( m.from, m.to, m.count ))


names : Move -> List String
names m =
    List.map .name m.cards


suite : Test
suite =
    describe "Enrich"
        [ describe "grouping"
            [ test "the 'added to hand' lines after a prize join the prize group" <|
                \_ ->
                    Enrich.groupSection
                        [ TopLine "A took 2 Prize cards."
                        , TopLine "(aaa_1) Foo was added to A's hand."
                        , TopLine "(aaa_2) Bar was added to A's hand."
                        , TopLine "A drew a card."
                        ]
                        |> List.map (.details >> List.length)
                        |> Expect.equal [ 2, 0 ]
            , test "discards of the knocked out Pokémon's cards join the knock out group" <|
                \_ ->
                    Enrich.groupSection
                        [ TopLine "B's (bbb_1) Bar was Knocked Out!"
                        , TopLine "(bbb_0) Pre Bar was discarded from B's (bbb_1) Bar."
                        , TopLine "2 cards were discarded from B's (bbb_1) Bar."
                        , BulletLine "(mee_8) Basic Metal Energy, (mee_8) Basic Metal Energy"
                        , TopLine "A drew a card."
                        ]
                        |> List.map (.details >> List.length)
                        |> Expect.equal [ 2, 0 ]
            , test "a counted discard joining a knock out keeps its card list as bullets" <|
                \_ ->
                    Enrich.groupSection
                        [ TopLine "B's (bbb_1) Bar was Knocked Out!"
                        , TopLine "2 cards were discarded from B's (bbb_1) Bar."
                        , BulletLine "(mee_8) Basic Metal Energy, (mee_8) Basic Metal Energy"
                        ]
                        |> List.head
                        |> Maybe.andThen (.details >> List.head)
                        |> Maybe.map (.bullets >> List.length)
                        |> Expect.equal (Just 1)
            , test "a discard from a different Pokémon stays its own group" <|
                \_ ->
                    Enrich.groupSection
                        [ TopLine "B's (bbb_1) Bar was Knocked Out!"
                        , TopLine "(ccc_0) Other was discarded from B's (ccc_1) Other."
                        ]
                        |> List.length
                        |> Expect.equal 2
            ]
        , describe "plain moves"
            [ test "drawing moves a card from the deck to the hand" <|
                \_ ->
                    movesOf quiet [ TopLine "A drew (aaa_1) Foo." ]
                        |> shape
                        |> Expect.equal [ ( ZDeck, ZHand, 1 ) ]
            , test "a played trainer goes from the hand to the discard pile" <|
                \_ ->
                    movesOf quiet [ TopLine "A played (aaa_1) Boss's Orders." ]
                        |> List.map (\m -> ( m.from, m.to, names m ))
                        |> Expect.equal [ ( ZHand, ZDiscard, [ "Boss's Orders" ] ) ]
            , test "a knocked out pokemon (no board known: bench) goes to the discard pile" <|
                \_ ->
                    movesOf quiet [ TopLine "B's (bbb_1) Bar was Knocked Out!" ]
                        |> List.map (\m -> ( m.player, m.from, m.to ))
                        |> Expect.equal [ ( "B", ZBench, ZDiscard ) ]
            , test "a prize taken is moved from the prizes by its own 'added to hand' line" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A took 2 Prize cards."
                        , TopLine "(aaa_1) Foo was added to A's hand."
                        , TopLine "(aaa_2) Bar was added to A's hand."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZPrizes, ZHand, 1 ), ( ZPrizes, ZHand, 1 ) ]
            , test "prizes the log never lists still leave the prize pile" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A took 3 Prize cards."
                        , TopLine "A card was added to A's hand."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZPrizes, ZUnknown, 2 ), ( ZPrizes, ZHand, 1 ) ]
            , test "during setup the first active pokemon also lays out six prizes" <|
                \_ ->
                    movesOf (ctx { isSetup = True, hand = [], discard = [], handSize = 0 })
                        [ TopLine "A played (aaa_1) Foo to the Active Spot." ]
                        |> shape
                        |> Expect.equal [ ( ZHand, ZActive, 1 ), ( ZDeck, ZPrizes, 6 ) ]
            , test "outside setup an active pokemon lays out no prizes" <|
                \_ ->
                    movesOf quiet [ TopLine "A played (aaa_1) Foo to the Active Spot." ]
                        |> shape
                        |> Expect.equal [ ( ZHand, ZActive, 1 ) ]
            , test "a mulligan returns the hand and redraws seven without touching the deck" <|
                \_ ->
                    movesOf (ctx { isSetup = True, hand = [], discard = [], handSize = 7 })
                        [ TopLine "A took a mulligan." ]
                        |> shape
                        |> Expect.equal [ ( ZHand, ZUnknown, 7 ), ( ZUnknown, ZHand, 7 ) ]
            ]
        , describe "source zone is worked out, not assumed"
            [ test "a discarded card that is in the hand comes from the hand" <|
                \_ ->
                    movesOf (ctx { isSetup = False, hand = [ "aaa_1" ], discard = [], handSize = 1 })
                        [ TopLine "A played (bbb_1) Ultra Ball."
                        , DetailLine "A discarded (aaa_1) Foo."
                        ]
                        |> List.drop 1
                        |> shape
                        |> Expect.equal [ ( ZHand, ZDiscard, 1 ) ]
            , test "a discarded card that is not in the hand came off the deck" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A played (bbb_1) Ultra Ball."
                        , DetailLine "A discarded (aaa_1) Foo."
                        ]
                        |> List.drop 1
                        |> List.map (\m -> ( m.from, m.to, m.inferred ))
                        |> Expect.equal [ ( ZDeck, ZDiscard, True ) ]
            , test "a displaced stadium leaves the stadium zone, not the hand or deck" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A played (sss_2) New Stadium to the Stadium spot."
                        , DetailLine "A discarded (sss_1) Old Stadium."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZHand, ZStadium, 1 ), ( ZStadium, ZDiscard, 1 ) ]
            , test "moving a card to hand takes it from the discard pile when it is there" <|
                \_ ->
                    movesOf (ctx { isSetup = False, hand = [], discard = [ "aaa_1" ], handSize = 0 })
                        [ TopLine "A played (bbb_1) Night Stretcher."
                        , DetailLine "A moved A's (aaa_1) Foo to their hand."
                        ]
                        |> List.drop 1
                        |> shape
                        |> Expect.equal [ ( ZDiscard, ZHand, 1 ) ]
            , test "moving a card to hand that is not in the discard pile is a bounce off the board" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A played (bbb_1) Scoop Up."
                        , DetailLine "A moved A's (aaa_1) Foo to their hand."
                        ]
                        |> List.drop 1
                        |> shape
                        |> Expect.equal [ ( ZBench, ZHand, 1 ) ]
            , test "a counted move to hand keeps the cards the log lists under it" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A played (bbb_1) Lana's Aid."
                        , DetailLine "A moved A's 2 cards to their hand."
                        , BulletLine "(aaa_1) Foo, (aaa_2) Bar"
                        ]
                        |> List.drop 1
                        |> List.map names
                        |> Expect.equal [ [ "Foo", "Bar" ] ]
            ]
        , describe "card knowledge"
            [ test "Energy Recycler shuffles from the discard pile, not the hand" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A played (sv10_164) Energy Recycler."
                        , DetailLine "A shuffled 2 cards into their deck."
                        , BulletLine "(mee_8) Basic Metal Energy, (mee_8) Basic Metal Energy"
                        ]
                        |> shape
                        |> Expect.equal [ ( ZHand, ZDiscard, 1 ), ( ZDiscard, ZDeck, 2 ) ]
            , test "any other trainer's shuffle comes from the hand" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A played (sv1_1) Some Trainer."
                        , DetailLine "A shuffled 2 cards into their deck."
                        , BulletLine "(aaa_1) Foo, (aaa_2) Bar"
                        ]
                        |> shape
                        |> Expect.equal [ ( ZHand, ZDiscard, 1 ), ( ZHand, ZDeck, 2 ) ]
            , test "Metal Maker attaches energy from the deck, not the hand" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A's (sv5_114) Metang used Metal Maker."
                        , DetailLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZDeck, ZBench, 1 ) ]
            , test "Wondrous Patch attaches energy from the discard pile" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A played (me2_94) Wondrous Patch."
                        , DetailLine "A attached (mee_5) Basic Psychic Energy to (aaa_1) Foo on the Bench."
                        ]
                        |> List.drop 1
                        |> shape
                        |> Expect.equal [ ( ZDiscard, ZBench, 1 ) ]
            , test "an id-less play naming the Stadium in play is the Stadium's effect, not a card from hand" <|
                \_ ->
                    movesOf { quiet | stadiumName = Just "Academy at Night" } [ TopLine "A played Academy at Night." ]
                        |> shape
                        |> Expect.equal []
            , test "an id-less trainer that is not the Stadium still leaves the hand" <|
                \_ ->
                    movesOf quiet [ TopLine "A played Academy at Night." ]
                        |> shape
                        |> Expect.equal [ ( ZHand, ZDiscard, 1 ) ]
            , test "Boomerang Energy re-attaches itself from the discard pile" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "(sv6_166) Boomerang Energy was activated."
                        , DetailLine "A attached (sv6_166) Boomerang Energy to (aaa_1) Foo in the Active Spot."
                        ]
                        |> List.drop 0
                        |> shape
                        |> Expect.equal [ ( ZDiscard, ZActive, 1 ) ]
            , test "Aura Jab attaches energy from the discard pile" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A's (me1_77) Mega Lucario ex used Aura Jab on B's (sv6_130) Dragapult ex for 160 damage."
                        , DetailLine "A attached (mee_6) Basic Fighting Energy to (me1_74) Lunatone on the Bench."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZDiscard, ZBench, 1 ) ]
            , test "Grand Tree evolves from cards in the deck, not the hand" <|
                \_ ->
                    movesOf { quiet | stadiumName = Just "Grand Tree" }
                        [ TopLine "A played Grand Tree."
                        , DetailLine "A evolved (aaa_1) Foo to (aaa_2) Foo Two on the Bench."
                        ]
                        |> List.map (\m -> ( m.from, m.to ))
                        |> Expect.equal [ ( ZDeck, ZBench ), ( ZBench, ZBuried ) ]
            , test "Charging Up attaches energy from the discard pile" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A's (sv10_20) Team Rocket's Spidops used Charging Up."
                        , DetailLine "A attached (sve_1_ph) Basic Grass Energy to (sv10_20) Team Rocket's Spidops on the Bench."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZDiscard, ZBench, 1 ) ]
            , test "an ordinary attach comes from the hand" <|
                \_ ->
                    movesOf quiet [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot." ]
                        |> shape
                        |> Expect.equal [ ( ZHand, ZActive, 1 ) ]
            ]
        , describe "structural rules"
            [ test "a deck search (ShuffledDeck in the group) makes attached energy come from the deck" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A played (sv8_105) Crispin."
                        , DetailLine "A attached (mee_1) Basic Grass Energy to (aaa_1) Foo on the Bench."
                        , DetailLine "A shuffled their deck."
                        ]
                        |> List.drop 1
                        |> shape
                        |> Expect.equal [ ( ZDeck, ZBench, 1 ) ]
            , test "a pokemon ability that shuffles itself away leaves the bench, while its buried cards leave the board" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A's (aaa_1) Dudunsparce used Run Away Draw."
                        , DetailLine "A drew 3 cards."
                        , DetailLine "A shuffled 2 cards into their deck."
                        , BulletLine "(aaa_1) Dudunsparce, (aaa_0) Dunsparce"
                        ]
                        |> shape
                        |> Expect.equal [ ( ZDeck, ZHand, 3 ), ( ZBench, ZDeck, 1 ), ( ZBench, ZDeck, 1 ) ]
            ]
        , describe "effects the log never states"
            [ test "a retreat means the retreating Pokémon left the Active Spot" <|
                \_ ->
                    effectsOf [ TopLine "A retreated (aaa_1) Foo to the Bench." ]
                        |> leftActive
                        |> List.map (\p -> ( p.player, p.card.name ))
                        |> Expect.equal [ ( "A", "Foo" ) ]
            , test "a switch sends out the second card, not the first" <|
                \_ ->
                    effectsOf [ TopLine "A's (bbb_1) Bar was switched with A's (aaa_1) Foo to become the Active Pokémon." ]
                        |> leftActive
                        |> List.map (\p -> p.card.name)
                        |> Expect.equal [ "Foo" ]
            , test "a knock out means the Pokémon left the Active Spot" <|
                \_ ->
                    effectsOf [ TopLine "B's (bbb_1) Bar was Knocked Out!" ]
                        |> leftActive
                        |> List.map (\p -> ( p.player, p.card.name ))
                        |> Expect.equal [ ( "B", "Bar" ) ]
            , test "an attack has no such effect" <|
                \_ ->
                    effectsOf [ TopLine "A's (aaa_1) Foo used Tackle on B's (bbb_1) Bar for 10 damage." ]
                        |> List.length
                        |> Expect.equal 0
            ]
        , describe "buried pre-evolutions"
            [ test "evolving puts the old card underneath and the new one on the board" <|
                \_ ->
                    movesOf quiet [ TopLine "A evolved (aaa_1) Pre to (aaa_2) Evo on the Bench." ]
                        |> List.map (\m -> ( m.from, m.to, names m ))
                        |> Expect.equal [ ( ZHand, ZBench, [ "Evo" ] ), ( ZBench, ZBuried, [ "Pre" ] ) ]
            , test "a discard of a card that was evolved from comes out of the buried cards" <|
                \_ ->
                    movesOf (withPreEvos [ "aaa_1" ])
                        [ TopLine "(aaa_1) Pre was discarded from A's (aaa_2) Evo." ]
                        |> shape
                        |> Expect.equal [ ( ZBuried, ZDiscard, 1 ) ]
            , test "a discard of any other card comes off the Pokémon" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "(mee_8) Basic Metal Energy was discarded from A's (aaa_2) Evo." ]
                        |> shape
                        |> Expect.equal [ ( ZBench, ZDiscard, 1 ) ]
            , test "a counted discard splits into buried cards and ordinary ones" <|
                \_ ->
                    movesOf (withPreEvos [ "aaa_1" ])
                        [ TopLine "A's (aaa_2) Evo was Knocked Out!"
                        , DetailLine "3 cards were discarded from A's (aaa_2) Evo."
                        , BulletLine "(mee_8) Basic Metal Energy, (mee_8) Basic Metal Energy, (aaa_1) Pre"
                        ]
                        |> List.drop 1
                        |> shape
                        |> Expect.equal [ ( ZBuried, ZDiscard, 1 ), ( ZBench, ZDiscard, 2 ) ]
            , test "an ability that shuffles a Pokémon away takes its buried pre-evolution with it" <|
                \_ ->
                    movesOf (withPreEvos [ "aaa_0" ])
                        [ TopLine "A's (aaa_1) Dudunsparce used Run Away Draw."
                        , DetailLine "A drew 3 cards."
                        , DetailLine "A shuffled 2 cards into their deck."
                        , BulletLine "(aaa_1) Dudunsparce, (aaa_0) Dunsparce"
                        ]
                        |> shape
                        |> Expect.equal [ ( ZDeck, ZHand, 3 ), ( ZBench, ZDeck, 1 ), ( ZBuried, ZDeck, 1 ) ]
            , test "the pile tracker counts buried cards and never goes below zero" <|
                \_ ->
                    let
                        group =
                            { raw = ""
                            , action = Action.UnknownAction ""
                            , details = []
                            , moves =
                                [ { player = "A", cards = [], count = 2, from = ZActive, to = ZBuried, inferred = False, target = Nothing }
                                , { player = "A", cards = [], count = 5, from = ZBuried, to = ZDiscard, inferred = False, target = Nothing }
                                ]
                            , effects = []
                            , targets = []
                            }
                    in
                    applyGroupToPiles "A" emptyPiles group
                        |> .buriedRed
                        |> Expect.equal 0
            ]
        , describe "active vs bench zones"
            [ test "a knock out of the active Pokémon moves from active, a benched one from bench" <|
                \_ ->
                    let
                        zoneOfKo lines =
                            lastGroup lines
                                |> Maybe.map (\g -> List.map .from g.moves)
                    in
                    ( zoneOfKo (two ++ [ TopLine "A's (aaa_1) Foo was Knocked Out!" ])
                    , zoneOfKo (two ++ [ TopLine "A retreated (aaa_1) Foo to the Bench.", TopLine "A's (aaa_1) Foo was Knocked Out!" ])
                    )
                        |> Expect.equal ( Just [ ZActive ], Just [ ZBench ] )
            , test "attach and play moves go to the spot the log names" <|
                \_ ->
                    ( movesOf quiet [ TopLine "A played (aaa_1) Foo to the Active Spot." ] |> List.map .to
                    , movesOf quiet [ TopLine "A played (aaa_1) Foo to the Bench." ] |> List.map .to
                    )
                        |> Expect.equal ( [ ZActive ], [ ZBench ] )
            ]
        , describe "hover targets for lines without moves"
            [ test "damage counters and healing name the Pokémon instances they concern" <|
                \_ ->
                    (two
                        ++ [ TopLine "B's (bbb_1) Bar used Phantom Dive on A's (aaa_1) Foo for 200 damage."
                           , DetailLine "B put 3 damage counters on A's (aaa_1) Foo."
                           ]
                    )
                        |> lastGroup
                        |> Maybe.map (\g -> List.map (\t -> ( t.line, t.instance, t.label )) g.targets)
                        |> Expect.equal (Just [ ( 0, 1, "attack target (200)" ), ( 1, 0, "placed 3 damage counters" ) ])
            ]
        , describe "target copies (id shown only for same-name Pokémon)"
            [ test "one copy in play counts 1, two same-name copies count 2" <|
                \_ ->
                    let
                        copiesOfAttach lines =
                            lastGroup (lines ++ [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot." ])
                                |> Maybe.map (\g -> List.map (\m -> Maybe.map .copies m.target) g.moves)
                    in
                    ( copiesOfAttach [ TopLine "A played (aaa_1) Foo to the Active Spot." ]
                    , copiesOfAttach two
                    )
                        |> Expect.equal ( Just [ Just 1 ], Just [ Just 2 ] )
            ]
        , describe "what is under a Pokémon"
            [ test "an evolved Pokémon remembers the cards it evolved from, nearest first" <|
                \_ ->
                    let
                        inst =
                            boardAfter
                                [ TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A evolved (aaa_1) Foo to (aaa_2) Foo Two in the Active Spot."
                                , TopLine "A evolved (aaa_2) Foo Two to (aaa_3) Foo Three in the Active Spot."
                                ]
                    in
                    activeSlot inst "A"
                        |> Maybe.map (\s -> List.map .name (Instances.preEvolutions inst s.instance))
                        |> Expect.equal (Just [ "Foo Two", "Foo" ])
            ]
        , describe "the board comes from instances"
            [ test "played Pokémon fill the active spot and the bench in order" <|
                \_ ->
                    let
                        inst =
                            boardAfter
                                [ TopLine "A played (aaa_1) Foo to the Bench."
                                , TopLine "A played (aaa_2) Bar to the Bench."
                                , TopLine "A played (aaa_3) Baz to the Active Spot."
                                ]
                    in
                    ( activeName inst, benchNames inst ) |> Expect.equal ( Just "Baz", [ "Foo", "Bar" ] )
            , test "evolving keeps the Pokémon in its place on the bench" <|
                \_ ->
                    boardAfter
                        [ TopLine "A played (aaa_1) Foo to the Bench."
                        , TopLine "A played (aaa_2) Bar to the Bench."
                        , TopLine "A evolved (aaa_1) Foo to (aaa_9) Foo Two on the Bench."
                        ]
                        |> benchNames
                        |> Expect.equal [ "Foo Two", "Bar" ]
            , test "a retreat puts the old active at the front of the bench" <|
                \_ ->
                    let
                        inst =
                            boardAfter
                                [ TopLine "A played (aaa_1) Foo to the Bench."
                                , TopLine "A played (aaa_3) Baz to the Active Spot."
                                , TopLine "A retreated (aaa_3) Baz to the Bench."
                                ]
                    in
                    ( activeName inst, benchNames inst ) |> Expect.equal ( Nothing, [ "Baz", "Foo" ] )
            , test "a switch between two same-name Pokémon swaps the right copies" <|
                \_ ->
                    let
                        inst =
                            boardAfter (two ++ [ TopLine "A's (aaa_1) Foo was switched with A's (aaa_1) Foo to become the Active Pokémon." ])
                    in
                    ( Maybe.map .instance (activeSlot inst "A"), List.map .instance (benchSlots inst "A") )
                        |> Expect.equal ( Just 0, [ 1 ] )
            , test "a knocked out benched Pokémon leaves the bench, the active one stays" <|
                \_ ->
                    let
                        inst =
                            boardAfter (two ++ [ TopLine "A's (aaa_1) Foo was Knocked Out!" ])
                    in
                    ( activeName inst, List.map .instance (benchSlots inst "A") )
                        |> Expect.equal ( Nothing, [ 0 ] )
            , test "an Active Pokémon that shuffles itself away leaves the Active Spot" <|
                \_ ->
                    let
                        inst =
                            boardAfter
                                [ TopLine "A played (aaa_1) Dudunsparce to the Active Spot."
                                , TopLine "A played (bbb_1) Foo to the Bench."
                                , TopLine "A's (aaa_1) Dudunsparce used Run Away Draw."
                                , DetailLine "A drew 3 cards."
                                , DetailLine "A shuffled 2 cards into their deck."
                                , BulletLine "(aaa_1) Dudunsparce, (aaa_0) Dunsparce"
                                ]
                    in
                    ( activeName inst, benchNames inst ) |> Expect.equal ( Nothing, [ "Foo" ] )
            , test "an ability that shuffles a Pokémon away takes it off the bench" <|
                \_ ->
                    boardAfter
                        [ TopLine "A played (aaa_1) Dudunsparce to the Bench."
                        , TopLine "A played (bbb_1) Foo to the Bench."
                        , TopLine "A's (aaa_1) Dudunsparce used Run Away Draw."
                        , DetailLine "A drew 3 cards."
                        , DetailLine "A shuffled 2 cards into their deck."
                        , BulletLine "(aaa_1) Dudunsparce, (aaa_0) Dunsparce"
                        ]
                        |> benchNames
                        |> Expect.equal [ "Foo" ]
            ]
        , describe "repeated lines about a single Pokémon"
            [ test "two damage-counter lines on one Pokémon both land on it" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A's (aaa_1) Foo used Psychic Embrace."
                            , DetailLine "A put 2 damage counters on A's (aaa_1) Foo."
                            , DetailLine "A put 2 damage counters on A's (aaa_1) Foo."
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map (\g -> List.map .instance g.targets)
                        |> Expect.equal (Just [ 0, 0 ])
            ]
        , describe "damage counters placed on the opponent's Pokémon"
            [ test "counters the log credits to the placer's own name land on the opponent's copy" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "B played (bbb_1) Bar to the Active Spot."
                            , TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A's (aaa_1) Foo used Phantom Dive."
                            , DetailLine "A put 3 damage counters on A's (bbb_1) Bar."
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map (\g -> List.map (\t -> ( t.player, t.instance )) g.targets)
                        |> Expect.equal (Just [ ( "B", 0 ) ])
            ]
        , describe "using the Stadium in play"
            [ test "draws and plays caused by the Stadium belong to the player who used it" <|
                \_ ->
                    movesOf { quiet | stadiumName = Just "Artazon" }
                        [ TopLine "A played Artazon."
                        , DetailLine "B drew (aaa_1) Foo and played it to the Bench."
                        ]
                        |> List.map (\m -> ( m.player, ( m.from, m.to ) ))
                        |> Expect.equal [ ( "A", ( ZDeck, ZBench ) ) ]
            ]
        , describe "discarding the card just put on top of the deck"
            [ test "a card put on top of the deck and then discarded leaves the deck, not a copy in hand" <|
                \_ ->
                    movesOf { quiet | deckTop = \_ -> Just "aaa_1" }
                        [ TopLine "A's (bbb_1) Foo used Seek Inspiration."
                        , DetailLine "A discarded (aaa_1) Bar."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZDeck, ZDiscard, 1 ) ]
            , test "a card that was not just put on top is discarded from the hand when held" <|
                \_ ->
                    movesOf (ctx { isSetup = False, hand = [ "aaa_1" ], discard = [], handSize = 1 })
                        [ TopLine "A's (bbb_1) Foo used Seek Inspiration."
                        , DetailLine "A discarded (aaa_1) Bar."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZHand, ZDiscard, 1 ) ]
            , test "put on top, then draw, forgets the top card" <|
                \_ ->
                    Enrich.deckTopAfter Dict.empty
                        { raw = "", action = Action.PutOnTop { player = "A", card = { id = "aaa_1", name = "Bar" } }, details = [], moves = [], effects = [], targets = [] }
                        |> Dict.get "A"
                        |> Expect.equal (Just "aaa_1")
            ]
        , describe "discarding the Stadium in play"
            [ test "discarding the Stadium in play (Ground Crasher) comes from the stadium zone, not the hand" <|
                \_ ->
                    movesOf { quiet | stadiumName = Just "Calamitous Snowy Mountain" }
                        [ TopLine "A's (aaa_1) Foo used Ground Crasher."
                        , DetailLine "A discarded (sv2_174_ph) Calamitous Snowy Mountain."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZStadium, ZDiscard, 1 ) ]
            ]
        , describe "returning cards from the board to the hand"
            [ test "Scoop Up Cyclone returns a Pokémon and its attachments from the board, not the discard pile" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                            , TopLine "A played (sv6_162) Scoop Up Cyclone."
                            , DetailLine "A moved A's 2 cards to their hand."
                            , BulletLine "(aaa_1) Foo, (mee_8) Basic Metal Energy"
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map
                            (\g ->
                                ( List.map (\m -> ( m.from, m.to )) g.moves
                                , List.filter (\e -> e == LeftPlay "A" 0 || e == CardDetached 0 { id = "mee_8", name = "Basic Metal Energy" }) g.effects |> List.length
                                )
                            )
                        |> Expect.equal (Just ( [ ( ZHand, ZDiscard ), ( ZActive, ZHand ), ( ZActive, ZHand ) ], 2 ))
            ]
        , describe "Penny"
            [ test "Penny returns a single Pokémon from the board, not the discard pile" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A played (sv1_183) Penny."
                            , DetailLine "A moved A's (aaa_1) Foo to their hand."
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map (\g -> ( List.map (\m -> ( m.from, m.to )) g.moves, List.filter (\e -> e == LeftPlay "A" 0) g.effects |> List.length ))
                        |> Expect.equal (Just ( [ ( ZHand, ZDiscard ), ( ZActive, ZHand ) ], 1 ))
            ]
        , describe "moving attached energy"
            [ test "Energy Switch moves energy from another Pokémon, not from the hand" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A played (bbb_1) Bar to the Bench."
                            , TopLine "A attached (mee_8) Basic Metal Energy to (bbb_1) Bar on the Bench."
                            , TopLine "A played (sv1_173) Energy Switch."
                            , DetailLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map
                            (\g ->
                                ( List.map (\m -> ( m.from, m.to )) g.moves
                                , List.filter (\e -> e == CardDetached 1 { id = "mee_8", name = "Basic Metal Energy" }) g.effects |> List.length
                                )
                            )
                        |> Expect.equal (Just ( [ ( ZHand, ZDiscard ), ( ZBench, ZActive ) ], 1 ))
            ]
        , describe "discards from the opponent's hand"
            [ test "Xerosic's Machinations discards the opponent's cards, not the player's" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A played (sv6-5_89) Xerosic's Machinations."
                        , DetailLine "A discarded 2 cards."
                        , BulletLine "(aaa_1) Foo, (aaa_2) Bar"
                        ]
                        |> List.drop 1
                        |> List.map (\m -> ( m.player, ( m.from, m.to ), m.count ))
                        |> Expect.equal [ ( "B", ( ZHand, ZDiscard ), 2 ) ]
            ]
        , describe "shuffling attached cards"
            [ test "energy the player doesn't hold but has attached is shuffled off the Pokémon" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                            , TopLine "A's (aaa_1) Foo used Torrential Pump."
                            , DetailLine "A shuffled 1 cards into their deck."
                            , BulletLine "(mee_8) Basic Metal Energy"
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map (\g -> ( List.map (\m -> ( m.from, m.to )) g.moves, List.length (List.filter (\e -> e == CardDetached 0 { id = "mee_8", name = "Basic Metal Energy" }) g.effects) ))
                        |> Expect.equal (Just ( [ ( ZActive, ZDeck ) ], 1 ))
            ]
        , describe "move targets"
            [ test "an attach move names the Pokémon instance that received it" <|
                \_ ->
                    (two ++ [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot." ])
                        |> lastGroup
                        |> Maybe.map (\g -> List.map (\m -> Maybe.map .instance m.target) g.moves)
                        |> Expect.equal (Just [ Just 1 ])
            , test "a Pokémon entering play targets the instance it will get" <|
                \_ ->
                    two
                        |> lastGroup
                        |> Maybe.map (\g -> List.map (\m -> Maybe.map .instance m.target) g.moves)
                        |> Expect.equal (Just [ Just 1 ])
            , test "a move with no Pokémon involved has no target" <|
                \_ ->
                    movesOf quiet [ TopLine "A drew (aaa_1) Foo." ]
                        |> List.map .target
                        |> Expect.equal [ Nothing ]
            ]
        , describe "targets: which copy is meant"
            [ test "an attach to the Active Spot goes to the active copy" <|
                \_ ->
                    (two ++ [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot." ])
                        |> lastGroup
                        |> Maybe.map
                            (\g ->
                                case g.action of
                                    Attached { target } ->
                                        target.instance

                                    _ ->
                                        Nothing
                            )
                        |> Expect.equal (Just (Just 1))
            , test "an attach to the Bench goes to the first benched copy" <|
                \_ ->
                    (two ++ [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench." ])
                        |> lastGroup
                        |> Maybe.map
                            (\g ->
                                case g.action of
                                    Attached { target } ->
                                        target.instance

                                    _ ->
                                        Nothing
                            )
                        |> Expect.equal (Just (Just 0))
            , test "a knock out takes the active copy before a benched one" <|
                \_ ->
                    (two ++ [ TopLine "A's (aaa_1) Foo was Knocked Out!" ])
                        |> lastGroup
                        |> Maybe.map
                            (\g ->
                                case g.action of
                                    KnockedOut { pokemon } ->
                                        pokemon.instance

                                    _ ->
                                        Nothing
                            )
                        |> Expect.equal (Just (Just 1))
            , test "a retreat names the retreating copy" <|
                \_ ->
                    (two ++ [ TopLine "A retreated (aaa_1) Foo to the Bench." ])
                        |> lastGroup
                        |> Maybe.map
                            (\g ->
                                case g.action of
                                    Retreated { instance } ->
                                        instance

                                    _ ->
                                        Nothing
                            )
                        |> Expect.equal (Just (Just 1))
            , test "an evolution from the bench names the benched copy that evolves" <|
                \_ ->
                    (two ++ [ TopLine "A evolved (aaa_1) Foo to (aaa_2) Foo Two on the Bench." ])
                        |> lastGroup
                        |> Maybe.map
                            (\g ->
                                case g.action of
                                    Evolved { instance } ->
                                        instance

                                    _ ->
                                        Nothing
                            )
                        |> Expect.equal (Just (Just 0))
            , test "a switch names the copy coming in and the one going out" <|
                \_ ->
                    (two ++ [ TopLine "A's (aaa_1) Foo was switched with A's (aaa_1) Foo to become the Active Pokémon." ])
                        |> lastGroup
                        |> Maybe.map
                            (\g ->
                                case g.action of
                                    Switched { fromInstance, toInstance } ->
                                        ( fromInstance, toInstance )

                                    _ ->
                                        ( Nothing, Nothing )
                            )
                        |> Expect.equal (Just ( Just 0, Just 1 ))
            , test "damage counters placed on two same-name Pokémon land on successive benched copies" <|
                \_ ->
                    let
                        three =
                            [ TopLine "A played (aaa_1) Foo to the Bench."
                            , TopLine "A played (aaa_1) Foo to the Bench."
                            , TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "B's (bbb_1) Bar used Phantom Dive on A's (aaa_1) Foo for 200 damage."
                            , DetailLine "B put 3 damage counters on A's (aaa_1) Foo."
                            , DetailLine "B put 3 damage counters on A's (aaa_1) Foo."
                            ]
                    in
                    lastGroup three
                        |> Maybe.map
                            (\g ->
                                List.filterMap
                                    (\d ->
                                        case d.action of
                                            PlacedDamageCounters { pokemon } ->
                                                Just pokemon.instance

                                            _ ->
                                                Nothing
                                    )
                                    g.details
                            )
                        |> Expect.equal (Just [ Just 0, Just 1 ])
            , test "a card discarded from a Pokémon that doesn't hold it is taken from the one that does" <|
                \_ ->
                    let
                        lines =
                            two
                                ++ [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                                   , TopLine "(mee_8) Basic Metal Energy was discarded from A's (aaa_1) Foo."
                                   ]
                    in
                    lastGroup lines
                        |> Maybe.map
                            (\g ->
                                List.filterMap
                                    (\e ->
                                        case e of
                                            CardDetached iid _ ->
                                                Just iid

                                            _ ->
                                                Nothing
                                    )
                                    g.effects
                            )
                        |> Expect.equal (Just [ 0 ])
            , test "discards listed under a knock out belong to the knocked out Pokémon" <|
                \_ ->
                    let
                        lines =
                            two
                                ++ [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                                   , TopLine "A's (aaa_1) Foo was Knocked Out!"
                                   , DetailLine "1 cards were discarded from A's (aaa_1) Foo."
                                   , BulletLine "(mee_8) Basic Metal Energy"
                                   ]
                    in
                    lastGroup lines
                        |> Maybe.map
                            (\g ->
                                List.filterMap
                                    (\e ->
                                        case e of
                                            CardDetached iid _ ->
                                                Just iid

                                            _ ->
                                                Nothing
                                    )
                                    g.effects
                            )
                        |> Expect.equal (Just [ 1 ])
            ]
        , describe "trackers only apply moves"
            [ test "the hand tracker moves cards by zone, knowing no card or action" <|
                \_ ->
                    let
                        group =
                            { raw = "", action = Action.UnknownAction "", details = [], moves = moves
                            , effects = []
                            , targets = []
                            }

                        moves =
                            [ { player = "A", cards = [ { id = "x_1", name = "X" } ], count = 1, from = ZDeck, to = ZHand, inferred = False, target = Nothing }
                            , { player = "A", cards = [], count = 2, from = ZUnknown, to = ZHand, inferred = False, target = Nothing }
                            , { player = "A", cards = [ { id = "x_1", name = "X" } ], count = 1, from = ZHand, to = ZActive, inferred = False, target = Nothing }
                            ]
                    in
                    applyGroupToHand "A" emptyHand group
                        |> .red
                        |> Expect.equal [ Nothing, Nothing ]
            , test "the pile tracker counts deck, discard and prizes from moves alone" <|
                \_ ->
                    let
                        group =
                            { raw = ""
                            , action = Action.UnknownAction ""
                            , details = []
                            , moves =
                                [ { player = "A", cards = [], count = 6, from = ZDeck, to = ZPrizes, inferred = False, target = Nothing }
                                , { player = "A", cards = [], count = 3, from = ZHand, to = ZDiscard, inferred = False, target = Nothing }
                                , { player = "B", cards = [], count = 2, from = ZDiscard, to = ZDeck, inferred = False, target = Nothing }
                                ]
                            , effects = []
                            , targets = []
                            }

                        piles =
                            applyGroupToPiles "A" emptyPiles group
                    in
                    ( ( piles.deckRed, piles.prizesRed, piles.discardRed ), ( piles.deckBlue, piles.discardBlue ) )
                        |> Expect.equal ( ( 54, 6, 3 ), ( 62, -2 ) )
            , test "the discard tracker adds and removes the named cards" <|
                \_ ->
                    let
                        foo =
                            { id = "x_1", name = "Foo" }

                        bar =
                            { id = "x_2", name = "Bar" }

                        group =
                            { raw = ""
                            , action = Action.UnknownAction ""
                            , details = []
                            , moves =
                                [ { player = "A", cards = [ foo, bar ], count = 2, from = ZHand, to = ZDiscard, inferred = False, target = Nothing }
                                , { player = "A", cards = [ foo ], count = 1, from = ZDiscard, to = ZHand, inferred = False, target = Nothing }
                                ]
                            , effects = []
                            , targets = []
                            }
                    in
                    applyGroupToDiscard "A" emptyDiscard group
                        |> .red
                        |> Expect.equal [ bar ]
            ]
        ]
