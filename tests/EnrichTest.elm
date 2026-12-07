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
    , handHasHidden = \_ -> False
    , stadiumName = Nothing
    , deckTop = \_ -> Nothing
    , groupChoices = Dict.empty
    , attachedCards = \_ -> []
    , damageOf = \_ -> 0
    , nextGroup = Nothing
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
                        enrichStep { red = "A", blue = "B" } False Dict.empty known g
                in
                ( next, acc ++ [ enriched ] )
            )
            ( emptyKnown, [] )
        |> Tuple.second


{-| Like `enrichAll`, but with the user's choices (line, role) -> instance applied
to the group at `groupIndex`. -}
enrichAllWith : Int -> Dict.Dict ( Int, Int ) Int -> List ReplayLine -> List Action.ActionGroup
enrichAllWith groupIndex choices lines =
    Enrich.groupSection lines
        |> List.indexedMap Tuple.pair
        |> List.foldl
            (\( gi, g ) ( known, acc ) ->
                let
                    ( enriched, next ) =
                        enrichStep { red = "A", blue = "B" } False (if gi == groupIndex then choices else Dict.empty) known g
                in
                ( next, acc ++ [ enriched ] )
            )
            ( emptyKnown, [] )
        |> Tuple.second


{-| A group's problems, leaving out the card-count ones: these tiny test logs never
have a full 60 cards. -}
lineProblems : Action.ActionGroup -> List Action.Problem
lineProblems g =
    List.filter (\p -> not (String.startsWith "Card count:" p.message)) g.problems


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
            , test "a hand line credited to the other player moves to that player's own prize group" <|
                \_ ->
                    Enrich.groupSection
                        [ TopLine "A took a Prize card."
                        , TopLine "A card was added to B's hand."
                        , TopLine "B took a Prize card."
                        ]
                        |> List.map (.details >> List.length)
                        |> Expect.equal [ 0, 1 ]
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
            , test "a discarded card that is not in the hand but the hand has hidden cards comes from the hand" <|
                \_ ->
                    let
                        hiddenHand =
                            { quiet | handHasHidden = \_ -> True }
                    in
                    movesOf hiddenHand
                        [ TopLine "A played (bbb_1) Blowtorch."
                        , DetailLine "A discarded (aaa_1) Basic Fire Energy."
                        ]
                        |> List.drop 1
                        |> List.map (\m -> ( m.from, m.to, m.inferred ))
                        |> Expect.equal [ ( ZHand, ZDiscard, False ) ]
            , test "a discard off the top of the deck stays a deck discard even with hidden cards in hand" <|
                \_ ->
                    let
                        hiddenHand =
                            { quiet | handHasHidden = \_ -> True, deckTop = \_ -> Just "aaa_1" }
                    in
                    movesOf hiddenHand
                        [ TopLine "A played (bbb_1) Seek Inspiration."
                        , DetailLine "A discarded (aaa_1) Foo."
                        ]
                        |> List.drop 1
                        |> List.map (\m -> ( m.from, m.to ))
                        |> Expect.equal [ ( ZDeck, ZDiscard ) ]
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
                        , DetailLine "A shuffled their cards."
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
            , test "Mischievous Painting attaches the opponent's energy from their discard pile" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A's (sv8_121) Grafaiai used Mischievous Painting."
                        , DetailLine "B attached (mee_2) Basic Fire Energy to (sv10_51) Articuno on the Bench."
                        ]
                        |> List.map (\m -> ( m.player, m.from, m.to ))
                        |> Expect.equal [ ( "B", ZDiscard, ZBench ) ]
            , test "a swap in place that sends the old Pokémon to the deck takes the new one from the deck" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A's (me5-5_115) Ditto used Surprisingly Transform."
                        , DetailLine "A moved A's (sv6_130) Dragapult ex to the Active Spot."
                        , DetailLine "A moved A's (me5-5_115) Ditto to their deck."
                        , DetailLine "A shuffled their deck."
                        ]
                        |> List.map (\m -> ( List.map .name m.cards, m.from, m.to ))
                        |> List.take 2
                        |> Expect.equal [ ( [ "Dragapult ex" ], ZDeck, ZActive ), ( [ "Ditto" ], ZActive, ZDeck ) ]
            , test "a swap in place that discards the old Pokémon takes the new one from the discard pile" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A played (me4_83) Transformation Tome."
                        , DetailLine "A moved A's (me5-5_115) Ditto to the Bench."
                        , DetailLine "A moved A's (me2-5_172) Mega Audino ex to the discard pile."
                        ]
                        |> List.map (\m -> ( List.map .name m.cards, m.from, m.to ))
                        |> List.drop 1
                        |> Expect.equal [ ( [ "Ditto" ], ZDiscard, ZBench ), ( [ "Mega Audino ex" ], ZBench, ZDiscard ) ]
            , test "attached cards the knock out leaves out but the next group moves to the hand are discarded meanwhile (Huntail)" <|
                \_ ->
                    let
                        energy =
                            { id = "mee_11", name = "Basic Water Energy" }

                        foo =
                            { id = "aaa_1", name = "Foo" }

                        next =
                            Enrich.groupSection
                                [ TopLine "A's (hun_1) Huntail used Diver's Catch."
                                , DetailLine "A moved A's 2 cards to their hand."
                                , BulletLine "(mee_11) Basic Water Energy, (mee_11) Basic Water Energy"
                                ]
                                |> List.head

                        context =
                            { quiet
                                | instances = Instances.applyActionToInstances (Action.PlayedPokemon { player = "A", card = foo, position = Action.ActiveSpot }) Instances.emptyInstances
                                , attachedCards = \_ -> [ energy, energy, { id = "tool_1", name = "Some Tool" } ]
                                , nextGroup = next
                            }
                    in
                    Enrich.groupSection [ TopLine "A's (aaa_1) Foo was Knocked Out!", BulletLine "x" ]
                        |> List.take 1
                        |> List.concatMap (\g -> .moves (Enrich.enrichGroup context g))
                        |> List.filter (\m -> m.to == ZDiscard && List.length m.cards == 2)
                        |> List.map (\m -> List.map .id m.cards)
                        |> Expect.equal [ [ "mee_11", "mee_11" ] ]
            , test "playing a Transformation Tome also discards a second copy from the hand" <|
                \_ ->
                    movesOf quiet [ TopLine "A played (me4_83) Transformation Tome." ]
                        |> List.map (\m -> ( ( List.map .name m.cards, m.count ), ( m.from, m.to ) ))
                        |> Expect.equal [ ( ( [ "Transformation Tome", "Transformation Tome" ], 2 ), ( ZHand, ZDiscard ) ) ]
            , test "Grand Tree evolves from cards in the deck, not the hand" <|
                \_ ->
                    movesOf { quiet | stadiumName = Just "Grand Tree" }
                        [ TopLine "A played Grand Tree."
                        , DetailLine "A evolved (aaa_1) Foo to (aaa_2) Foo Two on the Bench."
                        , DetailLine "A shuffled their deck."
                        ]
                        |> List.take 2
                        |> List.map (\m -> ( m.from, m.to ))
                        |> Expect.equal [ ( ZDeck, ZBench ), ( ZBench, ZBuried ) ]
            , test "Misty's Psyduck discards the bottom of the deck, then goes Bench to discard to the top of the deck" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A's (sv10_45_ph) Misty's Psyduck used Flustered Leap."
                        , DetailLine "A discarded (me4_78) Great Haul Net."
                        , DetailLine "A discarded (sv10_45_ph) Misty's Psyduck."
                        , DetailLine "A put (sv10_45_ph) Misty's Psyduck on top of their deck."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZDeck, ZDiscard, 1 ), ( ZBench, ZDiscard, 1 ), ( ZDiscard, ZDeck, 1 ) ]
            , test "Outlaw Leg is a combo read discard by discard: the first from the opponent's hand, the second off their deck" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A's (me2-5_135) Mega Scrafty ex used Outlaw Leg on B's (me6_124) Talonflame ex for 160 damage."
                        , DetailLine "B discarded (me1_175) Rare Candy."
                        , DetailLine "B discarded (sv6-5_70) Dusknoir."
                        ]
                        |> List.map (\m -> ( m.player, m.from, m.to ))
                        |> Expect.equal [ ( "B", ZHand, ZDiscard ), ( "B", ZDeck, ZDiscard ) ]
            , test "Come and Get You: Pok\u{00E9}mon drawn and played to the Bench come from the discard pile" <|
                \_ ->
                    ( movesOf quiet
                        [ TopLine "A's (sv6-5_18) Duskull used Come and Get You."
                        , DetailLine "A drew (sv6-5_18) Duskull and played it to the Bench."
                        ]
                    , movesOf quiet
                        [ TopLine "A's (sv6-5_18) Duskull used Come and Get You."
                        , DetailLine "A drew 2 cards and played them to the Bench."
                        , BulletLine "(sv6-5_18) Duskull, (sv6-5_18) Duskull"
                        ]
                    )
                        |> Tuple.mapBoth shape shape
                        |> Expect.equal ( [ ( ZDiscard, ZBench, 1 ) ], [ ( ZDiscard, ZBench, 2 ) ] )
            , test "Charging Up attaches energy from the discard pile" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A's (sv10_20) Team Rocket's Spidops used Charging Up."
                        , DetailLine "A attached (sve_1_ph) Basic Grass Energy to (sv10_20) Team Rocket's Spidops on the Bench."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZDiscard, ZBench, 1 ) ]
            , test "N's PP Up attaches energy from the discard pile" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A played (me2-5_195_ph) N's PP Up."
                        , DetailLine "A attached (sv6-5_98) Basic Darkness Energy to (aaa_1) Foo on the Bench."
                        ]
                        |> List.drop 1
                        |> shape
                        |> Expect.equal [ ( ZDiscard, ZBench, 1 ) ]
            , test "Explorer's Guidance discards from the deck, not the hand" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A played (sv5_147) Explorer's Guidance."
                        , DetailLine "A drew 2 cards."
                        , DetailLine "A discarded 4 cards."
                        , BulletLine "(aaa_1) Foo, (aaa_2) Bar, (aaa_3) Baz, (aaa_4) Qux"
                        ]
                        |> List.map (\m -> ( m.from, m.to, m.count ))
                        |> List.drop 2
                        |> Expect.equal [ ( ZDeck, ZDiscard, 4 ) ]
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
                            , choicePoints = []
                            , problems = []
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
        , describe "where known attacks put their damage counters"
            [ test "Powerful Hand puts its counters on the Active Pokémon, so there is nothing to choose" <|
                \_ ->
                    (two
                        ++ [ TopLine "B played (bbb_1) Alakazam to the Active Spot."
                           , TopLine "B's (bbb_1) Alakazam used Powerful Hand."
                           , DetailLine "B put 6 damage counters on A's (aaa_1) Foo."
                           ]
                    )
                        |> lastGroup
                        |> Maybe.map (\g -> ( List.map .instance g.targets, g.choicePoints ))
                        |> Expect.equal (Just ( [ 1 ], [] ))
            , test "Phantom Dive puts its counters on the Bench, never the Active Pokémon" <|
                \_ ->
                    (two
                        ++ [ TopLine "B played (bbb_1) Dragapult ex to the Active Spot."
                           , TopLine "B's (bbb_1) Dragapult ex used Phantom Dive on A's (aaa_1) Foo for 200 damage."
                           , DetailLine "B put 6 damage counters on A's (aaa_1) Foo."
                           ]
                    )
                        |> lastGroup
                        |> Maybe.map (\g -> ( List.map (\t -> ( t.line, t.instance )) g.targets, g.choicePoints ))
                        |> Expect.equal (Just ( [ ( 0, 1 ), ( 1, 0 ) ], [] ))
            , test "with two benched copies, Phantom Dive's counters are a choice between those two only" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A played (aaa_1) Foo to the Bench."
                    , TopLine "A played (aaa_1) Foo to the Bench."
                    , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                    , TopLine "B played (bbb_1) Dragapult ex to the Active Spot."
                    , TopLine "B's (bbb_1) Dragapult ex used Phantom Dive on A's (aaa_1) Foo for 200 damage."
                    , DetailLine "B put 6 damage counters on A's (aaa_1) Foo."
                    ]
                        |> lastGroup
                        |> Maybe.map (\g -> List.map (\cp -> List.map .slot cp.candidates) g.choicePoints)
                        |> Expect.equal (Just [ [ "Bench 1", "Bench 2" ] ])
            , test "Phantom Dive: as many identical counter lines as benched copies need no choice, though an Active copy exists too" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A played (aaa_1) Foo to the Bench."
                    , TopLine "A played (aaa_1) Foo to the Bench."
                    , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                    , TopLine "B played (bbb_1) Dragapult ex to the Active Spot."
                    , TopLine "B's (bbb_1) Dragapult ex used Phantom Dive on A's (aaa_1) Foo for 200 damage."
                    , DetailLine "B put a damage counter on A's (aaa_1) Foo."
                    , DetailLine "B put a damage counter on A's (aaa_1) Foo."
                    ]
                        |> lastGroup
                        |> Maybe.map (\g -> List.length g.choicePoints)
                        |> Expect.equal (Just 0)
            , test "Phantom Dive: different counter amounts on two benched copies that differ are a choice between those two" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A played (aaa_1) Foo to the Bench."
                    , TopLine "A played (aaa_1) Foo to the Bench."
                    , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                    , TopLine "B played (bbb_1) Dragapult ex to the Active Spot."
                    , TopLine "B's (bbb_1) Dragapult ex used Phantom Dive on A's (aaa_1) Foo for 200 damage."
                    , DetailLine "B put 4 damage counters on A's (aaa_1) Foo."
                    , DetailLine "B put 2 damage counters on A's (aaa_1) Foo."
                    ]
                        |> lastGroup
                        |> Maybe.map (\g -> List.map (\cp -> List.map .slot cp.candidates) g.choicePoints)
                        |> Expect.equal (Just [ [ "Bench 1", "Bench 2" ], [ "Bench 1", "Bench 2" ] ])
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
                        { raw = "", action = Action.PutOnTop { player = "A", card = { id = "aaa_1", name = "Bar" } }, details = [], moves = [], effects = [], targets = [], choicePoints = [], problems = [] }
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
        , describe "Legendary Stadiums (two halves)"
            [ test "placing: the attached half and the played half both go hand -> stadium" <|
                \_ ->
                    (movesOf quiet [ TopLine "A attached (me6_95) Legendary Pyroduct to (me6_94) Legendary Pyroduct." ]
                        ++ movesOf quiet [ TopLine "A played (me6_94) Legendary Pyroduct to the Stadium spot." ]
                    )
                        |> shape
                        |> Expect.equal [ ( ZHand, ZStadium, 1 ), ( ZHand, ZStadium, 1 ) ]
            , test "replacing: both halves leave the stadium zone for the discard" <|
                \_ ->
                    movesOf { quiet | stadiumName = Just "Legendary Pyroduct" }
                        [ TopLine "B played (x_1) Risky Ruins to the Stadium spot."
                        , DetailLine "A discarded (me6_94) Legendary Pyroduct."
                        , DetailLine "(me6_95) Legendary Pyroduct was discarded from A's (me6_94) Legendary Pyroduct."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZHand, ZStadium, 1 ), ( ZStadium, ZDiscard, 1 ), ( ZStadium, ZDiscard, 1 ) ]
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
        , describe "Rapid Vernier"
            [ test "the energy it attaches is moved from the player's other Pokémon, not taken from the hand or discard" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A attached (mee_1) Basic Grass Energy to (aaa_1) Foo in the Active Spot."
                            , TopLine "A played (sv5_25) Iron Leaves ex to the Bench."
                            , TopLine "A's (sv5_25) Iron Leaves ex used Rapid Vernier."
                            , DetailLine "A attached (mee_1) Basic Grass Energy to (sv5_25) Iron Leaves ex in the Active Spot."
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map
                            (\g ->
                                ( List.map (\m -> ( m.from, m.to )) g.moves
                                , List.filter (\e -> e == CardDetached 0 { id = "mee_1", name = "Basic Grass Energy" }) g.effects |> List.length
                                )
                            )
                        |> Expect.equal (Just ( [ ( ZActive, ZActive ) ], 1 ))
            ]
        , describe "where a moved energy came from"
            [ test "when two Pokémon could have held the energy it is a choice, with the first guessed" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A played (bbb_1) Bar to the Bench."
                            , TopLine "A played (ccc_1) Baz to the Bench."
                            , TopLine "A attached (mee_1) Basic Grass Energy to (aaa_1) Foo in the Active Spot."
                            , TopLine "A attached (mee_1) Basic Grass Energy to (bbb_1) Bar on the Bench."
                            , TopLine "A played (sv5_25) Iron Leaves ex to the Bench."
                            , TopLine "A's (sv5_25) Iron Leaves ex used Rapid Vernier."
                            , DetailLine "A attached (mee_1) Basic Grass Energy to (sv5_25) Iron Leaves ex on the Bench."
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map (\g -> List.map (\cp -> ( ( cp.line, cp.role ), ( List.length cp.candidates, cp.guess ) )) g.choicePoints)
                        |> Expect.equal (Just [ ( ( 1, 1 ), ( 2, 0 ) ) ])
            , test "the user's choice decides which Pokémon loses the energy" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A played (bbb_1) Bar to the Bench."
                            , TopLine "A attached (mee_1) Basic Grass Energy to (aaa_1) Foo in the Active Spot."
                            , TopLine "A attached (mee_1) Basic Grass Energy to (bbb_1) Bar on the Bench."
                            , TopLine "A played (sv5_25) Iron Leaves ex to the Bench."
                            , TopLine "A's (sv5_25) Iron Leaves ex used Rapid Vernier."
                            , DetailLine "A attached (mee_1) Basic Grass Energy to (sv5_25) Iron Leaves ex on the Bench."
                            ]

                        group =
                            List.length (Enrich.groupSection lines) - 1

                        detachedFrom e =
                            case e of
                                CardDetached iid _ ->
                                    Just iid

                                _ ->
                                    Nothing

                        detached choices =
                            enrichAllWith group choices lines
                                |> List.reverse
                                |> List.head
                                |> Maybe.map (\g -> List.filterMap detachedFrom g.effects)
                    in
                    ( detached Dict.empty, detached (Dict.fromList [ ( ( 1, 1 ), 1 ) ]) )
                        |> Expect.equal ( Just [ 0 ], Just [ 1 ] )
            , test "when only one Pokémon holds the energy there is nothing to choose" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A attached (mee_1) Basic Grass Energy to (aaa_1) Foo in the Active Spot."
                    , TopLine "A played (sv5_25) Iron Leaves ex to the Bench."
                    , TopLine "A's (sv5_25) Iron Leaves ex used Rapid Vernier."
                    , DetailLine "A attached (mee_1) Basic Grass Energy to (sv5_25) Iron Leaves ex on the Bench."
                    ]
                        |> lastGroup
                        |> Maybe.map .choicePoints
                        |> Expect.equal (Just [])
            ]
        , describe "Energy Switch between same-name Pokémon"
            [ test "with one Munkidori holding the energy, it is the source and the other is the target: no choice either way" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A played (bbb_1) Munkidori to the Bench."
                            , TopLine "A played (bbb_1) Munkidori to the Bench."
                            , TopLine "A attached (mee_1) Basic Grass Energy to (bbb_1) Munkidori on the Bench."
                            , TopLine "A played (sv1_173) Energy Switch."
                            , DetailLine "A attached (mee_1) Basic Grass Energy to (bbb_1) Munkidori on the Bench."
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map
                            (\g ->
                                ( g.choicePoints
                                , List.filterMap
                                    (\d ->
                                        case d.action of
                                            Attached { target } ->
                                                target.instance

                                            _ ->
                                                Nothing
                                    )
                                    g.details
                                , List.filterMap
                                    (\e ->
                                        case e of
                                            CardDetached iid _ ->
                                                Just iid

                                            _ ->
                                                Nothing
                                    )
                                    g.effects
                                )
                            )
                        |> Maybe.map (\( c, tgt, src ) -> ( c, ( tgt, src ) ))
                        |> Expect.equal (Just ( [], ( [ 2 ], [ 1 ] ) ))
            ]
        , describe "deciding where an energy came from updates where it goes"
            [ test "the source is asked first, and choosing it changes the suggested target" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (bbb_1) Munkidori to the Bench."
                            , TopLine "A played (bbb_1) Munkidori to the Bench."
                            , TopLine "A played (bbb_1) Munkidori to the Active Spot."
                            , TopLine "A attached (mee_1) Basic Grass Energy to (bbb_1) Munkidori in the Active Spot."
                            , TopLine "A attached (mee_1) Basic Grass Energy to (bbb_1) Munkidori on the Bench."
                            , TopLine "A played (sv1_173) Energy Switch."
                            , DetailLine "A attached (mee_1) Basic Grass Energy to (bbb_1) Munkidori on the Bench."
                            ]

                        switchGroup =
                            List.length (Enrich.groupSection lines) - 1

                        result choices =
                            enrichAllWith switchGroup choices lines
                                |> List.reverse
                                |> List.head
                                |> Maybe.map
                                    (\g ->
                                        ( List.map (\cp -> ( cp.line, cp.role )) g.choicePoints
                                        , List.filterMap
                                            (\d ->
                                                case d.action of
                                                    Attached { target } ->
                                                        target.instance

                                                    _ ->
                                                        Nothing
                                            )
                                            g.details
                                        )
                                    )
                    in
                    ( result Dict.empty, result (Dict.fromList [ ( ( 1, 1 ), 2 ) ]) )
                        |> Expect.equal
                            ( Just ( [ ( 1, 1 ) ], [ 1 ] )
                            , Just ( [ ( 1, 1 ), ( 1, 0 ) ], [ 0 ] )
                            )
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
        , describe "Energy Switch: where the energy came from"
            [ test "the Pokémon the log names as receiving it is not offered as the source" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A played (bbb_1) Bar to the Bench."
                            , TopLine "A played (ccc_1) Baz to the Bench."
                            , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                            , TopLine "A attached (mee_8) Basic Metal Energy to (bbb_1) Bar on the Bench."
                            , TopLine "A attached (mee_8) Basic Metal Energy to (ccc_1) Baz on the Bench."
                            , TopLine "A played (sv1_173) Energy Switch."
                            , DetailLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map (\g -> g.choicePoints |> List.concatMap (\c -> List.map .slot c.candidates))
                        |> Expect.equal (Just [ "Bench 1 · Bar", "Bench 2 · Baz" ])
            ]
        , describe "retreat and promote are one unit"
            [ test "the copy that just retreated is not offered to be promoted again" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (bbb_1) Bar to the Active Spot."
                            , TopLine "A played (bbb_1) Bar to the Bench."
                            , TopLine "A retreated (bbb_1) Bar to the Bench."
                            , TopLine "A's (bbb_1) Bar is now in the Active Spot."
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map .choicePoints
                        |> Expect.equal (Just [])
            ]
        , describe "a switching effect and the promotion after it are one unit too"
            [ test "the copy switched out to the Bench is not offered to come back up" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A played (aaa_1) Foo to the Bench."
                            , TopLine "A played (bbb_1) Bar to the Bench."
                            , TopLine "A's (bbb_1) Bar was switched with A's (aaa_1) Foo to become the Active Pokémon."
                            , TopLine "A's (aaa_1) Foo is now in the Active Spot."
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map .choicePoints
                        |> Expect.equal (Just [])
            ]
        , describe "both players shuffle (Unfair Stamp)"
            [ test "a named-card shuffle next to a count-only one: the count-only one is the opponent's" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A played (sv6_165) Unfair Stamp."
                        , DetailLine "A shuffled (aaa_1) Foo into their deck."
                        , DetailLine "A shuffled 9 cards into their deck."
                        , DetailLine "A drew 5 cards."
                        , BulletLine "(aaa_2) Bar, (aaa_3) Baz"
                        , DetailLine "A drew 2 cards."
                        ]
                        |> List.map (\m -> ( m.player, ( m.from, m.to ), m.count ))
                        |> List.drop 1
                        |> Expect.equal
                            [ ( "A", ( ZHand, ZDeck ), 1 )
                            , ( "B", ( ZHand, ZDeck ), 9 )
                            , ( "A", ( ZDeck, ZHand ), 5 )
                            , ( "B", ( ZDeck, ZHand ), 2 )
                            ]
            ]
        , describe "devolving"
            [ test "the top card goes to the owner's hand, and the Pokémon becomes the card below" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (imp_1) Imp to the Bench."
                            , TopLine "A evolved (imp_1) Imp to (mor_1) Morgrem on the Bench."
                            , TopLine "A evolved (mor_1) Morgrem to (grm_1) Grimm on the Bench."
                            , TopLine "B played (bbb_1) Bar to the Active Spot."
                            , TopLine "B's (bbb_1) Bar used Devolution."
                            , DetailLine "B devolved A's (grm_1) Grimm to (mor_1) Morgrem on the Bench."
                            , DetailLine "B moved B's (grm_1) Grimm to their hand."
                            ]

                        groups =
                            enrichAll lines

                        inst =
                            List.foldl applyGroupToInstances emptyInstances groups
                    in
                    ( lastGroup lines |> Maybe.map (\g -> List.map (\m -> ( m.player, ( m.from, m.to ) )) g.moves)
                    , List.map (\s -> ( s.card.name, List.map .name (Instances.preEvolutions inst s.instance) )) (benchSlots inst "A")
                    )
                        |> Expect.equal
                            ( Just [ ( "A", ( ZBuried, ZUnknown ) ), ( "A", ( ZBench, ZHand ) ) ]
                            , [ ( "Morgrem", [ "Imp" ] ) ]
                            )
            ]
        , describe "Devolution devolves every evolved Pokémon, so there is nothing to choose"
            [ test "each devolve line is the copy that has that card under its top card" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (imp_1) Imp to the Bench."
                            , TopLine "A evolved (imp_1) Imp to (grm_1) Grimm on the Bench."
                            , TopLine "A played (imp_1) Imp to the Bench."
                            , TopLine "A evolved (imp_1) Imp to (mor_1) Morgrem on the Bench."
                            , TopLine "A evolved (mor_1) Morgrem to (grm_1) Grimm on the Bench."
                            , TopLine "B played (bbb_1) Bar to the Active Spot."
                            , TopLine "B's (bbb_1) Bar used Devolution."
                            , DetailLine "B devolved A's (grm_1) Grimm to (mor_1) Morgrem on the Bench."
                            , DetailLine "B moved B's (grm_1) Grimm to their hand."
                            , DetailLine "B devolved A's (grm_1) Grimm to (imp_1) Imp on the Bench."
                            , DetailLine "B moved B's (grm_1) Grimm to their hand."
                            ]

                        devolved g =
                            List.filterMap
                                (\d ->
                                    case d.action of
                                        Devolved { to, instance } ->
                                            Just ( to.name, instance )

                                        _ ->
                                            Nothing
                                )
                                g.details
                    in
                    lastGroup lines
                        |> Maybe.map (\g -> ( devolved g, g.choicePoints ))
                        |> Expect.equal (Just ( [ ( "Morgrem", Just 1 ), ( "Imp", Just 0 ) ], [] ))
            ]
        , describe "an attack that also hits another of the opponent's Pokémon (Shadow Bullet)"
            [ test "the 'took damage' line after it joins the attack, and lands on the benched copy" <|
                \_ ->
                    let
                        lines =
                            two
                                ++ [ TopLine "B played (bbb_1) Marnie's Grimmsnarl ex to the Active Spot."
                                   , TopLine "B's (bbb_1) Marnie's Grimmsnarl ex used Shadow Bullet on A's (aaa_1) Foo for 360 damage."
                                   , TopLine "A's (aaa_1) Foo took 30 damage."
                                   ]
                    in
                    lastGroup lines
                        |> Maybe.map (\g -> ( List.length g.details, List.map (\t -> ( t.line, t.instance )) g.targets, g.choicePoints ))
                        |> Maybe.map (\( n, tg, cp ) -> ( n, ( tg, cp ) ))
                        |> Expect.equal (Just ( 1, ( [ ( 0, 1 ), ( 1, 0 ) ], [] ) ))
            , test "any attack's separate 'took damage' line on the opponent's side joins it (Cruel Arrow)" <|
                \_ ->
                    (two
                        ++ [ TopLine "B played (bbb_1) Bar to the Active Spot."
                           , TopLine "B's (bbb_1) Bar used Cruel Arrow on A's (aaa_1) Foo for 10 damage."
                           , TopLine "A's (aaa_1) Foo took 30 damage."
                           ]
                    )
                        |> lastGroup
                        |> Maybe.map (\g -> List.length g.details)
                        |> Expect.equal (Just 1)
            , test "damage the attacker takes itself (recoil) keeps its line apart" <|
                \_ ->
                    (two
                        ++ [ TopLine "B played (bbb_1) Bar to the Active Spot."
                           , TopLine "B's (bbb_1) Bar used Tackle on A's (aaa_1) Foo for 10 damage."
                           , TopLine "B's (bbb_1) Bar took 30 damage."
                           ]
                    )
                        |> lastGroup
                        |> Maybe.map (\g -> List.length g.details)
                        |> Expect.equal (Just 0)
            ]
        , describe "Handheld Fan"
            [ test "the energy it moves comes off the Active Pokémon, even if a benched one holds the same card" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Bench."
                            , TopLine "A played (aaa_2) Bar to the Active Spot."
                            , TopLine "A played (bbb_1) Baz to the Bench."
                            , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                            , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_2) Bar in the Active Spot."
                            , TopLine "(sv6_150_ph) Handheld Fan was activated."
                            , DetailLine "A attached (mee_8) Basic Metal Energy to (bbb_1) Baz on the Bench."
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map
                            (\g ->
                                ( List.map (\m -> ( m.from, m.to )) g.moves
                                , List.filter (\e -> e == CardDetached 1 { id = "mee_8", name = "Basic Metal Energy" }) g.effects |> List.length
                                )
                            )
                        |> Expect.equal (Just ( [ ( ZActive, ZBench ) ], 1 ))
            ]
        , describe "Iono"
            [ test "the draw that shows its cards is the recorder's, the one that doesn't is the opponent's" <|
                \_ ->
                    lastGroup
                        [ TopLine "B played (sv4-5_80) Iono."
                        , DetailLine "B shuffled their hand."
                        , DetailLine "B drew 3 cards."
                        , BulletLine "(aaa_1) Foo, (aaa_2) Bar, (aaa_3) Baz"
                        , DetailLine "B drew a card."
                        ]
                        |> Maybe.map (\g -> List.filterMap (\m -> if m.to == ZHand then Just ( m.player, m.count ) else Nothing) g.moves)
                        |> Expect.equal (Just [ ( "A", 3 ), ( "B", 1 ) ])
            , test "an unknown card going into the recorder's hand is flagged" <|
                \_ ->
                    lastGroup
                        [ TopLine "A played (sss_1) Foo."
                        , DetailLine "A drew 2 cards."
                        ]
                        |> Maybe.map (\g -> List.length g.problems)
                        |> Expect.equal (Just 1)
            ]
        , describe "choices within one group"
            [ test "two identical copies: the first attach needs no choice, the second does (they differ now)" <|
                \_ ->
                    lastGroup
                        [ TopLine "A played (aaa_1) Foo to the Bench."
                        , TopLine "A played (aaa_1) Foo to the Bench."
                        , TopLine "A's (bbb_1) Bar used Turbo."
                        , DetailLine "A attached (mee_1) Basic Fire Energy to (aaa_1) Foo on the Bench."
                        , DetailLine "A attached (mee_1) Basic Fire Energy to (aaa_1) Foo on the Bench."
                        ]
                        |> Maybe.map (\g -> List.map .line g.choicePoints)
                        |> Expect.equal (Just [ 2 ])
            ]
        , describe "knocking out an Active copy"
            [ test "the Active Dreepy knocked out leaves play even with a benched twin" <|
                \_ ->
                    let
                        board =
                            boardAfter
                                [ TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A played (ddd_1) Dreepy to the Bench."
                                , TopLine "A played (ddd_1) Dreepy to the Bench."
                                , TopLine "B played (bbb_1) Boss's Orders."
                                , DetailLine "A's (ddd_1) Dreepy was switched with A's (aaa_1) Foo to become the Active Pokémon."
                                , TopLine "A's (ddd_1) Dreepy is now in the Active Spot."
                                , TopLine "B's (bbb_2) Bar used Hit on A's (ddd_1) Dreepy for 160 damage."
                                , TopLine "A's (ddd_1) Dreepy was Knocked Out!"
                                ]
                    in
                    ( activeName board, List.length (benchSlots board "A") )
                        |> Expect.equal ( Nothing, 2 )
            ]
        , describe "identical hits on every copy"
            [ test "as many identical damage lines as copies in play need no choice" <|
                \_ ->
                    lastGroup
                        [ TopLine "A played (aaa_1) Foo to the Bench."
                        , TopLine "A attached (mee_1) Basic Fire Energy to (aaa_1) Foo on the Bench."
                        , TopLine "A played (aaa_1) Foo to the Bench."
                        , TopLine "B's (bbb_1) Bar used Splash on A's (ccc_1) Baz for 10 damage."
                        , DetailLine "A's (aaa_1) Foo took 110 damage."
                        , DetailLine "A's (aaa_1) Foo took 110 damage."
                        ]
                        |> Maybe.map (\g -> List.length g.choicePoints)
                        |> Expect.equal (Just 0)
            ]
        , describe "identical counters on every copy"
            [ test "as many identical counter lines as copies in play need no choice" <|
                \_ ->
                    lastGroup
                        [ TopLine "A played (aaa_1) Foo to the Bench."
                        , TopLine "A attached (mee_1) Basic Fire Energy to (aaa_1) Foo on the Bench."
                        , TopLine "A played (aaa_1) Foo to the Bench."
                        , TopLine "B's (bbb_1) Bar used Spin."
                        , DetailLine "B put 4 damage counters on A's (aaa_1) Foo."
                        , DetailLine "B put 4 damage counters on A's (aaa_1) Foo."
                        ]
                        |> Maybe.map (\g -> List.length g.choicePoints)
                        |> Expect.equal (Just 0)
            ]
        , describe "Wally's Compassion"
            [ test "the Energy it puts into the hand comes off the healed Pokémon, not the discard pile" <|
                \_ ->
                    lastGroup
                        [ TopLine "A played (aaa_1) Foo to the Active Spot."
                        , TopLine "A attached (mee_1) Basic Fire Energy to (aaa_1) Foo in the Active Spot."
                        , TopLine "A attached (mee_1) Basic Fire Energy to (aaa_1) Foo in the Active Spot."
                        , TopLine "A played (me1_186) Wally's Compassion."
                        , DetailLine "A's (aaa_1) Foo healed 210 damage."
                        , DetailLine "A moved A's 2 cards to their hand."
                        , BulletLine "(mee_1) Basic Fire Energy, (mee_1) Basic Fire Energy"
                        ]
                        |> Maybe.map (\g -> List.map (\m -> ( m.from, m.to, List.length m.cards )) (List.filter (\m -> m.to == ZHand) g.moves))
                        |> Expect.equal (Just [ ( ZActive, ZHand, 1 ), ( ZActive, ZHand, 1 ) ])
            ]
        , describe "Volt Cyclone choices"
            [ test "the energy always comes off the Active attacker: no question even when a benched Pokémon holds the same energy" <|
                \_ ->
                    lastGroup
                        [ TopLine "A played (sv6_77) Iron Thorns ex to the Active Spot."
                        , TopLine "A played (aaa_1) Foo to the Bench."
                        , TopLine "A attached (mee_12) Basic Lightning Energy to (sv6_77) Iron Thorns ex in the Active Spot."
                        , TopLine "A attached (mee_12) Basic Lightning Energy to (aaa_1) Foo on the Bench."
                        , TopLine "A attached (mee_12) Basic Lightning Energy to (sv6_77) Iron Thorns ex in the Active Spot."
                        , TopLine "A's (sv6_77) Iron Thorns ex used Volt Cyclone on B's (bbb_1) Baz for 140 damage."
                        , DetailLine "A attached (mee_12) Basic Lightning Energy to (aaa_1) Foo on the Bench."
                        ]
                        |> Maybe.map (\g -> List.filter (\c -> c.role == 1) g.choicePoints |> List.length)
                        |> Expect.equal (Just 0)
            ]
        , describe "Delightful Kiss"
            [ test "both energy go to the same Pokémon: one choice, the second attach follows the first" <|
                \_ ->
                    lastGroup
                        [ TopLine "A played (aaa_1) Foo to the Bench."
                        , TopLine "A played (aaa_1) Foo to the Bench."
                        , TopLine "A attached (mee_2) Basic Water Energy to (aaa_1) Foo on the Bench."
                        , TopLine "A's (sv8_75_ph) Smoochum used Delightful Kiss."
                        , DetailLine "A attached (mee_1) Basic Psychic Energy to (aaa_1) Foo on the Bench."
                        , DetailLine "A attached (mee_1) Basic Psychic Energy to (aaa_1) Foo on the Bench."
                        ]
                        |> Maybe.map
                            (\g ->
                                ( List.map .line g.choicePoints
                                , List.filterMap
                                    (\d ->
                                        case d.action of
                                            Attached { target } ->
                                                target.instance

                                            _ ->
                                                Nothing
                                    )
                                    g.details
                                    |> List.length
                                )
                            )
                        |> Expect.equal (Just ( [ 1 ], 2 ))
            ]
        , describe "Angelite"
            [ test "the Pokémon shuffled off the opponent's Bench take their attached cards with them" <|
                \_ ->
                    enrichAll
                        [ TopLine "B played (aaa_1) Foo to the Bench."
                        , TopLine "B played (aaa_1) Foo to the Bench."
                        , TopLine "B attached (mee_1) Basic Fire Energy to (aaa_1) Foo on the Bench."
                        , TopLine "A's (sv8_86) Sylveon ex used Angelite."
                        , DetailLine "A shuffled 2 cards into their deck."
                        , BulletLine "(aaa_1) Foo, (aaa_1) Foo"
                        ]
                        |> List.reverse
                        |> List.head
                        |> Maybe.map (\g -> List.map (\m -> ( m.player, m.from, m.to )) g.moves)
                        |> Expect.equal
                            (Just
                                [ ( "B", ZBench, ZDeck )
                                , ( "B", ZBench, ZDeck )
                                , ( "B", ZBench, ZDeck )
                                ]
                            )
            ]
        , describe "Seek Inspiration"
            [ test "the card moved to the discard pile comes off the deck" <|
                \_ ->
                    movesOf quiet
                        [ TopLine "A's (sv7_58) Slowking used Seek Inspiration."
                        , DetailLine "A moved A's (sv6-5_47) Kyurem to the discard pile."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZDeck, ZDiscard, 1 ) ]
            ]
        , describe "a discard cost from a hand the log hides (Earthen Vessel, no CardKnowledge entry needed)"
            [ test "the card it discards is paid from the hand" <|
                \_ ->
                    movesOf { quiet | handHasHidden = \_ -> True }
                        [ TopLine "A played (sv8-5_106) Earthen Vessel."
                        , DetailLine "A discarded (sve_5) Basic Psychic Energy."
                        ]
                        |> shape
                        |> Expect.equal [ ( ZHand, ZDiscard, 1 ), ( ZHand, ZDiscard, 1 ) ]
            ]
        , describe "Volt Cyclone"
            [ test "the energy it moves to the Bench comes off the Active attacker" <|
                \_ ->
                    lastGroup
                        [ TopLine "A played (aaa_1) Foo to the Bench."
                        , TopLine "A played (sv6_196) Iron Thorns ex to the Active Spot."
                        , TopLine "A attached (mee_12) Basic Lightning Energy to (sv6_196) Iron Thorns ex in the Active Spot."
                        , TopLine "A's (sv6_196) Iron Thorns ex used Volt Cyclone on B's (bbb_1) Baz for 140 damage."
                        , DetailLine "A attached (mee_12) Basic Lightning Energy to (aaa_1) Foo on the Bench."
                        ]
                        |> Maybe.map (\g -> List.map (\m -> ( m.from, m.to )) g.moves)
                        |> Expect.equal (Just [ ( ZActive, ZBench ) ])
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
        , describe "knocking out one of two same-name Pokémon uses the listed discards"
            [ test "the copy holding an energy the knock out doesn't list is not the suggestion, and the board is not rearranged" <|
                \_ ->
                    let
                        lines =
                            two
                                ++ [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                                   , TopLine "A's (aaa_1) Foo was Knocked Out!"
                                   ]

                        inst =
                            boardAfter lines
                    in
                    -- The bare benched copy (0) is the suggestion. The one holding the
                    -- energy (1) stays where it was: the Active Spot.
                    ( lastGroup lines |> Maybe.map .choicePoints
                    , ( activeName inst, List.map .instance (benchSlots inst "A") )
                    )
                        |> Expect.equal ( Just [], ( Just "Foo", [] ) )
            , test "with nothing listed, the copy holding an energy is ruled out, so no choice" <|
                \_ ->
                    let
                        lines =
                            two
                                ++ [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                                   , TopLine "A's (aaa_1) Foo was Knocked Out!"
                                   ]
                    in
                    lastGroup lines
                        |> Maybe.map (\g -> List.length g.choicePoints)
                        |> Expect.equal (Just 0)
            , test "of two copies whose attachments are all listed, only the one the whole list matches is offered" <|
                \_ ->
                    -- Both copies have all their attachments listed (one has none), but the
                    -- list holds an energy only one of them has: that one is the match.
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A played (aaa_1) Foo to the Bench."
                    , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                    , TopLine "A's (aaa_1) Foo was Knocked Out!"
                    , DetailLine "1 cards were discarded from A's (aaa_1) Foo."
                    , BulletLine "(mee_8) Basic Metal Energy"
                    ]
                        |> lastGroup
                        |> Maybe.map
                            (\g ->
                                ( g.choicePoints
                                , case g.action of
                                    KnockedOut { pokemon } ->
                                        pokemon.instance

                                    _ ->
                                        Nothing
                                )
                            )
                        |> Expect.equal (Just ( [], Just 1 ))
            , test "when both copies fit it is a choice, with the Active copy guessed" <|
                \_ ->
                    (two ++ [ TopLine "A's (aaa_1) Foo was Knocked Out!" ])
                        |> lastGroup
                        |> Maybe.map (\g -> List.map (\cp -> ( List.map .slot cp.candidates, cp.guess )) g.choicePoints)
                        |> Expect.equal (Just [ ( [ "Active", "Bench 1" ], 1 ) ])
            ]
        , describe "problems: where the log and our picture of the board disagree"
            [ test "a line about a Pokémon that is not in play is a problem" <|
                \_ ->
                    [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot." ]
                        |> lastGroup
                        |> Maybe.map (\g -> List.map .line (lineProblems g))
                        |> Expect.equal (Just [ 0 ])
            , test "a line about a Pokémon that is in play is not" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                    ]
                        |> lastGroup
                        |> Maybe.map lineProblems
                        |> Expect.equal (Just [])
            , test "a knock out whose listed discards are exactly what the Pokémon holds is fine" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                    , TopLine "A's (aaa_1) Foo was Knocked Out!"
                    , DetailLine "1 cards were discarded from A's (aaa_1) Foo."
                    , BulletLine "(mee_8) Basic Metal Energy"
                    ]
                        |> lastGroup
                        |> Maybe.map lineProblems
                        |> Expect.equal (Just [])
            , test "a knock out whose list leaves out an attached card is a problem" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                    , TopLine "A's (aaa_1) Foo was Knocked Out!"
                    ]
                        |> lastGroup
                        |> Maybe.map (\g -> List.map .line (lineProblems g))
                        |> Expect.equal (Just [ 0 ])
            , test "a knock out that lists a card the Pokémon isn't recorded as holding is a problem" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A's (aaa_1) Foo was Knocked Out!"
                    , DetailLine "1 cards were discarded from A's (aaa_1) Foo."
                    , BulletLine "(mee_8) Basic Metal Energy"
                    ]
                        |> lastGroup
                        |> Maybe.map (\g -> List.length (lineProblems g))
                        |> Expect.equal (Just 1)
            , test "a mismatch the user has settled by choosing is not flagged" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A's (aaa_1) Foo was Knocked Out!"
                            , DetailLine "1 cards were discarded from A's (aaa_1) Foo."
                            , BulletLine "(mee_8) Basic Metal Energy"
                            ]
                    in
                    enrichAllWith 1 (Dict.fromList [ ( ( 0, 0 ), 0 ) ]) lines
                        |> List.reverse
                        |> List.head
                        |> Maybe.map lineProblems
                        |> Expect.equal (Just [])
            , test "a discard of a card the Pokémon isn't recorded as holding is a problem" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "(mee_8) Basic Metal Energy was discarded from A's (aaa_1) Foo."
                    ]
                        |> lastGroup
                        |> Maybe.map (\g -> List.length (lineProblems g))
                        |> Expect.equal (Just 1)
            ]
        , describe "card count problems"
            [ test "a card that appears from nowhere makes a count problem at the group that did it" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot." ]
                        |> lastGroup
                        |> Maybe.map (\g -> List.map .message (List.filter (\p -> String.startsWith "Card count:" p.message) g.problems))
                        |> Expect.equal (Just [ "Card count: A has 61 cards instead of 60 (deck 60, prizes 0, hand 0, active 1, bench 0, attached 0, discard 0, stadium 0, buried 0)." ])
            , test "the same mismatch is not reported again by the groups after it" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A ended their turn."
                    ]
                        |> enrichAll
                        |> List.map (\g -> List.length (List.filter (\p -> String.startsWith "Card count: A" p.message) g.problems))
                        |> Expect.equal [ 1, 0 ]
            ]
        , describe "choices between same-name Pokémon"
            [ test "a line naming a Pokémon of which two copies are in play is a choice point" <|
                \_ ->
                    (two ++ [ TopLine "A's (aaa_1) Foo was Knocked Out!" ])
                        |> lastGroup
                        |> Maybe.map
                            (\g ->
                                List.map (\cp -> ( ( cp.line, cp.role ), ( List.map .slot cp.candidates, cp.decided ) )) g.choicePoints
                            )
                        |> Expect.equal (Just [ ( ( 0, 0 ), ( [ "Active", "Bench 1" ], False ) ) ])
            , test "a line naming the only copy is not a choice point" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A's (aaa_1) Foo was Knocked Out!"
                    ]
                        |> lastGroup
                        |> Maybe.map .choicePoints
                        |> Expect.equal (Just [])
            , test "the user's choice overrides the guess, and is reported as decided" <|
                \_ ->
                    let
                        lines =
                            two ++ [ TopLine "A's (aaa_1) Foo was Knocked Out!" ]

                        koGroup =
                            List.length (Enrich.groupSection lines) - 1

                        result =
                            enrichAllWith koGroup (Dict.fromList [ ( ( 0, 0 ), 0 ) ]) lines
                                |> List.reverse
                                |> List.head
                    in
                    result
                        |> Maybe.map
                            (\g ->
                                ( case g.action of
                                    KnockedOut { pokemon } ->
                                        pokemon.instance

                                    _ ->
                                        Nothing
                                , List.map (\cp -> ( cp.guess, cp.chosen, cp.decided )) g.choicePoints
                                )
                            )
                        |> Expect.equal (Just ( Just 0, [ ( 1, 0, True ) ] ))
            , test "a choice changes which copy survives" <|
                \_ ->
                    let
                        lines =
                            two ++ [ TopLine "A's (aaa_1) Foo was Knocked Out!" ]

                        koGroup =
                            List.length (Enrich.groupSection lines) - 1

                        board choices =
                            enrichAllWith koGroup choices lines
                                |> List.foldl applyGroupToInstances emptyInstances
                                |> (\inst -> ( activeName inst, List.map .instance (benchSlots inst "A") ))
                    in
                    ( board Dict.empty, board (Dict.fromList [ ( ( 0, 0 ), 0 ) ]) )
                        |> Expect.equal ( ( Nothing, [ 0 ] ), ( Just "Foo", [] ) )
            , test "two interchangeable benched copies are no choice at all" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A played (bbb_1) Baz to the Bench."
                    , TopLine "A played (bbb_1) Baz to the Bench."
                    , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                    , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                    , TopLine "A's (bbb_1) Baz was Knocked Out!"
                    ]
                        |> lastGroup
                        |> Maybe.map .choicePoints
                        |> Expect.equal (Just [])
            , test "benched copies holding different cards: the list a knock out gives picks the one it matches" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A played (bbb_1) Baz to the Bench."
                    , TopLine "A played (bbb_1) Baz to the Bench."
                    , TopLine "A attached (mee_8) Basic Metal Energy to (bbb_1) Baz on the Bench."
                    , TopLine "A's (bbb_1) Baz was Knocked Out!"
                    , DetailLine "1 cards were discarded from A's (bbb_1) Baz."
                    , BulletLine "(mee_8) Basic Metal Energy"
                    ]
                        |> lastGroup
                        |> Maybe.map (\g -> List.length g.choicePoints)
                        |> Expect.equal (Just 0)
            , test "benched copies holding different cards are a choice for a line that does not tell them apart" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A played (bbb_1) Baz to the Bench."
                    , TopLine "A played (bbb_1) Baz to the Bench."
                    , TopLine "A attached (mee_8) Basic Metal Energy to (bbb_1) Baz on the Bench."
                    , TopLine "B put 3 damage counters on A's (bbb_1) Baz."
                    ]
                        |> lastGroup
                        |> Maybe.map (\g -> List.length g.choicePoints)
                        |> Expect.equal (Just 1)
            , test "an attach that names the Active Spot can only be the Active copy" <|
                \_ ->
                    (two ++ [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot." ])
                        |> lastGroup
                        |> Maybe.map .choicePoints
                        |> Expect.equal (Just [])
            , test "an attach that names the Bench among copies on the Bench is a choice, but not against the Active one" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A played (aaa_1) Foo to the Bench."
                    , TopLine "A played (aaa_1) Foo to the Bench."
                    , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                    , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                    , TopLine "A attached (mee_9) Basic Fire Energy to (aaa_1) Foo on the Bench."
                    ]
                        |> lastGroup
                        |> Maybe.map (\g -> List.map (\cp -> List.map .slot cp.candidates) g.choicePoints)
                        |> Expect.equal (Just [ [ "Bench 1", "Bench 2" ] ])
            , test "a discard of a card only one copy holds is not a choice" <|
                \_ ->
                    (two
                        ++ [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                           , TopLine "(mee_8) Basic Metal Energy was discarded from A's (aaa_1) Foo."
                           ]
                    )
                        |> lastGroup
                        |> Maybe.map .choicePoints
                        |> Expect.equal (Just [])
            , test "only the copy that holds every listed card can be the one discarded from" <|
                \_ ->
                    let
                        lines =
                            two
                                ++ [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                                   , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                                   , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                                   , TopLine "B's (bbb_1) Bar used Bellowing Thunder."
                                   , DetailLine "2 cards were discarded from A's (aaa_1) Foo."
                                   , BulletLine "(mee_8) Basic Metal Energy, (mee_8) Basic Metal Energy"
                                   ]
                    in
                    lastGroup lines
                        |> Maybe.map
                            (\g ->
                                ( g.choicePoints
                                , List.filterMap
                                    (\d ->
                                        case d.action of
                                            NCardsDiscardedFrom { pokemon } ->
                                                pokemon.instance

                                            _ ->
                                                Nothing
                                    )
                                    g.details
                                )
                            )
                        |> Expect.equal (Just ( [], [ 1 ] ))
            , test "the retreat cost is paid by the Pokémon that retreated, so it is not a choice" <|
                \_ ->
                    (two
                        ++ [ TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                           , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                           , TopLine "A retreated (aaa_1) Foo to the Bench."
                           , DetailLine "(mee_8) Basic Metal Energy was discarded from A's (aaa_1) Foo."
                           ]
                    )
                        |> enrichAll
                        |> List.reverse
                        |> List.head
                        |> Maybe.map (\g -> List.length (List.filter (\cp -> cp.line == 1) g.choicePoints))
                        |> Expect.equal (Just 0)
            , test "benched copies with different damage are a choice" <|
                \_ ->
                    [ TopLine "A played (aaa_1) Foo to the Active Spot."
                    , TopLine "A played (bbb_1) Baz to the Bench."
                    , TopLine "A played (bbb_1) Baz to the Bench."
                    , TopLine "B's (ccc_1) Qux used Spread."
                    , DetailLine "B put 3 damage counters on A's (bbb_1) Baz."
                    , TopLine "A's (bbb_1) Baz was Knocked Out!"
                    ]
                        |> lastGroup
                        |> Maybe.map (\g -> List.length g.choicePoints)
                        |> Expect.equal (Just 1)
            , test "an Active copy and a benched copy are always a choice, even if otherwise identical" <|
                \_ ->
                    (two ++ [ TopLine "A's (aaa_1) Foo was Knocked Out!" ])
                        |> lastGroup
                        |> Maybe.map (\g -> List.length g.choicePoints)
                        |> Expect.equal (Just 1)
            , test "an extra 'took damage' under an attack that names its defender hits a benched copy" <|
                \_ ->
                    let
                        lines =
                            two
                                ++ [ TopLine "B played (bbb_1) Bar to the Active Spot."
                                   , TopLine "B's (bbb_1) Bar used Torrential Pump on A's (aaa_1) Foo for 100 damage."
                                   , DetailLine "A's (aaa_1) Foo took 120 damage."
                                   ]
                    in
                    lastGroup lines
                        |> Maybe.map
                            (\g ->
                                ( List.map (\t -> ( t.line, t.instance )) g.targets
                                , g.choicePoints
                                )
                            )
                        |> Expect.equal (Just ( [ ( 0, 1 ), ( 1, 0 ) ], [] ))
            , test "with two benched copies the extra hit is a choice between those, not the Active one" <|
                \_ ->
                    let
                        lines =
                            [ TopLine "A played (aaa_1) Foo to the Bench."
                            , TopLine "A played (aaa_1) Foo to the Bench."
                            , TopLine "A played (aaa_1) Foo to the Active Spot."
                            , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                            , TopLine "B played (bbb_1) Bar to the Active Spot."
                            , TopLine "B's (bbb_1) Bar used Torrential Pump on A's (aaa_1) Foo for 100 damage."
                            , DetailLine "A's (aaa_1) Foo took 120 damage."
                            ]
                    in
                    lastGroup lines
                        |> Maybe.map (\g -> List.map (\cp -> ( cp.line, List.map .slot cp.candidates )) g.choicePoints)
                        |> Expect.equal (Just [ ( 1, [ "Bench 1", "Bench 2" ] ) ])
            , test "damage from an attack that names no defender, with two copies in play, is a choice (Active guessed)" <|
                \_ ->
                    (two
                        ++ [ TopLine "B played (bbb_1) Bar to the Active Spot."
                           , TopLine "B's (bbb_1) Bar used Seek Inspiration."
                           , DetailLine "B chose Thunder Raid"
                           , DetailLine "A's (aaa_1) Foo took 210 damage."
                           ]
                    )
                        |> lastGroup
                        |> Maybe.map (\g -> List.map (\cp -> ( ( cp.line, List.map .slot cp.candidates ), ( cp.guess, cp.decided ) )) g.choicePoints)
                        |> Expect.equal (Just [ ( ( 2, [ "Active", "Bench 1" ] ), ( 1, False ) ) ])
            , test "counters can only be moved off a copy with that much damage, and onto a different one" <|
                \_ ->
                    let
                        lines =
                            two
                                ++ [ TopLine "B played (bbb_1) Bar to the Active Spot."
                                   , TopLine "B's (bbb_1) Bar used Tackle on A's (aaa_1) Foo for 100 damage."
                                   , TopLine "A's (aaa_1) Foo used Adrena-Brain."
                                   , DetailLine "A moved 3 damage counters from A's (aaa_1) Foo to A's (aaa_1) Foo."
                                   ]
                    in
                    lastGroup lines
                        |> Maybe.map
                            (\g ->
                                ( g.choicePoints
                                , List.map (\t -> ( t.line, t.instance )) (List.filter (\t -> t.line == 1) g.targets)
                                )
                            )
                        |> Expect.equal (Just ( [], [ ( 1, 1 ), ( 1, 0 ) ] ))
            , test "moving damage counters off one of two copies with no damage is a choice for the source only, as the target must be the other" <|
                \_ ->
                    (two
                        ++ [ TopLine "A's (aaa_1) Foo used Adrena-Brain."
                           , DetailLine "A moved 3 damage counters from A's (aaa_1) Foo to A's (aaa_1) Foo."
                           ]
                    )
                        |> lastGroup
                        |> Maybe.map (\g -> List.map (\cp -> ( cp.line, cp.role )) g.choicePoints)
                        |> Expect.equal (Just [ ( 1, 0 ) ])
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
                            , choicePoints = []
                            , problems = []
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
                            , choicePoints = []
                            , problems = []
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
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    applyGroupToDiscard "A" emptyDiscard group
                        |> .red
                        |> Expect.equal [ bar ]
            ]
        ]
