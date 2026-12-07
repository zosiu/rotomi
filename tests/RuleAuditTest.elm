module RuleAuditTest exposing (suite)

import CardKnowledge exposing (Rule(..), Target(..))
import Expect
import Json.Decode as Decode
import RuleAudit exposing (Card, Need(..), Source(..), Status(..))
import Test exposing (Test, describe, test)


pokemon : String -> List { name : String, text : String } -> List { name : String, text : String } -> Card
pokemon name abilities attacks =
    { name = name, set = "TST", number = "1", kind = "Pok\u{00E9}mon", subtype = "Basic", abilities = abilities, attacks = attacks, text = "" }


trainer : String -> String -> Card
trainer name text =
    { name = name, set = "TST", number = "2", kind = "Trainer", subtype = "Item", abilities = [], attacks = [], text = text }


options : RuleAudit.Options
options =
    { category = Nothing, only = Nothing, offset = 0, limit = 0 }


run : List Card -> RuleAudit.Report
run cards =
    RuleAudit.audit { cards = cards, decisions = [], fixtures = [], options = options }


suite : Test
suite =
    describe "RuleAudit"
        [ describe "classify: the rule a real card text needs"
            [ test "Eelektrik's Dynamotor attaches from the discard pile" <|
                \_ ->
                    RuleAudit.classify "Once during your turn, you may attach a Basic [ L ] Energy card from your discard pile to 1 of your Benched Pok\u{00E9}mon."
                        |> Expect.equal [ NeedsRule AttachesFromDiscard ]
            , test "Brilliant Blender discards from the deck" <|
                \_ ->
                    RuleAudit.classify "Search your deck for up to 5 cards and discard them. Then, shuffle your deck."
                        |> Expect.equal [ NeedsRule DiscardsFromDeck ]
            , test "discarding attached Tools from play is no deck discard (Tool Scrapper)" <|
                \_ ->
                    RuleAudit.classify "Choose up to 2 Pok\u{00E9}mon Tool cards attached to Pok\u{00E9}mon in play and discard them."
                        |> Expect.equal []
            , test "Solar Transfer moves Energy between the player's Pokémon" <|
                \_ ->
                    RuleAudit.classify "As often as you like during your turn, you may use this Ability. Move a Basic [ G ] Energy from 1 of your Pok\u{00E9}mon to another of your Pok\u{00E9}mon."
                        |> Expect.equal [ NeedsRule AttachesFromBoard ]
            , test "Rapid Vernier moves Energy from the player's other Pokémon to this one" <|
                \_ ->
                    RuleAudit.classify "When you play this Pok\u{00E9}mon from your hand onto your Bench during your turn, you may switch it with your Active Pok\u{00E9}mon. If you do, you may move any amount of Energy from your other Pok\u{00E9}mon to this Pok\u{00E9}mon."
                        |> Expect.equal [ NeedsRule AttachesFromBoard ]
            , test "a Pokémon that merely moves (a trigger) while attaching from the hand is not moving Energy" <|
                \_ ->
                    RuleAudit.classify "Once during your turn, when this Pok\u{00E9}mon moves from the Active Spot to your Bench, you may use this Ability. Attach up to 2 Basic [ W ] Energy cards from your hand to this Pok\u{00E9}mon."
                        |> Expect.equal []
            , test "moving Energy from this Pokémon needs the board rule and the nice-to-have FromActive target" <|
                \_ ->
                    RuleAudit.classify "Move an Energy from this Pok\u{00E9}mon to 1 of your Benched Pok\u{00E9}mon."
                        |> Expect.equal [ NeedsRule AttachesFromBoard, NeedsTarget FromActive ]
            , test "moving damage counters is no Energy move, though the text mentions Energy first (Munkidori's Adrena-Brain)" <|
                \_ ->
                    RuleAudit.classify "Once during your turn, if this Pok\u{00E9}mon has any [ D ] Energy attached, you may move up to 3 damage counters from 1 of your Pok\u{00E9}mon to 1 of your opponent's Pok\u{00E9}mon."
                        |> Expect.equal []
            , test "Penny puts a Pokémon and its attached cards into the hand" <|
                \_ ->
                    RuleAudit.classify "Put 1 of your Basic Pok\u{00E9}mon and all attached cards into your hand."
                        |> Expect.equal [ NeedsRule ReturnsFromBoardToHand ]
            , test "attached Energy as a condition of a search is not a return to the hand (Alcremie)" <|
                \_ ->
                    RuleAudit.classify "Search your deck for up to 5 Pok\u{00E9}mon that are the same type as any Basic Energy attached to this Pok\u{00E9}mon, reveal them, and put them into your hand. Then, shuffle your deck."
                        |> Expect.equal []
            , test "putting an attached Energy into the hand takes it off the board (Chien-Pao)" <|
                \_ ->
                    RuleAudit.classify "Put an Energy attached to this Pok\u{00E9}mon into your hand."
                        |> Expect.equal [ NeedsRule ReturnsFromBoardToHand ]
            , test "an Energy that puts itself into the hand leaves the board (Nitro Fire Energy)" <|
                \_ ->
                    RuleAudit.classify "As long as this card is attached to a Pok\u{00E9}mon, it provides [ R ] Energy. If this card is discarded by an effect of an attack used by the [ R ] Pok\u{00E9}mon this card is attached to, put this card into your hand after attack damage and effects."
                        |> Expect.equal [ NeedsRule ReturnsFromBoardToHand ]
            , test "Phantom Dive puts counters on the Bench" <|
                \_ ->
                    RuleAudit.classify "Put 6 damage counters on your opponent's Benched Pok\u{00E9}mon in any way you like."
                        |> Expect.equal [ NeedsTarget CountersOnBench ]
            , test "a text that only mentions counters on the Active Pokémon places none (Annihilape's Lose Cool)" <|
                \_ ->
                    RuleAudit.classify "If this Pok\u{00E9}mon has 2 or more damage counters on it, attacks used by this Pok\u{00E9}mon do 120 more damage to your opponent's Active Pok\u{00E9}mon ."
                        |> Expect.equal []
            , test "counters per damage counter on the Active Pokémon place none (Liepard)" <|
                \_ ->
                    RuleAudit.classify "This attack does 20 damage for each damage counter on your opponent's Active Pok\u{00E9}mon."
                        |> Expect.equal []
            , test "placing counters on 1 of the opponent's Benched Pokémon is a bench target (Annihilape's Destined Fight)" <|
                \_ ->
                    RuleAudit.classify "Place 5 damage counters on 1 of your opponent's Benched Pok\u{00E9}mon."
                        |> Expect.equal [ NeedsTarget CountersOnBench ]
            , test "Super Rod shuffles from the discard pile" <|
                \_ ->
                    RuleAudit.classify "Put up to 3 in any combination of Pok\u{00E9}mon and Basic Energy cards from your discard pile into your deck."
                        |> Expect.equal [ NeedsRule ShufflesFromDiscard ]
            , test "putting the Pok\u{00E9}mon into the deck, then taking cards into the hand, is not a return to the hand (Eldegoss)" <|
                \_ ->
                    RuleAudit.classify "Put this Pok\u{00E9}mon and all attached cards into your deck. If you do, search your deck for up to 3 cards and put them into your hand. Then, shuffle your deck."
                        |> List.member (NeedsRule ReturnsFromBoardToHand)
                        |> Expect.equal False
            , test "shuffling a card from the opponent's hand into their deck is not their Bench (Watchog)" <|
                \_ ->
                    RuleAudit.classify "For each heads, choose a card you find there and shuffle it into your opponent's deck."
                        |> Expect.equal []
            , test "shuffling revealed deck cards back is not their Bench (Persian ex)" <|
                \_ ->
                    RuleAudit.classify "Reveal the top 10 cards of your opponent's deck. Shuffle the revealed cards into your opponent's deck."
                        |> List.member (NeedsRule ShufflesOpponentBench)
                        |> Expect.equal False
            , test "shuffling the counted Energy back into the deck is ShufflesFromDiscard (Kyogre)" <|
                \_ ->
                    RuleAudit.classify "This attack does 20 damage for each Basic [ W ] Energy card in your discard pile. Then, shuffle those cards into your deck."
                        |> Expect.equal [ NeedsRule ShufflesFromDiscard ]
            , test "a Trainer discarded instead of being used is no opponent hand discard (Seismitoad)" <|
                \_ ->
                    RuleAudit.classify "Whenever they try to use a Trainer card from their hand, they flip a coin. If tails, your opponent discards that Trainer card instead of using it."
                        |> List.member (NeedsRule DiscardsFromOpponentHand)
                        |> Expect.equal False
            , test "both players discarding from their hands is structural, not the opponent rule (Porygon, Hand Trimmer)" <|
                \_ ->
                    let
                        text =
                            "Discard a card from your hand. If you do, your opponent discards a card from their hand."
                    in
                    ( RuleAudit.classify text, RuleAudit.structural text /= Nothing, RuleAudit.isUnclassified text )
                        |> Expect.equal ( [], True, False )
            , test "putting a card from the discard pile on top of the deck needs PutsOnDeckFromDiscard" <|
                \_ ->
                    RuleAudit.classify "Put a Pok\u{00E9}mon from your discard pile on top of your deck."
                        |> Expect.equal [ NeedsRule PutsOnDeckFromDiscard ]
            , test "the bottom of the deck counts too" <|
                \_ ->
                    RuleAudit.classify "Put a card from your discard pile on the bottom of your deck."
                        |> Expect.equal [ NeedsRule PutsOnDeckFromDiscard ]
            , test "shuffling a card from the discard pile into the deck is not PutsOnDeckFromDiscard" <|
                \_ ->
                    RuleAudit.classify "Put a card from your discard pile into your deck. Shuffle your deck."
                        |> Expect.equal [ NeedsRule ShufflesFromDiscard ]
            , test "shuffling the other looked-at cards back into the deck moves nothing (Bug Catching Set)" <|
                \_ ->
                    RuleAudit.isUnclassified "Look at the top 7 cards of your deck. You may reveal up to 2 in any combination of [ G ] Pok\u{00E9}mon and Basic [ G ] Energy cards you find there and put them into your hand. Shuffle the other cards back into your deck."
                        |> Expect.equal False
            , test "a discard cost from the hand needs no rule (the engine assumes the hand)" <|
                \_ ->
                    RuleAudit.classify "You can use this card only if you discard 2 other cards from your hand. Search your deck for a Pok\u{00E9}mon, reveal it, and put it into your hand. Then, shuffle your deck."
                        |> Expect.equal []
            , test "a text that moves no card from an unnamed place needs no rule" <|
                \_ ->
                    RuleAudit.classify "Draw 3 cards."
                        |> Expect.equal []
            , test "attaching from the hand is the default, not unclassified" <|
                \_ ->
                    RuleAudit.isUnclassified "Attach a Basic [ R ] Energy card from your hand to this Pok\u{00E9}mon."
                        |> Expect.equal False
            , test "discard pile to hand is handled by the engine (Lana's Aid), so it is not unclassified" <|
                \_ ->
                    let
                        text =
                            "Put up to 3 in any combination of Pok\u{00E9}mon that don't have a Rule Box and Basic Energy cards from your discard pile into your hand."
                    in
                    ( RuleAudit.classify text, RuleAudit.structural text /= Nothing, RuleAudit.isUnclassified text )
                        |> Expect.equal ( [], True, False )
            , test "Huntail's attached cards kept instead of discarded are structural, no rule" <|
                \_ ->
                    let
                        text =
                            "When 1 of your [ W ] Pok\u{00E9}mon is Knocked Out by damage from an attack from your opponent's Pok\u{00E9}mon, you may put all Basic [ W ] Energy attached to that Pok\u{00E9}mon into your hand instead of the discard pile."
                    in
                    ( RuleAudit.classify text, RuleAudit.structural text /= Nothing, RuleAudit.isUnclassified text )
                        |> Expect.equal ( [], True, False )
            , test "Grafaiai's attach from the opponent's discard pile needs AttachesFromDiscard" <|
                \_ ->
                    RuleAudit.classify "Attach up to 3 Energy cards from your opponent's discard pile to their Pok\u{00E9}mon in any way you like."
                        |> Expect.equal [ NeedsRule AttachesFromDiscard ]
            , test "a swap in place (Ditto) is structural" <|
                \_ ->
                    let
                        text =
                            "Flip a coin. If heads, search your deck for a Pok\u{00E9}mon and switch it with this Pok\u{00E9}mon. Any attached cards, damage counters, Special Conditions, turns in play, and any other effects remain on the new Pok\u{00E9}mon. If you switched a Pok\u{00E9}mon in this way, put this card into your deck. Then, shuffle your deck."
                    in
                    ( RuleAudit.classify text, RuleAudit.structural text /= Nothing, RuleAudit.isUnclassified text )
                        |> Expect.equal ( [], True, False )
            , test "a discard-pile attach is not the structural discard-to-hand reading" <|
                \_ ->
                    RuleAudit.structural "Attach a Basic [ L ] Energy card from your discard pile to this Pok\u{00E9}mon."
                        |> Expect.equal Nothing
            ]
        , describe "audit: comparing with CardKnowledge.entries"
            [ test "a known effect on a card with no entry is a candidate" <|
                \_ ->
                    run [ pokemon "Newmon" [] [ { name = "Recharge", text = "Attach a Basic [ L ] Energy card from your discard pile to this Pok\u{00E9}mon." } ] ]
                        |> .findings
                        |> List.map (\f -> ( f.card.name, f.rule, f.status ))
                        |> Expect.equal [ ( "Newmon", NeedsRule AttachesFromDiscard, Candidate ) ]
            , test "an effect that an entry already covers is not listed" <|
                \_ ->
                    run [ pokemon "Eelektrik" [ { name = "Dynamotor", text = "Attach a Basic [ L ] Energy card from your discard pile to 1 of your Benched Pok\u{00E9}mon." } ] [] ]
                        |> (\r -> ( r.findings, r.covered ))
                        |> Expect.equal ( [], 1 )
            , test "the same move name on another Pokémon is still a candidate" <|
                \_ ->
                    run [ pokemon "Other Electric" [ { name = "Dynamotor", text = "Attach a Basic [ L ] Energy card from your discard pile to 1 of your Benched Pok\u{00E9}mon." } ] [] ]
                        |> .findings
                        |> List.length
                        |> Expect.equal 1
            , test "an entry is trusted: another rule than the text suggests is still covered, not listed" <|
                \_ ->
                    run [ pokemon "Eelektrik" [ { name = "Dynamotor", text = "Search your deck for a Basic [ L ] Energy card and attach it to 1 of your Benched Pok\u{00E9}mon." } ] [] ]
                        |> (\r -> ( r.findings, r.covered ))
                        |> Expect.equal ( [], 1 )
            , test "a Trainer is matched by name" <|
                \_ ->
                    run [ trainer "Brilliant Blender" "Search your deck for up to 5 cards and discard them. Then, shuffle your deck." ]
                        |> (\r -> ( r.findings, r.covered ))
                        |> Expect.equal ( [], 1 )
            , test "an entry whose card is not in the list is stale" <|
                \_ ->
                    run [ trainer "Brilliant Blender" "Search your deck for up to 5 cards and discard them." ]
                        |> .stale
                        |> List.map .name
                        |> List.member "Penny"
                        |> Expect.equal True
            , test "a card marked as decided drops out" <|
                \_ ->
                    RuleAudit.audit
                        { cards = [ pokemon "Newmon" [] [ { name = "Recharge", text = "Attach a Basic [ L ] Energy card from your discard pile to this Pok\u{00E9}mon." } ] ]
                        , decisions = [ "Newmon|Recharge" ]
                        , fixtures = []
                        , options = options
                        }
                        |> (\r -> ( r.findings, r.triaged ))
                        |> Expect.equal ( [], 1 )
            , test "a replay that already contains the move marks the card as seen" <|
                \_ ->
                    RuleAudit.audit
                        { cards = [ pokemon "Newmon" [] [ { name = "Recharge", text = "Attach a Basic [ L ] Energy card from your discard pile to this Pok\u{00E9}mon." } ] ]
                        , decisions = []
                        , fixtures = [ "A's (x_1) Newmon used Recharge.", "nothing here" ]
                        , options = options
                        }
                        |> .findings
                        |> List.map .seenIn
                        |> Expect.equal [ 1 ]
            , test "--only unverified keeps just the cards no replay contains" <|
                \_ ->
                    RuleAudit.audit
                        { cards =
                            [ pokemon "Seen" [] [ { name = "A", text = "Attach a Basic [ L ] Energy card from your discard pile to this Pok\u{00E9}mon." } ]
                            , pokemon "Unseen" [] [ { name = "B", text = "Attach a Basic [ L ] Energy card from your discard pile to this Pok\u{00E9}mon." } ]
                            ]
                        , decisions = []
                        , fixtures = [ "Seen used A." ]
                        , options = { options | only = Just "unverified" }
                        }
                        |> .findings
                        |> List.map (.card >> .name)
                        |> Expect.equal [ "Unseen" ]
            , test "offset and limit give a stable batch" <|
                \_ ->
                    let
                        cards =
                            List.map (\n -> pokemon n [] [ { name = "A", text = "Attach a Basic [ L ] Energy card from your discard pile to this Pok\u{00E9}mon." } ]) [ "A1", "A2", "A3", "A4" ]
                    in
                    RuleAudit.audit { cards = cards, decisions = [], fixtures = [], options = { options | offset = 1, limit = 2 } }
                        |> .findings
                        |> List.map (.card >> .name)
                        |> Expect.equal [ "A2", "A3" ]
            ]
        , describe "structural status"
            [ test "Lana's Aid has the structural status in the page data" <|
                \_ ->
                    let
                        decoder =
                            Decode.field "effects" (Decode.list (Decode.map2 Tuple.pair (Decode.field "key" Decode.string) (Decode.field "status" Decode.string)))
                    in
                    RuleAudit.effectsJson
                        { cards = [ trainer "Lana's Aid" "Put up to 3 in any combination of Pok\u{00E9}mon and Basic Energy cards from your discard pile into your hand." ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue decoder
                        |> Expect.equal (Ok [ ( "Lana's Aid", "structural" ) ])
            ]
        , describe "Ability that shuffles its own Pokémon"
            [ test "Abra's Teleporter is handled by the engine" <|
                \_ ->
                    RuleAudit.structuralFor (PokemonAbility "Teleporter") "Once during your turn, if this Pok\u{00E9}mon is in the Active Spot, you may shuffle it and all attached cards into your deck."
                        |> Maybe.map (String.contains "Abra")
                        |> Expect.equal (Just True)
            , test "the same words on an attack are structural too (Drifloon's Float Up is replay-checked)" <|
                \_ ->
                    RuleAudit.structuralFor (PokemonAttack "Aqua Return") "Shuffle this Pok\u{00E9}mon and all attached cards into your deck."
                        |> Maybe.map (String.contains "Drifloon")
                        |> Expect.equal (Just True)
            , test "Abra comes out as structural in the page data" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ pokemon "Abra" [ { name = "Teleporter", text = "Once during your turn, if this Pok\u{00E9}mon is in the Active Spot, you may shuffle it and all attached cards into your deck." } ] [] ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.field "status" Decode.string)))
                        |> Expect.equal (Ok [ "structural" ])
            ]
        , describe "Trainer, attack or Ability that searches the deck and attaches"
            [ test "Crispin is handled by the engine, not a candidate" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ trainer "Crispin" "Search your deck for up to 2 Basic Energy cards of different types, reveal them, and put 1 into your hand. Attach the other to 1 of your Pok\u{00E9}mon. Then, shuffle your deck." ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.map2 Tuple.pair (Decode.field "status" Decode.string) (Decode.field "suggested" (Decode.list Decode.string)))))
                        |> Expect.equal (Ok [ ( "structural", [] ) ])
            , test "looking at the top cards and shuffling the rest back (Waitress) is handled by the engine" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ trainer "Waitress" "Look at the top 6 cards of your deck and attach a Basic Energy card you find there to 1 of your Pok\u{00E9}mon. Shuffle the other cards back into your deck." ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.map2 Tuple.pair (Decode.field "status" Decode.string) (Decode.field "suggested" (Decode.list Decode.string)))))
                        |> Expect.equal (Ok [ ( "structural", [] ) ])
            , test "Metal Maker (rest to the bottom, logged as \"shuffled their cards\") is handled by the engine" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ pokemon "Metang" [ { name = "Metal Maker", text = "Once during your turn, you may look at the top 4 cards of your deck and attach any number of Basic [ M ] Energy cards you find there to your Pok\u{00E9}mon in any way you like. Shuffle the other cards and put them on the bottom of your deck." } ] [] ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.map2 Tuple.pair (Decode.field "status" Decode.string) (Decode.field "suggested" (Decode.list Decode.string)))))
                        |> Expect.equal (Ok [ ( "structural", [] ) ])
            , test "looking at the top cards and attaching with no shuffle is not claimed: it stays for review" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ trainer "Topper" "Look at the top 7 cards of your deck. You may attach an Energy card you find there to 1 of your Pok\u{00E9}mon." ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.map2 Tuple.pair (Decode.field "status" Decode.string) (Decode.field "suggested" (Decode.list Decode.string)))))
                        |> Expect.equal (Ok [ ( "unclassified", [] ) ])
            , test "Joltik's Jolting Charge (an attack) is handled by the engine too" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ pokemon "Joltik" [] [ { name = "Jolting Charge", text = "Search your deck for up to 2 Basic {G} Energy cards and up to 2 Basic {L} Energy cards and attach them to your Pok\u{00E9}mon in any way you like. Then, shuffle your deck." } ] ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.map2 Tuple.pair (Decode.field "status" Decode.string) (Decode.field "suggested" (Decode.list Decode.string)))))
                        |> Expect.equal (Ok [ ( "structural", [] ) ])
            , test "the same search-and-attach words on an Ability are handled by the engine too" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ pokemon "Searcher" [ { name = "Fetch", text = "Once during your turn, you may search your deck for a Basic Energy card and attach it to 1 of your Pok\u{00E9}mon. Then, shuffle your deck." } ] [] ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.field "status" Decode.string)))
                        |> Expect.equal (Ok [ "structural" ])
            ]
        , describe "targets are a separate, nice-to-have kind"
            [ test "a counters effect with no entry is a nice-to-have \"target\", not a \"candidate\"" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ pokemon "Newmon" [] [ { name = "Spread", text = "Put 6 damage counters on your opponent's Benched Pok\u{00E9}mon in any way you like." } ] ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.map2 Tuple.pair (Decode.field "status" Decode.string) (Decode.field "suggested" (Decode.list Decode.string)))))
                        |> Expect.equal (Ok [ ( "target", [ "CountersOnBench" ] ) ])
            , test "a target entry covers the target (Alakazam's Powerful Hand)" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ pokemon "Alakazam" [] [ { name = "Powerful Hand", text = "Place 2 damage counters on your opponent's Active Pok\u{00E9}mon for each card in your hand." } ] ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.field "status" Decode.string)))
                        |> Expect.equal (Ok [ "covered" ])
            , test "a target entry does not cover a missing rule on the same effect" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ pokemon "Alakazam" [] [ { name = "Powerful Hand", text = "Attach a Basic Energy card from your discard pile to this Pok\u{00E9}mon. Place 2 damage counters on your opponent's Active Pok\u{00E9}mon." } ] ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.field "status" Decode.string)))
                        |> Expect.equal (Ok [ "candidate" ])
            , test "the page data lists rules and targets apart" <|
                \_ ->
                    RuleAudit.effectsJson { cards = [], decisions = [], fixtures = [], options = options }
                        |> Decode.decodeValue (Decode.map2 Tuple.pair (Decode.field "rules" (Decode.list Decode.string)) (Decode.field "targets" (Decode.list Decode.string)))
                        |> Result.map (\( rules, targets ) -> ( List.member "CountersOnBench" rules, List.member "CountersOnBench" targets, List.member "AttachesFromDiscard" rules ))
                        |> Expect.equal (Ok ( False, True, True ))
            ]
        , describe "evolving from the deck"
            [ test "a search that evolves is handled by the engine; a trigger that mentions evolving is not claimed for it" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards =
                            [ pokemon "Dwebble" [] [ { name = "Ascension", text = "Search your deck for a card that evolves from this Pok\u{00E9}mon and put it onto this Pok\u{00E9}mon to evolve it. Then, shuffle your deck." } ]
                            , pokemon "Punker" [ { name = "Punk Up", text = "When you play this Pok\u{00E9}mon from your hand to evolve 1 of your Pok\u{00E9}mon during your turn, you may search your deck for up to 5 Basic [ D ] Energy cards and attach them to your Pok\u{00E9}mon in any way you like. Then, shuffle your deck." } ] []
                            ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.map2 Tuple.pair (Decode.field "status" Decode.string) (Decode.field "suggested" (Decode.list Decode.string)))))
                        |> Expect.equal (Ok [ ( "structural", [] ), ( "structural", [] ) ])
            ]
        , describe "Pok\u{00E9}mon put onto the Bench from the discard pile"
            [ test "is suggested PlaysFromDiscard (Duskull)" <|
                \_ ->
                    RuleAudit.classify "Put up to 3 Duskull from your discard pile onto your Bench."
                        |> Expect.equal [ NeedsRule PlaysFromDiscard ]
            ]
        , describe "bench damage alongside other card moves"
            [ test "an attack that only also damages the Bench is handled structurally (Shadow Bullet)" <|
                \_ ->
                    RuleAudit.structuralFor (RuleAudit.PokemonAttack "Shadow Bullet") "Discard an Energy from your opponent's Active Pok\u{00E9}mon. This attack also does 30 damage to 1 of your opponent's Benched Pok\u{00E9}mon."
                        |> Expect.notEqual Nothing
            , test "the same attack that also shuffles Energy into the deck is not (Torrential Pump)" <|
                \_ ->
                    RuleAudit.structuralFor (RuleAudit.PokemonAttack "Torrential Pump") "You may shuffle 3 Energy attached to this Pok\u{00E9}mon into your deck. If you do, this attack also does 120 damage to 1 of your opponent's Benched Pok\u{00E9}mon."
                        |> Expect.equal Nothing
            ]
        , describe "an opponent's hand discards"
            [ test "an attack's needs no rule: the log credits the discards to the player who discards (Tighten Up)" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ pokemon "Sandile" [] [ { name = "Tighten Up", text = "Your opponent discards a card from their hand." } ] ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.field "suggested" (Decode.list Decode.string))))
                        |> Expect.equal (Ok [ [] ])
            , test "a Trainer's is still suggested the rule (Xerosic's lines can be credited to its player)" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ trainer "Some Supporter" "Your opponent discards 2 cards from their hand." ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.field "suggested" (Decode.list Decode.string))))
                        |> Expect.equal (Ok [ [ "DiscardsFromOpponentHand" ] ])
            ]
        , describe "a combo of rules"
            [ test "Misty's Psyduck shows each part of its combo as existing, and is covered" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ pokemon "Misty's Psyduck" [] [ { name = "Flustered Leap", text = "Once during your turn, if this Pok\u{00E9}mon is on your Bench, you may discard the bottom card of your deck. If you do, discard all cards from this Pok\u{00E9}mon and put this Pok\u{00E9}mon on top of your deck." } ] ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue
                            (Decode.field "effects"
                                (Decode.list
                                    (Decode.map2 Tuple.pair
                                        (Decode.field "status" Decode.string)
                                        (Decode.field "existing" (Decode.list Decode.string))
                                    )
                                )
                            )
                        |> Expect.equal (Ok [ ( "covered", [ "DiscardsFromDeck", "DiscardsFromBoard", "PutsOnDeckFromDiscard" ] ) ])
            , test "the combo itself is reported, for the page to show as one tag" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ pokemon "Misty's Psyduck" [] [ { name = "Flustered Leap", text = "x" } ] ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.field "combos" (Decode.list (Decode.list Decode.string)))))
                        |> Expect.equal (Ok [ [ [ "DiscardsFromDeck", "DiscardsFromBoard", "PutsOnDeckFromDiscard" ] ] ])
            ]
        , describe "putting cards from your hand into your deck, then searching"
            [ test "Perrin is handled by the engine: hand to deck, then deck to hand" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ trainer "Perrin" "Reveal up to 2 Pok\u{00E9}mon in your hand and put them into your deck. If you do, search your deck for up to that many Pok\u{00E9}mon, reveal them, and put them into your hand. Then, shuffle your deck." ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.field "status" Decode.string)))
                        |> Expect.equal (Ok [ "structural" ])
            ]
        , describe "shuffling your own hand into your deck"
            [ test "Lillie's Determination is handled by the engine: hand to deck is the default" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards = [ trainer "Lillie's Determination" "Shuffle your hand into your deck. Then, draw 6 cards. If you have exactly 6 Prize cards remaining, draw 8 cards instead." ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.field "status" Decode.string)))
                        |> Expect.equal (Ok [ "structural" ])
            ]
        , describe "both players shuffle their hands into the deck"
            [ test "Judge and Iono-style cards are handled by the engine" <|
                \_ ->
                    RuleAudit.effectsJson
                        { cards =
                            [ trainer "Judge" "Each player shuffles their hand into their deck and draws 4 cards."
                            , trainer "Ionish" "Each player shuffles their hand and puts it on the bottom of their deck. If they put any cards there, they draw a card for each of their remaining Prize cards."
                            ]
                        , decisions = []
                        , fixtures = []
                        , options = options
                        }
                        |> Decode.decodeValue (Decode.field "effects" (Decode.list (Decode.map2 Tuple.pair (Decode.field "status" Decode.string) (Decode.field "suggested" (Decode.list Decode.string)))))
                        |> Expect.equal (Ok [ ( "structural", [] ), ( "structural", [] ) ])
            ]
        , describe "plain cards"
            [ test "a Pokémon with no Ability and attacks that only do damage or draw is plain" <|
                \_ ->
                    RuleAudit.audit
                        { cards =
                            [ pokemon "Plainmon" [] [ { name = "Tackle", text = "" }, { name = "Spike Draw", text = "Draw 2 cards." } ]
                            , pokemon "Rechargemon" [] [ { name = "Recharge", text = "Attach a Basic [ L ] Energy card from your discard pile to this Pok\u{00E9}mon." } ]
                            ]
                        , decisions = []
                        , fixtures = []
                        , options = { options | only = Just "plain" }
                        }
                        |> (\r -> ( List.map .name r.plainCards, r.cardsToReview ))
                        |> Expect.equal ( [ "Plainmon" ], 1 )
            , test "a card whose effect an entry covers is not plain" <|
                \_ ->
                    RuleAudit.audit
                        { cards = [ pokemon "Eelektrik" [ { name = "Dynamotor", text = "Attach a Basic [ L ] Energy card from your discard pile to 1 of your Benched Pok\u{00E9}mon." } ] [] ]
                        , decisions = []
                        , fixtures = []
                        , options = { options | only = Just "plain" }
                        }
                        |> .plainCards
                        |> Expect.equal []
            , test "a Trainer that only draws is plain" <|
                \_ ->
                    RuleAudit.audit
                        { cards = [ trainer "Draw Thing" "Draw 3 cards." ], decisions = [], fixtures = [], options = { options | only = Just "plain" } }
                        |> .plainCards
                        |> List.map .name
                        |> Expect.equal [ "Draw Thing" ]
            ]
        , describe "effectsJson (for the interactive page)"
            [ test "every effect of every card appears once with its status, textless effects as plain, effects with unmatched text as unchecked" <|
                \_ ->
                    let
                        cards =
                            [ pokemon "Eelektrik" [ { name = "Dynamotor", text = "Attach a Basic [ L ] Energy card from your discard pile to 1 of your Benched Pok\u{00E9}mon." } ] []
                            , pokemon "Newmon" [] [ { name = "Recharge", text = "Attach a Basic [ L ] Energy card from your discard pile to this Pok\u{00E9}mon." }, { name = "Tackle", text = "" } ]
                            , pokemon "Vanilla" [] []
                            , pokemon "Surskit" [] [ { name = "Multiply", text = "Search your deck for up to 2 Surskit and put them onto your Bench. Then, shuffle your deck." } ]
                            ]

                        decoder =
                            Decode.field "effects" (Decode.list (Decode.map2 Tuple.pair (Decode.field "key" Decode.string) (Decode.field "status" Decode.string)))
                    in
                    RuleAudit.effectsJson { cards = cards, decisions = [], fixtures = [], options = options }
                        |> Decode.decodeValue decoder
                        |> Expect.equal
                            (Ok
                                [ ( "Eelektrik|Dynamotor", "covered" )
                                , ( "Newmon|Recharge", "candidate" )
                                , ( "Newmon|Tackle", "plain" )
                                , ( "Vanilla", "plain" )
                                , ( "Surskit|Multiply", "unchecked" )
                                ]
                            )
            ]
        , describe "render"
            [ test "a candidate comes with a paste-ready CardKnowledge entry" <|
                \_ ->
                    run [ pokemon "Newmon" [] [ { name = "Recharge", text = "Attach a Basic [ L ] Energy card from your discard pile to this Pok\u{00E9}mon." } ] ]
                        |> RuleAudit.render
                        |> Expect.all
                            [ \out -> String.contains "UsedMove { pokemon = \"Newmon\", move = \"Recharge\" }" out |> Expect.equal True
                            , \out -> String.contains "rule = AttachesFromDiscard" out |> Expect.equal True
                            ]
            ]
        ]
