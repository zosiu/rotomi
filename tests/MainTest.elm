module MainTest exposing (suite)

import Dict
import Expect
import Http
import Action exposing (CardRef)
import Main exposing (enrichEverything, attentionPlaces, choiceKey, encodeChoices, decodeChoices, groupChoicesFor, stackClicked, CardData, CardPopup(..), PileKind(..), CurrentPlay, HandState, Model(..), Msg(..), PileState, BenchState, ActiveState, AttachmentState, ConditionState, DiscardState, applyGroupToDiscard, enrichContext, discardKind, emptyDiscard, PrizeCards, applyGroupToPrizeCards, emptyPrizeCards, prizesRemaining, PrizeSlot(..), prizeSlots, applyGroupToHand, applyGroupToPiles, benchStateOf, applyGroupToAttachments, applyGroupToConditions, emptyAttachments, emptyConditions, lookupAttachments, lookupConditions, currentPlayFromGroup, emptyHand, emptyKnown, visibleCards, emptyPiles, emptyBench, emptyActive, init, update)
import Enrich
import Instances exposing (InstanceState, activeOf, applyGroupToInstances, benchOf, emptyInstances, firstInstance)
import Set
import Replay exposing (ReplayLine(..), Section(..))
import Test exposing (Test, describe, test)


cardDataWithImage : String -> CardData
cardDataWithImage url =
    { imageUrl = Just url, attacks = [], abilities = [], category = Nothing, name = Nothing, regulation = Nothing, subtypes = [], rule = Nothing, stats = Nothing, localized = Nothing }


{-| What the card API answers for one Pokémon, as the card data we expect from it. -}
pokemonCardData : String -> String -> CardData
pokemonCardData name url =
    { imageUrl = Just url, attacks = [], abilities = [], category = Just "pokemon", name = Just name, regulation = Just "H", subtypes = [ "Basic Stage" ], rule = Nothing, stats = Just { hp = Nothing, types = [], weakness = Nothing, resistance = Nothing, retreat = [], evolvesFrom = Nothing }, localized = Nothing }


{-| The card API's answer for a single Pokémon (set code, number, name, image). -}
pokemonJson : String -> String -> String -> String -> String
pokemonJson set number name url =
    "{\"cards\":{\"Pokémon\":[{\"id\":\"x\",\"name\":\"" ++ name ++ "\",\"set\":\"" ++ set ++ "\",\"#\":\"" ++ number ++ "\",\"image\":\"" ++ url ++ "\",\"regulation\":\"H\",\"subtypes\":[\"Basic Stage\"]}]}}"


ctxOf : { flipOpponent : Bool, debug : Bool, choices : Dict.Dict ( Int, Int ) Int, language : String, decklists : Dict.Dict String String }
ctxOf =
    { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty }


suite : Test
suite =
    describe "Replay.parse"
        [ describe "sections"
            [ test "parses a setup section" <|
                \_ ->
                    Replay.parse "Setup\nPlayer did something.\n"
                        |> .sections
                        |> List.map sectionKind
                        |> Expect.equalLists [ "setup" ]
            , test "parses all three section types" <|
                \_ ->
                    multiSectionInput
                        |> Replay.parse
                        |> .sections
                        |> List.map sectionKind
                        |> Expect.equalLists [ "setup", "turn", "checkup" ]
            , test "win line followed by post-game actions produces ResultSection" <|
                \_ ->
                    Replay.parse "Turn # 1 - A's Turn\nA drew a card.\nB wins.\nBoomerang Energy triggered.\n- Something happened.\n"
                        |> .sections
                        |> List.map sectionKind
                        |> Expect.equalLists [ "turn", "result" ]
            , test "win line followed by post-game actions: turn section retains post-game lines but not win line" <|
                \_ ->
                    Replay.parse "Turn # 1 - A's Turn\nA drew a card.\nB wins.\nBoomerang Energy triggered.\n- Something happened.\n"
                        |> .sections
                        |> List.filterMap
                            (\s ->
                                case s of
                                    TurnSection _ lines ->
                                        Just lines

                                    _ ->
                                        Nothing
                            )
                        |> List.head
                        |> Expect.equal (Just [ TopLine "A drew a card.", TopLine "Boomerang Energy triggered.", DetailLine "Something happened." ])
            , test "win line followed by post-game actions: result winner is correct" <|
                \_ ->
                    Replay.parse "Turn # 1 - A's Turn\nA drew a card.\nB wins.\nBoomerang Energy triggered.\n"
                        |> .sections
                        |> List.filterMap
                            (\s ->
                                case s of
                                    ResultSection r ->
                                        Just r.winner

                                    _ ->
                                        Nothing
                            )
                        |> List.head
                        |> Expect.equal (Just "B")
            ]
        , describe "turn header"
            [ test "numbered format: extracts turn number" <|
                \_ ->
                    Replay.parse "Turn # 5 - zosiu's Turn\n"
                        |> firstTurn
                        |> Maybe.map .number
                        |> Expect.equal (Just 5)
            , test "numbered format: extracts player name" <|
                \_ ->
                    Replay.parse "Turn # 1 - NoxFoxEX's Turn\n"
                        |> firstTurn
                        |> Maybe.map .player
                        |> Expect.equal (Just "NoxFoxEX")
            , test "unnumbered format: extracts player name" <|
                \_ ->
                    Replay.parse "takeshi516's Turn\n"
                        |> firstTurn
                        |> Maybe.map .player
                        |> Expect.equal (Just "takeshi516")
            , test "unnumbered format: assigns sequential numbers" <|
                \_ ->
                    Replay.parse "A's Turn\nA drew.\nB's Turn\nB drew.\n"
                        |> .sections
                        |> List.filterMap
                            (\s ->
                                case s of
                                    TurnSection t _ ->
                                        Just t.number

                                    _ ->
                                        Nothing
                            )
                        |> Expect.equalLists [ 1, 2 ]
            ]
        , describe "line classification"
            [ test "top-level lines become TopLine" <|
                \_ ->
                    Replay.parse "Turn # 1 - A's Turn\nA played a card.\n"
                        |> firstTurnLines
                        |> Expect.equalLists [ TopLine "A played a card." ]
            , test "dash-prefixed lines become DetailLine" <|
                \_ ->
                    Replay.parse "Turn # 1 - A's Turn\nA played a card.\n- A drew 2 cards.\n"
                        |> firstTurnLines
                        |> Expect.equalLists
                            [ TopLine "A played a card."
                            , DetailLine "A drew 2 cards."
                            ]
            , test "bullet lines become BulletLine with prefix stripped" <|
                \_ ->
                    Replay.parse "Turn # 1 - A's Turn\nA played X.\n- A drew 2 cards.\n   • CardA, CardB\n"
                        |> firstTurnLines
                        |> Expect.equalLists
                            [ TopLine "A played X."
                            , DetailLine "A drew 2 cards."
                            , BulletLine "CardA, CardB"
                            ]
            , test "empty lines are skipped" <|
                \_ ->
                    Replay.parse "Turn # 1 - A's Turn\n\nA drew a card.\n\n"
                        |> firstTurnLines
                        |> Expect.equalLists [ TopLine "A drew a card." ]
            ]
        , describe "init"
            [ test "empty flags start in EnteringUrl" <|
                \_ ->
                    init { replayUrl = "", sectionIndex = 0, groupIndex = 0, flipOpponent = True, debug = False, choices = "", language = "en", decklists = "" }
                        |> Tuple.first
                        |> Expect.equal (EnteringUrl "" "en" Dict.empty)
            , test "whitespace flags start in EnteringUrl" <|
                \_ ->
                    init { replayUrl = "   ", sectionIndex = 0, groupIndex = 0, flipOpponent = True, debug = False, choices = "", language = "en", decklists = "" }
                        |> Tuple.first
                        |> Expect.equal (EnteringUrl "" "en" Dict.empty)
            , test "url flags start in Loading" <|
                \_ ->
                    init { replayUrl = "https://example.com/replay.txt", sectionIndex = 0, groupIndex = 0, flipOpponent = True, debug = False, choices = "", language = "en", decklists = "" }
                        |> Tuple.first
                        |> Expect.equal (Loading "https://example.com/replay.txt" 0 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "url flags are trimmed" <|
                \_ ->
                    init { replayUrl = "  https://example.com/replay.txt  ", sectionIndex = 0, groupIndex = 0, flipOpponent = True, debug = False, choices = "", language = "en", decklists = "" }
                        |> Tuple.first
                        |> Expect.equal (Loading "https://example.com/replay.txt" 0 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "section index is preserved in Loading state" <|
                \_ ->
                    init { replayUrl = "https://example.com/replay.txt", sectionIndex = 3, groupIndex = 0, flipOpponent = True, debug = False, choices = "", language = "en", decklists = "" }
                        |> Tuple.first
                        |> Expect.equal (Loading "https://example.com/replay.txt" 3 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            ]
        , describe "GotReplay"
            [ test "Ok result transitions to Loaded with parsed replay" <|
                \_ ->
                    let
                        url =
                            "https://example.com/replay.txt"

                        content =
                            "Turn # 1 - A's Turn\nA drew a card.\n"
                    in
                    update (GotReplay (Ok content)) (Loading url 0 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded url (Replay.parse content) 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "NetworkError triggers proxy retry" <|
                \_ ->
                    update (GotReplay (Err Http.NetworkError)) (Loading "https://example.com" 0 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Retrying "https://example.com" 0 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "404 transitions to Failed with friendly message" <|
                \_ ->
                    update (GotReplay (Err (Http.BadStatus 404))) (Loading "https://example.com" 0 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Failed "https://example.com" "No replay content found — check the URL")
            , test "other errors transition to Failed without retrying" <|
                \_ ->
                    update (GotReplay (Err Http.Timeout)) (Loading "https://example.com" 0 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Failed "https://example.com" "Request timed out")
            , test "proxy Ok result transitions to Loaded" <|
                \_ ->
                    let
                        url =
                            "https://example.com/replay.txt"

                        content =
                            "Turn # 1 - A's Turn\nA drew a card.\n"
                    in
                    update (GotReplay (Ok content)) (Retrying url 0 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded url (Replay.parse content) 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "proxy 404 transitions to Failed with friendly message" <|
                \_ ->
                    update (GotReplay (Err (Http.BadStatus 404))) (Retrying "https://example.com" 0 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Failed "https://example.com" "No replay content found — check the URL")
            , test "proxy error transitions to Failed" <|
                \_ ->
                    update (GotReplay (Err Http.Timeout)) (Retrying "https://example.com" 0 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Failed "https://example.com" "Request timed out")
            , test "empty content transitions to Failed" <|
                \_ ->
                    update (GotReplay (Ok "")) (Loading "https://example.com" 0 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Failed "https://example.com" "No replay content found — check the URL")
            , test "unrecognised content from proxy transitions to Failed" <|
                \_ ->
                    update (GotReplay (Ok "<html>404 Not Found</html>")) (Retrying "https://example.com" 0 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Failed "https://example.com" "No replay content found — check the URL")
            , test "curly apostrophes (U+2019) are normalized to straight before parsing" <|
                \_ ->
                    let
                        url =
                            "https://example.com/replay.txt"

                        -- Some replay sources use U+2019 RIGHT SINGLE QUOTATION MARK
                        -- in player possessives on action lines (e.g. the defender in an
                        -- attack line). Without normalization parsePokemonRef fails to split
                        -- on "'s (" and the move field becomes the whole remainder string.
                        curlyContent =
                            "A's Turn\nA's (sv01_001) Bulbasaur used Tackle on B\u{2019}s (sv01_002) Ivysaur for 10 damage.\n"

                        normalizedContent =
                            "A's Turn\nA's (sv01_001) Bulbasaur used Tackle on B's (sv01_002) Ivysaur for 10 damage.\n"
                    in
                    update (GotReplay (Ok curlyContent)) (Loading url 0 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded url (Replay.parse normalizedContent) 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "deep-linked section index is restored on load" <|
                \_ ->
                    let
                        url =
                            "https://example.com/replay.txt"

                        content =
                            "Setup\nSome setup.\nTurn # 1 - A's Turn\nA drew a card.\n"
                    in
                    update (GotReplay (Ok content)) (Loading url 1 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded url (Replay.parse content) 1 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "out-of-range section index is clamped to last section" <|
                \_ ->
                    let
                        url =
                            "https://example.com/replay.txt"

                        content =
                            "Setup\nSome setup.\n"
                    in
                    update (GotReplay (Ok content)) (Loading url 99 0 { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded url (Replay.parse content) 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            ]
        , describe "section navigation"
            [ test "FirstSection jumps to index 0" <|
                \_ ->
                    let
                        content =
                            "Setup\nSome setup.\nTurn # 1 - A's Turn\nA drew a card.\n"

                        replay =
                            Replay.parse content
                    in
                    update FirstSection (Loaded "url" replay 1 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "LastSection jumps to the last index" <|
                \_ ->
                    let
                        content =
                            "Setup\nSome setup.\nTurn # 1 - A's Turn\nA drew a card.\n"

                        replay =
                            Replay.parse content
                    in
                    update LastSection (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 1 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "NextSection increments the index" <|
                \_ ->
                    let
                        content =
                            "Setup\nSome setup.\nTurn # 1 - A's Turn\nA drew a card.\n"

                        replay =
                            Replay.parse content
                    in
                    update NextSection (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 1 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "NextSection does not go past the last section" <|
                \_ ->
                    let
                        content =
                            "Setup\nSome setup.\n"

                        replay =
                            Replay.parse content
                    in
                    update NextSection (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "PrevSection decrements the index" <|
                \_ ->
                    let
                        content =
                            "Setup\nSome setup.\nTurn # 1 - A's Turn\nA drew a card.\n"

                        replay =
                            Replay.parse content
                    in
                    update PrevSection (Loaded "url" replay 1 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "PrevSection does not go below zero" <|
                \_ ->
                    let
                        content =
                            "Setup\nSome setup.\n"

                        replay =
                            Replay.parse content
                    in
                    update PrevSection (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "NextSection reveals next group within section when more groups exist" <|
                \_ ->
                    let
                        -- One section with 2 action groups
                        content =
                            "Setup\nA did something.\nB did something.\n"

                        replay =
                            Replay.parse content
                    in
                    update NextSection (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 1 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "PrevSection hides last group within section when groupIndex > 0" <|
                \_ ->
                    let
                        content =
                            "Setup\nA did something.\nB did something.\n"

                        replay =
                            Replay.parse content
                    in
                    update PrevSection (Loaded "url" replay 0 1 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            ]
        , describe "card popup"
            [ test "CardClicked sets FetchingCard popup for a valid id" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"
                    in
                    update (CardClicked "sv4_160_ph" "sv4_160_ph") (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (FetchingCard "sv4_160_ph" "sv4_160_ph")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "CardClicked with unparseable id shows CardNotFound immediately" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"
                    in
                    update (CardClicked "nounderscore" "nounderscore") (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (CardNotFound "nounderscore")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "GotCards with a matching card shows the card image" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        url =
                            "https://images.pokedata.ovh/en/SSH/1"
                    in
                    -- FetchingCard is set by CardClicked before the HTTP response arrives
                    update (GotCards [ { id = "swsh1_1", name = "Celebi V" } ] (Ok (pokemonJson "SSH" "1" "Celebi V" url))) (Loaded "url" replay 0 0 (Just (FetchingCard "swsh1_1" "Celebi V")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (ShowingCard "swsh1_1" (pokemonCardData "Celebi V" url))) (Dict.fromList [ ( "swsh1_1", pokemonCardData "Celebi V" url ) ]) { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "GotCards that cannot place the card keeps waiting for the fallback" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"
                    in
                    update (GotCards [ { id = "swsh1_1", name = "Celebi V" } ] (Ok "{\"cards\":{\"error\":[\"SWSH1_1\"]}}")) (Loaded "url" replay 0 0 (Just (FetchingCard "swsh1_1" "Celebi V")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (FetchingCard "swsh1_1" "Celebi V")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "GotFallbackCards that still cannot place the card shows CardNotFound" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"
                    in
                    update (GotFallbackCards [ { id = "swsh1_1", name = "Celebi V" } ] (Ok "{\"cards\":{\"error\":[\"1 Celebi V\"]}}")) (Loaded "url" replay 0 0 (Just (FetchingCard "swsh1_1" "Celebi V")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (CardNotFound "swsh1_1")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "GotFallbackCards finds a card by name when its id could not be placed" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        url =
                            "https://images.pokedata.ovh/en/BRS/132"

                        -- the data is some printing's, the picture is the alternate print's own
                        exactPrint data =
                            { data | imageUrl = Just "https://images.pokedata.ovh/en/swshalt/127" }
                    in
                    update (GotFallbackCards [ { id = "swshalt_127", name = "Boss's Orders" } ] (Ok (pokemonJson "BRS" "132" "Boss's Orders" url))) (Loaded "url" replay 0 0 (Just (FetchingCard "swshalt_127" "Boss's Orders")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (ShowingCard "swshalt_127" (exactPrint (pokemonCardData "Boss's Orders" url)))) (Dict.fromList [ ( "swshalt_127", exactPrint (pokemonCardData "Boss's Orders" url) ) ]) { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "an alternate print found through the alias table keeps its own picture" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        unbCard =
                            pokemonCardData "Pokégear 3.0" "https://images.pokedata.ovh/en/UNB/182"

                        expected =
                            { unbCard | imageUrl = Just "https://images.pokedata.ovh/en/smalt/154" }
                    in
                    update (GotCards [ { id = "smalt_154", name = "Pokégear 3.0" } ] (Ok (pokemonJson "UNB" "182" "Pokégear 3.0" "https://images.pokedata.ovh/en/UNB/182"))) (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 Nothing (Dict.fromList [ ( "smalt_154", expected ) ]) { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "an alternate print nobody could describe still shows its picture" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        plain =
                            cardDataWithImage "https://images.pokedata.ovh/en/swshalt/127"

                        expected =
                            { plain | name = Just "Boss's Orders" }
                    in
                    update (GotFallbackCards [ { id = "swshalt_127", name = "Boss's Orders" } ] (Ok "{\"cards\":{\"error\":[\"1 Boss's Orders\"]}}")) (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 Nothing (Dict.fromList [ ( "swshalt_127", expected ) ]) { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "GotCards with an HTTP error shows CardNotFound" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"
                    in
                    update (GotCards [ { id = "swsh1_1", name = "Celebi V" } ] (Err Http.NetworkError)) (Loaded "url" replay 0 0 (Just (FetchingCard "swsh1_1" "Celebi V")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (CardNotFound "swsh1_1")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "GotCards as the background prefetch does not open a popup" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        url =
                            "https://images.pokedata.ovh/en/SSH/1"
                    in
                    -- No FetchingCard popup = background prefetch; should just update cache silently
                    update (GotCards [ { id = "swsh1_1", name = "Celebi V" } ] (Ok (pokemonJson "SSH" "1" "Celebi V" url))) (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 Nothing (Dict.fromList [ ( "swsh1_1", pokemonCardData "Celebi V" url ) ]) { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "one answer fills the cache for every log id that shares the card (special prints)" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        url =
                            "https://images.pokedata.ovh/en/PRE/4"
                    in
                    update (GotCards [ { id = "sv8-5_4", name = "Budew" }, { id = "sv8-5_4_sph", name = "Budew" } ] (Ok (pokemonJson "PRE" "4" "Budew" url))) (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 Nothing (Dict.fromList [ ( "sv8-5_4", pokemonCardData "Budew" url ), ( "sv8-5_4_sph", pokemonCardData "Budew" url ) ]) { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "CloseCard removes the popup" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"
                    in
                    update CloseCard (Loaded "url" replay 0 0 (Just (CardNotFound "swsh1-1")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "MoveClicked on cache hit shows ShowingMove" <|
                \_ ->
                    let
                        replay = Replay.parse "Setup\nSome setup.\n"
                        ability = { abilityType = "Ability", name = "Recon Directive", effect = "Once during your turn..." }
                        cardData = { imageUrl = Just "https://images.pokedata.ovh/en/PRE/72", attacks = [], abilities = [ ability ], category = Nothing, name = Nothing, regulation = Nothing, subtypes = [], rule = Nothing, stats = Nothing, localized = Nothing }
                        cache = Dict.fromList [ ( "sv8-5_72_sph", cardData ) ]
                    in
                    update (MoveClicked "sv8-5_72_sph" "Recon Directive") (Loaded "url" replay 0 0 Nothing cache { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (ShowingMove cardData "Recon Directive")) cache { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "MoveClicked on cache miss shows FetchingMove" <|
                \_ ->
                    let
                        replay = Replay.parse "Setup\nSome setup.\n"
                    in
                    update (MoveClicked "sv04_160" "Tackle") (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (FetchingMove "sv04_160" "Tackle")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "GotCards when FetchingMove resolves to ShowingMove" <|
                \_ ->
                    let
                        replay = Replay.parse "Setup\nSome setup.\n"
                        json = "{\"cards\":{\"Pokémon\":[{\"id\":\"sv4_160\",\"name\":\"Foo\",\"set\":\"PAR\",\"#\":\"160\",\"image\":\"https://images.pokedata.ovh/en/SV4/160\",\"regulation\":\"G\",\"subtypes\":[\"Stage 1\"],\"attacks\":[{\"name\":\"Tackle\",\"text\":\"Hit <i>hard</i>.\",\"cost\":[\"Colorless\"],\"damage\":\"10\"}]}]}}"
                        expectedData = { imageUrl = Just "https://images.pokedata.ovh/en/SV4/160", attacks = [ { name = "Tackle", cost = [ "Colorless" ], damage = "10", effect = "Hit hard." } ], abilities = [], category = Just "pokemon", name = Just "Foo", regulation = Just "G", subtypes = [ "Stage 1" ], rule = Nothing, stats = Just { hp = Nothing, types = [], weakness = Nothing, resistance = Nothing, retreat = [], evolvesFrom = Nothing }, localized = Nothing }
                    in
                    update (GotCards [ { id = "sv4_160", name = "sv4_160" } ] (Ok json)) (Loaded "url" replay 0 0 (Just (FetchingMove "sv4_160" "Tackle")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (ShowingMove expectedData "Tackle")) (Dict.fromList [ ( "sv4_160", expectedData ) ]) { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "GotCards stores attacks, abilities, regulation and the cleaned text in the cache" <|
                \_ ->
                    let
                        replay = Replay.parse "Setup\nSome setup.\n"
                        json = "{\"cards\":{\"Pokémon\":[{\"id\":\"sv4_1\",\"name\":\"Mega {ex}\",\"set\":\"PAR\",\"#\":\"1\",\"image\":\"https://example.com/img\",\"regulation\":\"I\",\"subtypes\":[\"ex\"],\"attacks\":[{\"name\":\"Scratch\",\"text\":\"\",\"cost\":[\"Colorless\"],\"damage\":\"10\"}],\"abilities\":[{\"name\":\"Swift Run\",\"text\":\"Once per turn, like Pokémon v_atk. Do {R} damage.\"}]}]}}"
                        expectedData =
                            { imageUrl = Just "https://example.com/img"
                            , attacks = [ { name = "Scratch", cost = [ "Colorless" ], damage = "10", effect = "" } ]
                            , abilities = [ { abilityType = "Ability", name = "Swift Run", effect = "Once per turn, like Pokémon V. Do {R} damage." } ]
                            , category = Just "pokemon"
                            , name = Just "Mega ex"
                            , regulation = Just "I"
                            , subtypes = [ "ex" ]
                            , rule = Nothing
                            , stats = Just { hp = Nothing, types = [], weakness = Nothing, resistance = Nothing, retreat = [], evolvesFrom = Nothing }
                            , localized = Nothing
                            }
                    in
                    update (GotCards [ { id = "sv4_1", name = "Mega ex" } ] (Ok json)) (Loaded "url" replay 0 0 (Just (FetchingCard "sv4_1" "Mega ex")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (ShowingCard "sv4_1" expectedData)) (Dict.fromList [ ( "sv4_1", expectedData ) ]) { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "GotTranslations lays a language's picture and text over the English data, keeping the English" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        english =
                            { imageUrl = Just "https://images.pokedata.ovh/en/DRI/23", attacks = [ { name = "Aroma Shot", cost = [ "Colorless" ], damage = "160", effect = "Heal." } ], abilities = [], category = Just "pokemon", name = Just "Arboliva ex", regulation = Just "I", subtypes = [ "ex" ], rule = Nothing, stats = Nothing, localized = Nothing }

                        json =
                            "{\"cards\":{\"Pokémon\":[{\"id\":\"x\",\"name\":\"Olithena-ex\",\"set\":\"DRI\",\"#\":\"23\",\"image\":\"https://images.pokedata.ovh/de/DRI/23\",\"regulation\":\"I\",\"subtypes\":[\"ex\"],\"attacks\":[{\"name\":\"Aromaschuss\",\"cost\":[\"Colorless\"],\"damage\":\"160\",\"text\":\"Heilt.\"}]}]}}"

                        ref =
                            { id = "sv10_23", name = "Arboliva ex" }

                        result =
                            update (GotTranslations "de" [ ref ] (Ok json)) (Loaded "url" replay 0 0 Nothing (Dict.fromList [ ( "sv10_23", english ) ]) { flipOpponent = True, debug = False, choices = Dict.empty, language = "de", decklists = Dict.empty })
                                |> Tuple.first
                    in
                    case result of
                        Loaded _ _ _ _ _ cache _ ->
                            Dict.get "sv10_23" cache
                                |> Maybe.map (\d -> { image = d.imageUrl, name = d.name, attacks = d.attacks |> List.map .name, shown = d.localized |> Maybe.map .name })
                                |> Expect.equal (Just { image = Just "https://images.pokedata.ovh/de/DRI/23", name = Just "Arboliva ex", attacks = [ "Aroma Shot" ], shown = Just "Olithena-ex" })

                        _ ->
                            Expect.fail "expected Loaded"
            , test "GotTranslations for a language the reader has left is ignored" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        model =
                            Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "fr", decklists = Dict.empty }
                    in
                    update (GotTranslations "de" [] (Ok "{}")) model
                        |> Tuple.first
                        |> Expect.equal model
            , test "GotCards reads the group a card came in as its category, and a Trainer's rule" <|
                \_ ->
                    let
                        replay = Replay.parse "Setup\nSome setup.\n"
                        json = "{\"cards\":{\"Trainer\":[{\"id\":\"sv6_150\",\"name\":\"Handheld Fan\",\"set\":\"TWM\",\"#\":\"150\",\"image\":\"https://images.pokedata.ovh/en/SV6/150\",\"regulation\":\"H\",\"subtypes\":[\"Tool\"],\"rule\":\"Move an <i>Energy</i>.\"}],\"Energy\":[{\"id\":\"svalt_113\",\"name\":\"Basic {R} Energy\",\"set\":\"SVE\",\"#\":\"2\",\"image\":\"https://images.pokedata.ovh/en/SVE/2\",\"regulation\":\"D\",\"subtypes\":[\"Basic Energy\"]}]}}"
                    in
                    update (GotCards [ { id = "sv6_150_ph", name = "Handheld Fan" }, { id = "svalt_113", name = "Basic Fire Energy" } ] (Ok json)) (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> (\model ->
                                case model of
                                    Loaded _ _ _ _ _ cache _ ->
                                        { toolCategory = Dict.get "sv6_150_ph" cache |> Maybe.andThen .category
                                        , toolRule = Dict.get "sv6_150_ph" cache |> Maybe.andThen .rule
                                        , energyCategory = Dict.get "svalt_113" cache |> Maybe.andThen .category
                                        , energyName = Dict.get "svalt_113" cache |> Maybe.andThen .name
                                        }

                                    _ ->
                                        { toolCategory = Nothing, toolRule = Nothing, energyCategory = Nothing, energyName = Nothing }
                           )
                        |> Expect.equal { toolCategory = Just "trainer", toolRule = Just "Move an Energy.", energyCategory = Just "energy", energyName = Just "Basic Fire Energy" }
            ]
        , describe "card image cache"
            [ test "CardClicked uses cache hit and shows card immediately" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        imageUrl =
                            "https://assets.tcgdex.net/en/sv/sv04/160"

                        cache =
                            Dict.fromList [ ( "sv04_160", cardDataWithImage imageUrl ) ]
                    in
                    update (CardClicked "sv04_160" "sv04_160") (Loaded "url" replay 0 0 Nothing cache { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (ShowingCard "sv04_160" (cardDataWithImage imageUrl))) cache { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "CardClicked on cache miss shows FetchingCard" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"
                    in
                    update (CardClicked "sv04_160" "sv04_160") (Loaded "url" replay 0 0 Nothing Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (FetchingCard "sv04_160" "sv04_160")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "cache is preserved after navigating to next section" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n\nTurn # 1 - A's Turn\nA drew.\n"

                        imageUrl =
                            "https://assets.tcgdex.net/en/sv/sv04/160"

                        cache =
                            Dict.fromList [ ( "sv04_160", cardDataWithImage imageUrl ) ]
                    in
                    update NextSection (Loaded "url" replay 0 0 Nothing cache { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 1 0 Nothing cache { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "GotCards success adds to cache without removing other entries" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        existingUrl =
                            "https://images.pokedata.ovh/en/SV4/160"

                        newUrl =
                            "https://images.pokedata.ovh/en/SSH/1"

                        priorCache =
                            Dict.fromList [ ( "sv04_160", cardDataWithImage existingUrl ) ]

                        expectedCache =
                            Dict.fromList
                                [ ( "sv04_160", cardDataWithImage existingUrl )
                                , ( "swsh1_1", pokemonCardData "Celebi V" newUrl )
                                ]
                    in
                    update (GotCards [ { id = "swsh1_1", name = "Celebi V" } ] (Ok (pokemonJson "SSH" "1" "Celebi V" newUrl))) (Loaded "url" replay 0 0 (Just (FetchingCard "swsh1_1" "Celebi V")) priorCache { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (ShowingCard "swsh1_1" (pokemonCardData "Celebi V" newUrl))) expectedCache { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "GotCards network error does not populate the cache" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"
                    in
                    update (GotCards [ { id = "sv04_160", name = "sv04_160" } ] (Err Http.NetworkError)) (Loaded "url" replay 0 0 (Just (FetchingCard "sv04_160" "sv04_160")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (CardNotFound "sv04_160")) Dict.empty { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
            , test "cache hit fires no HTTP command" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        imageUrl =
                            "https://assets.tcgdex.net/en/sv/sv04/160"

                        cache =
                            Dict.fromList [ ( "sv04_160", cardDataWithImage imageUrl ) ]
                    in
                    update (CardClicked "sv04_160" "sv04_160") (Loaded "url" replay 0 0 Nothing cache { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty })
                        |> Tuple.second
                        |> Expect.equal Cmd.none
            ]
        , describe "player identification"
            [ test "identifies the player with revealed hand as red" <|
                \_ ->
                    setupWith { redFirst = True }
                        |> Replay.parse
                        |> .players
                        |> Expect.equal (Just { red = "A", blue = "B" })
            , test "works when red player draws second" <|
                \_ ->
                    setupWith { redFirst = False }
                        |> Replay.parse
                        |> .players
                        |> Expect.equal (Just { red = "A", blue = "B" })
            , test "is not fooled by mulligan bullets after both draws" <|
                \_ ->
                    String.join "\n"
                        [ "Setup"
                        , "A drew 7 cards for the opening hand."
                        , "- 7 drawn cards."
                        , "   • Card1, Card2"
                        , "B drew 7 cards for the opening hand."
                        , "- 7 drawn cards."
                        , "A took a mulligan."
                        , "- Cards revealed from Mulligan 1"
                        , "   • Card3, Card4"
                        ]
                        |> Replay.parse
                        |> .players
                        |> Expect.equal (Just { red = "A", blue = "B" })
            ]
        , describe "hand state"
            [ test "OpeningDraw adds unknown cards" <|
                \_ ->
                    let
                        group =
                            { raw = "A drew 7 cards for the opening hand."
                            , action = Action.OpeningDraw { player = "A", count = 7 }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    handStep "A" emptyHand group
                        |> .red
                        |> List.length
                        |> Expect.equal 7

            , test "OpeningDraw with CardList bullet uses known cards" <|
                \_ ->
                    let
                        cards =
                            [ { id = "sv1_1", name = "Bulbasaur" }
                            , { id = "sv1_2", name = "Ivysaur" }
                            ]

                        group =
                            { raw = "A drew 2 cards for the opening hand."
                            , action = Action.OpeningDraw { player = "A", count = 2 }
                            , details =
                                [ { raw = "2 drawn cards."
                                  , action = Action.UnknownAction "2 drawn cards."
                                  , bullets =
                                        [ { raw = "(sv1_1) Bulbasaur, (sv1_2) Ivysaur"
                                          , action = Action.CardList cards
                                          }
                                        ]
                                  }
                                ]
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    handStep "A" emptyHand group
                        |> .red
                        |> Expect.equal [ Just { id = "sv1_1", name = "Bulbasaur" }, Just { id = "sv1_2", name = "Ivysaur" } ]

            , test "PlayedTrainer removes card from hand" <|
                \_ ->
                    let
                        card =
                            { id = "sv1_100", name = "Nest Ball" }

                        startHand =
                            { red = [ Just card, Nothing ], blue = [] }

                        group =
                            { raw = "A played (sv1_100) Nest Ball."
                            , action = Action.PlayedTrainer { player = "A", card = card }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    handStep "A" startHand group
                        |> .red
                        |> Expect.equal [ Nothing ]

            , test "Drew adds named card to hand" <|
                \_ ->
                    let
                        card =
                            { id = "sv1_50", name = "Pikachu" }

                        group =
                            { raw = "A drew (sv1_50) Pikachu."
                            , action = Action.Drew { player = "A", card = Just card }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    handStep "A" emptyHand group
                        |> .red
                        |> Expect.equal [ Just card ]

            , test "detail DrewCount with CardList adds known cards" <|
                \_ ->
                    let
                        cards =
                            [ { id = "sv1_1", name = "Bulbasaur" }, { id = "sv1_2", name = "Ivysaur" } ]

                        group =
                            { raw = "A played (sv1_90) Trainer."
                            , action = Action.PlayedTrainer { player = "A", card = { id = "sv1_90", name = "Trainer" } }
                            , details =
                                [ { raw = "A drew 2 cards."
                                  , action = Action.DrewCount { player = "A", count = 2 }
                                  , bullets =
                                        [ { raw = "(sv1_1) Bulbasaur, (sv1_2) Ivysaur"
                                          , action = Action.CardList cards
                                          }
                                        ]
                                  }
                                ]
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }

                        startHand =
                            { red = [ Just { id = "sv1_90", name = "Trainer" } ], blue = [] }
                    in
                    handStep "A" startHand group
                        |> .red
                        |> Expect.equal [ Just { id = "sv1_1", name = "Bulbasaur" }, Just { id = "sv1_2", name = "Ivysaur" } ]

            , test "opponent draws go to blue hand" <|
                \_ ->
                    let
                        group =
                            { raw = "B drew a card."
                            , action = Action.Drew { player = "B", card = Nothing }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    handStep "A" emptyHand group
                        |> .blue
                        |> List.length
                        |> Expect.equal 1

            , test "MulliganTaken replaces hand with 7 unknowns" <|
                \_ ->
                    let
                        startHand =
                            { red = [ Nothing, Nothing, Nothing ], blue = [] }

                        group =
                            { raw = "A took a mulligan."
                            , action = Action.MulliganTaken { player = "A", count = 1 }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    handStep "A" startHand group
                        |> .red
                        |> Expect.equal (List.repeat 7 Nothing)

            , test "TookPrize does not add cards (CardAddedToHand groups do it)" <|
                \_ ->
                    let
                        prize =
                            { raw = "A took 2 Prize cards."
                            , action = Action.TookPrize { player = "A", count = 2 }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }

                        added1 =
                            { raw = "A card was added to A's hand."
                            , action = Action.CardAddedToHand { card = Nothing, player = "A" }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }

                        added2 =
                            { raw = "(sv1_1) Pikachu was added to A's hand."
                            , action = Action.CardAddedToHand { card = Just { id = "sv1_1", name = "Pikachu" }, player = "A" }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }

                        startHand =
                            { red = [ Just { id = "sv1_50", name = "Raichu" } ], blue = [] }

                        finalHand =
                            List.foldl (\g h -> handStep "A" h g) startHand [ prize, added1, added2 ]
                    in
                    finalHand.red
                        |> List.length
                        |> Expect.equal 3

            , test "TookPrize with named cards ends up with correct known cards" <|
                \_ ->
                    let
                        prize =
                            { raw = "A took 2 Prize cards."
                            , action = Action.TookPrize { player = "A", count = 2 }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }

                        card1 =
                            { id = "sv6_130", name = "Dragapult ex" }

                        card2 =
                            { id = "sv6_165", name = "Unfair Stamp" }

                        added1 =
                            { raw = "(sv6_130) Dragapult ex was added to A's hand."
                            , action = Action.CardAddedToHand { card = Just card1, player = "A" }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }

                        added2 =
                            { raw = "(sv6_165) Unfair Stamp was added to A's hand."
                            , action = Action.CardAddedToHand { card = Just card2, player = "A" }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }

                        finalHand =
                            List.foldl (\g h -> handStep "A" h g) emptyHand [ prize, added1, added2 ]
                    in
                    finalHand.red
                        |> Expect.equal [ Just card1, Just card2 ]

            , test "tryCardList parses multi-card bullet" <|
                \_ ->
                    Action.parseAction "(sv1_1) Bulbasaur, (sv1_2) Ivysaur"
                        |> Expect.equal
                            (Action.CardList
                                [ { id = "sv1_1", name = "Bulbasaur" }
                                , { id = "sv1_2", name = "Ivysaur" }
                                ]
                            )
            ]

        , describe "pile state"
            [ test "emptyPiles starts with 60 in each deck, 0 in each discard, 0 prizes" <|
                \_ ->
                    emptyPiles
                        |> Expect.equal { deckRed = 60, deckBlue = 60, discardRed = 0, discardBlue = 0, prizesRed = 0, prizesBlue = 0, buriedRed = 0, buriedBlue = 0 }

            , test "OpeningDraw decreases the drawing player's deck" <|
                \_ ->
                    let
                        group =
                            { raw = "A drew 7 cards for the opening hand."
                            , action = Action.OpeningDraw { player = "A", count = 7 }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    pilesStep "A" False emptyPiles group
                        |> .deckRed
                        |> Expect.equal 53

            , test "opponent OpeningDraw decreases blue deck" <|
                \_ ->
                    let
                        group =
                            { raw = "B drew 7 cards for the opening hand."
                            , action = Action.OpeningDraw { player = "B", count = 7 }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    pilesStep "A" False emptyPiles group
                        |> .deckBlue
                        |> Expect.equal 53

            , test "DrewCount in detail decreases deck" <|
                \_ ->
                    let
                        group =
                            { raw = "A played (sv1_90) Trainer."
                            , action = Action.PlayedTrainer { player = "A", card = { id = "sv1_90", name = "Trainer" } }
                            , details =
                                [ { raw = "A drew 3 cards."
                                  , action = Action.DrewCount { player = "A", count = 3 }
                                  , bullets = []
                                  }
                                ]
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    -- A draw with no revealed cards is the opponent's: Enrich moves
                    -- it from the recorder ("A") to "B" before piles are counted.
                    pilesStep "A" False emptyPiles group
                        |> .deckBlue
                        |> Expect.equal 57

            , test "DiscardedCard increases discard pile" <|
                \_ ->
                    let
                        group =
                            { raw = "A discarded (sv1_50) Pikachu."
                            , action = Action.DiscardedCard { player = "A", card = { id = "sv1_50", name = "Pikachu" } }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    pilesStep "A" False emptyPiles group
                        |> .discardRed
                        |> Expect.equal 1

            , test "visibleCards lists the player's known hand and discard, not the opponent's" <|
                \_ ->
                    let
                        known =
                            { emptyKnown
                                | hand = { red = [ Just { id = "a_1", name = "Stamp" }, Nothing ], blue = [ Just { id = "b_1", name = "Judge" } ] }
                                , discard = { red = [ { id = "a_2", name = "Ultra Ball" } ], blue = [] }
                            }
                    in
                    visibleCards { red = "A", blue = "B" } known "A"
                        |> List.map .name
                        |> Expect.equal [ "Stamp", "Ultra Ball" ]

            , test "ShuffledInto increases deck" <|
                \_ ->
                    let
                        group =
                            { raw = "A shuffled (sv1_50) Pikachu into the deck."
                            , action = Action.ShuffledInto { player = "A", card = Just { id = "sv1_50", name = "Pikachu" }, count = Nothing }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    pilesStep "A" False emptyPiles group
                        |> .deckRed
                        |> Expect.equal 61

            , test "PlayedPokemon to ActiveSpot during setup sets 6 prizes and removes 6 from deck" <|
                \_ ->
                    let
                        group =
                            { raw = "A played (sv1_1) Bulbasaur to the Active Spot."
                            , action = Action.PlayedPokemon { player = "A", card = { id = "sv1_1", name = "Bulbasaur" }, position = Action.ActiveSpot }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    pilesStep "A" True emptyPiles group
                        |> (\p -> ( p.prizesRed, p.deckRed ))
                        |> Expect.equal ( 6, 54 )

            , test "PlayedPokemon to ActiveSpot mid-game does not change prizes" <|
                \_ ->
                    let
                        setupPiles =
                            { emptyPiles | prizesRed = 4, deckRed = 40 }

                        group =
                            { raw = "A played (sv1_1) Bulbasaur to the Active Spot."
                            , action = Action.PlayedPokemon { player = "A", card = { id = "sv1_1", name = "Bulbasaur" }, position = Action.ActiveSpot }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    pilesStep "A" False setupPiles group
                        |> (\p -> ( p.prizesRed, p.deckRed ))
                        |> Expect.equal ( 4, 40 )
            ]

        , describe "current play"
            [ test "TookPrize with CardAddedToHand details returns Just with drawn cards" <|
                \_ ->
                    let
                        players =
                            { red = "A", blue = "B" }

                        card1 =
                            { id = "sv6_130", name = "Dragapult ex" }

                        card2 =
                            { id = "sv6_165", name = "Unfair Stamp" }

                        group =
                            { raw = "A took 2 Prize cards."
                            , action = Action.TookPrize { player = "A", count = 2 }
                            , details =
                                [ { raw = "(sv6_130) Dragapult ex was added to A's hand."
                                  , action = Action.CardAddedToHand { card = Just card1, player = "A" }
                                  , bullets = []
                                  }
                                , { raw = "(sv6_165) Unfair Stamp was added to A's hand."
                                  , action = Action.CardAddedToHand { card = Just card2, player = "A" }
                                  , bullets = []
                                  }
                                ]
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    currentPlayFromGroup players (enrichedGroup players group)
                        |> Expect.equal
                            (Just
                                { player = "A"
                                , card = Nothing
                                , red = { discarded = [], shuffled = [], drawn = [ Just card1, Just card2 ], benched = [] }
                                , blue = { discarded = [], shuffled = [], drawn = [], benched = [] }
                                , tookPrize = True
                                , activated = False
                                }
                            )

            , test "TookPrize with unknown prize cards returns Just with Nothing entries" <|
                \_ ->
                    let
                        players =
                            { red = "A", blue = "B" }

                        group =
                            { raw = "A took 2 Prize cards."
                            , action = Action.TookPrize { player = "A", count = 2 }
                            , details =
                                [ { raw = "A card was added to A's hand."
                                  , action = Action.CardAddedToHand { card = Nothing, player = "A" }
                                  , bullets = []
                                  }
                                , { raw = "A card was added to A's hand."
                                  , action = Action.CardAddedToHand { card = Nothing, player = "A" }
                                  , bullets = []
                                  }
                                ]
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    currentPlayFromGroup players (enrichedGroup players group)
                        |> Expect.equal
                            (Just
                                { player = "A"
                                , card = Nothing
                                , red = { discarded = [], shuffled = [], drawn = [ Nothing, Nothing ], benched = [] }
                                , blue = { discarded = [], shuffled = [], drawn = [], benched = [] }
                                , tookPrize = True
                                , activated = False
                                }
                            )

            , test "TookPrize with no details returns Nothing" <|
                \_ ->
                    let
                        players =
                            { red = "A", blue = "B" }

                        group =
                            { raw = "A took a Prize card."
                            , action = Action.TookPrize { player = "A", count = 1 }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    currentPlayFromGroup players (enrichedGroup players group)
                        |> Expect.equal Nothing

            , test "non-trainer action returns Nothing" <|
                \_ ->
                    let
                        players =
                            { red = "A", blue = "B" }

                        group =
                            { raw = "A drew a card."
                            , action = Action.Drew { player = "A", card = Nothing }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    currentPlayFromGroup players (enrichedGroup players group)
                        |> Expect.equal Nothing

            , test "PlayedTrainer with no discards returns Just with empty discards" <|
                \_ ->
                    let
                        players =
                            { red = "A", blue = "B" }

                        card =
                            { id = "sv1_100", name = "Nest Ball" }

                        group =
                            { raw = "A played (sv1_100) Nest Ball."
                            , action = Action.PlayedTrainer { player = "A", card = card }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    currentPlayFromGroup players (enrichedGroup players group)
                        |> Expect.equal
                            (Just
                                { player = "A"
                                , card = Just card
                                , red = { discarded = [], shuffled = [], drawn = [], benched = [] }
                                , blue = { discarded = [], shuffled = [], drawn = [], benched = [] }
                                , tookPrize = False
                                , activated = False
                                }
                            )

            , test "PlayedTrainer with DiscardedCard detail includes that card in discards" <|
                \_ ->
                    let
                        players =
                            { red = "A", blue = "B" }

                        played =
                            { id = "sv4_160", name = "Ultra Ball" }

                        discardedCard =
                            { id = "sv1_50", name = "Pikachu" }

                        group =
                            { raw = "A played (sv4_160) Ultra Ball."
                            , action = Action.PlayedTrainer { player = "A", card = played }
                            , details =
                                [ { raw = "A discarded (sv1_50) Pikachu."
                                  , action = Action.DiscardedCard { player = "A", card = discardedCard }
                                  , bullets = []
                                  }
                                ]
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    currentPlayFromGroup players (enrichedGroup players group)
                        |> Expect.equal
                            (Just
                                { player = "A"
                                , card = Just played
                                , red = { discarded = [ Just discardedCard ], shuffled = [], drawn = [], benched = [] }
                                , blue = { discarded = [], shuffled = [], drawn = [], benched = [] }
                                , tookPrize = False
                                , activated = False
                                }
                            )

            , test "PlayedTrainer with Discarded+CardList bullet includes those cards in discards" <|
                \_ ->
                    let
                        players =
                            { red = "A", blue = "B" }

                        played =
                            { id = "sv4_160", name = "Ultra Ball" }

                        energy1 =
                            { id = "mee_1", name = "Basic Fire Energy" }

                        energy2 =
                            { id = "mee_4", name = "Basic Psychic Energy" }

                        group =
                            { raw = "A played (sv4_160) Ultra Ball."
                            , action = Action.PlayedTrainer { player = "A", card = played }
                            , details =
                                [ { raw = "A discarded 2 cards."
                                  , action = Action.Discarded { player = "A", count = 2 }
                                  , bullets =
                                        [ { raw = "(mee_1) Basic Fire Energy, (mee_4) Basic Psychic Energy"
                                          , action = Action.CardList [ energy1, energy2 ]
                                          }
                                        ]
                                  }
                                ]
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    currentPlayFromGroup players (enrichedGroup players group)
                        |> Expect.equal
                            (Just
                                { player = "A"
                                , card = Just played
                                , red = { discarded = [ Just energy1, Just energy2 ], shuffled = [], drawn = [], benched = [] }
                                , blue = { discarded = [], shuffled = [], drawn = [], benched = [] }
                                , tookPrize = False
                                , activated = False
                                }
                            )

            , test "PlayedTrainer with DrewCount+CardList collects drawn cards and excludes them from nothing else" <|
                \_ ->
                    let
                        players =
                            { red = "A", blue = "B" }

                        played =
                            { id = "sv4_160", name = "Ultra Ball" }

                        drew1 =
                            { id = "sv1_1", name = "Bulbasaur" }

                        drew2 =
                            { id = "sv1_2", name = "Ivysaur" }

                        group =
                            { raw = "A played (sv4_160) Ultra Ball."
                            , action = Action.PlayedTrainer { player = "A", card = played }
                            , details =
                                [ { raw = "A drew 2 cards."
                                  , action = Action.DrewCount { player = "A", count = 2 }
                                  , bullets =
                                        [ { raw = "(sv1_1) Bulbasaur, (sv1_2) Ivysaur"
                                          , action = Action.CardList [ drew1, drew2 ]
                                          }
                                        ]
                                  }
                                ]
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    currentPlayFromGroup players (enrichedGroup players group)
                        |> Expect.equal
                            (Just
                                { player = "A"
                                , card = Just played
                                , red = { discarded = [], shuffled = [], drawn = [ Just drew1, Just drew2 ], benched = [] }
                                , blue = { discarded = [], shuffled = [], drawn = [], benched = [] }
                                , tookPrize = False
                                , activated = False
                                }
                            )

            , test "PlayedTrainer with ShuffledInto detail collects shuffled cards" <|
                \_ ->
                    let
                        players =
                            { red = "A", blue = "B" }

                        played =
                            { id = "sv4_160", name = "Ultra Ball" }

                        shuffled1 =
                            { id = "sv1_1", name = "Bulbasaur" }

                        group =
                            { raw = "A played (sv4_160) Ultra Ball."
                            , action = Action.PlayedTrainer { player = "A", card = played }
                            , details =
                                [ { raw = "A shuffled (sv1_1) Bulbasaur into the deck."
                                  , action = Action.ShuffledInto { player = "A", card = Just shuffled1, count = Nothing }
                                  , bullets = []
                                  }
                                ]
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    currentPlayFromGroup players (enrichedGroup players group)
                        |> Expect.equal
                            (Just
                                { player = "A"
                                , card = Just played
                                , red = { discarded = [], shuffled = [ Just shuffled1 ], drawn = [], benched = [] }
                                , blue = { discarded = [], shuffled = [], drawn = [], benched = [] }
                                , tookPrize = False
                                , activated = False
                                }
                            )

            , test "PlayedTrainer with ShuffledInto count+CardList bullet collects shuffled cards" <|
                \_ ->
                    let
                        players =
                            { red = "A", blue = "B" }

                        played =
                            { id = "sv9_108", name = "Lillie's Determination" }

                        dark =
                            { id = "mee_6", name = "Basic Darkness Energy" }

                        ultraBall =
                            { id = "sv4_160", name = "Ultra Ball" }

                        group =
                            { raw = "A played (sv9_108) Lillie's Determination."
                            , action = Action.PlayedTrainer { player = "A", card = played }
                            , details =
                                [ { raw = "A shuffled 2 cards into their deck."
                                  , action = Action.ShuffledInto { player = "A", card = Nothing, count = Just 2 }
                                  , bullets =
                                        [ { raw = "(mee_6) Basic Darkness Energy, (sv4_160) Ultra Ball"
                                          , action = Action.CardList [ dark, ultraBall ]
                                          }
                                        ]
                                  }
                                ]
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    currentPlayFromGroup players (enrichedGroup players group)
                        |> Expect.equal
                            (Just
                                { player = "A"
                                , card = Just played
                                , red = { discarded = [], shuffled = [ Just dark, Just ultraBall ], drawn = [], benched = [] }
                                , blue = { discarded = [], shuffled = [], drawn = [], benched = [] }
                                , tookPrize = False
                                , activated = False
                                }
                            )

            , test "UsedAttack with DiscardedCard detail returns Just with discards" <|
                \_ ->
                    let
                        players =
                            { red = "A", blue = "B" }

                        attacker =
                            { player = "A", card = { id = "sv7_58", name = "Slowking" }, instance = Nothing }

                        discardedCard =
                            { id = "me4_61_ph", name = "Metagross" }

                        group =
                            { raw = "A's (sv7_58) Slowking used Seek Inspiration on B's (sv8-5_27) Wellspring Mask Ogerpon ex for 300 damage."
                            , action =
                                Action.UsedAttack
                                    { attacker = attacker
                                    , move = "Seek Inspiration"
                                    , target = Nothing
                                    , modifier = Nothing
                                    }
                            , details =
                                [ { raw = "A discarded (me4_61_ph) Metagross."
                                  , action = Action.DiscardedCard { player = "A", card = discardedCard }
                                  , bullets = []
                                  }
                                ]
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    currentPlayFromGroup players (enrichedGroup players group)
                        |> Expect.equal
                            (Just
                                { player = "A"
                                , card = Nothing
                                , red = { discarded = [ Just discardedCard ], shuffled = [], drawn = [], benched = [] }
                                , blue = { discarded = [], shuffled = [], drawn = [], benched = [] }
                                , tookPrize = False
                                , activated = False
                                }
                            )

            , test "UsedAttack with no discard details returns Nothing" <|
                \_ ->
                    let
                        players =
                            { red = "A", blue = "B" }

                        attacker =
                            { player = "A", card = { id = "sv7_58", name = "Slowking" }, instance = Nothing }

                        group =
                            { raw = "A's (sv7_58) Slowking used Seek Inspiration on B's (sv8-5_27) Wellspring Mask Ogerpon ex for 300 damage."
                            , action =
                                Action.UsedAttack
                                    { attacker = attacker
                                    , move = "Seek Inspiration"
                                    , target = Nothing
                                    , modifier = Nothing
                                    }
                            , details = []
                            , moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                    in
                    currentPlayFromGroup players (enrichedGroup players group)
                        |> Expect.equal Nothing
            ]
        , describe "bench state"
            [ test "DrewAndPlayed parses correctly" <|
                \_ ->
                    Action.parseAction "A drew 2 cards and played them to the Bench."
                        |> Expect.equal (Action.DrewAndPlayed { player = "A", count = 2, position = Action.BenchSpot })
            , test "DrewAndPlayed group has detail with CardList bullet" <|
                \_ ->
                    let
                        group =
                            Enrich.groupSection
                                [ TopLine "A played (me2-5_184) Buddy-Buddy Poffin."
                                , DetailLine "A drew 2 cards and played them to the Bench."
                                , BulletLine "(me2-5_171) Fan Rotom, (sv6_56) Froakie"
                                , DetailLine "A shuffled their deck."
                                ]
                                |> List.head
                                |> Maybe.withDefault
                                    { raw = "", action = Action.UnknownAction "", details = [], moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                        drewDetail =
                            group.details
                                |> List.filter (\d -> d.action == Action.DrewAndPlayed { player = "A", count = 2, position = Action.BenchSpot })
                                |> List.head
                    in
                    drewDetail
                        |> Maybe.map (\d -> List.length d.bullets)
                        |> Expect.equal (Just 1)
            , test "DrewAndPlayed detail adds cards to bench via bullet CardList" <|
                \_ ->
                    let
                        fanRotom = { id = "me2-5_171", name = "Fan Rotom" }
                        froakie  = { id = "sv6_56",    name = "Froakie" }
                        group =
                            Enrich.groupSection
                                [ TopLine "A played (me2-5_184) Buddy-Buddy Poffin."
                                , DetailLine "A drew 2 cards and played them to the Bench."
                                , BulletLine "(me2-5_171) Fan Rotom, (sv6_56) Froakie"
                                , DetailLine "A shuffled their deck."
                                ]
                                |> List.head
                                |> Maybe.withDefault
                                    { raw = "", action = Action.UnknownAction "", details = [], moves = []
                            , effects = []
                            , targets = []
                            , choicePoints = []
                            , problems = []
                            }
                        bench =
                            benchStateOf { red = "A", blue = "B" } (applyGroupToInstances group emptyInstances)
                    in
                    bench.red
                        |> Expect.equalLists [ fanRotom, froakie ]
            ]
        , describe "attachment instance tracking (regression)"
            [ test "KnockedOut removes only the KO'd instance's attachments, leaving a bench duplicate untouched" <|
                \_ ->
                    let
                        ( inst, atts ) =
                            finalAttachments
                                [ TopLine "A played (aaa_1) Foo to the Bench."
                                , TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                                , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                                , TopLine "B's (bbb_1) Bar used Tackle on A's (aaa_1) Foo for 200 damage."
                                , TopLine "A's (aaa_1) Foo was Knocked Out!"
                                , DetailLine "1 cards were discarded from A's (aaa_1) Foo."
                                , BulletLine "(mee_8) Basic Metal Energy"
                                ]

                        benchItems =
                            firstInstance "A" "aaa_1" inst
                                |> Maybe.map (lookupAttachments atts)
                                |> Maybe.withDefault []
                    in
                    List.length benchItems |> Expect.equal 1
            , test "NCardsDiscardedFrom in a KnockedOut group does not fall back to a bench duplicate" <|
                \_ ->
                    let
                        ( inst, atts ) =
                            finalAttachments
                                [ TopLine "A played (aaa_1) Foo to the Bench."
                                , TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                                , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                                , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                                , TopLine "B's (bbb_1) Bar used Tackle on A's (aaa_1) Foo for 200 damage."
                                , TopLine "A's (aaa_1) Foo was Knocked Out!"
                                , DetailLine "2 cards were discarded from A's (aaa_1) Foo."
                                , BulletLine "(mee_8) Basic Metal Energy, (mee_8) Basic Metal Energy"
                                ]

                        benchItems =
                            firstInstance "A" "aaa_1" inst
                                |> Maybe.map (lookupAttachments atts)
                                |> Maybe.withDefault []
                    in
                    List.length benchItems |> Expect.equal 1
            , test "Retreated moves the specific active instance's attachments to bench, not a duplicate's" <|
                \_ ->
                    let
                        ( inst, atts ) =
                            finalAttachments
                                [ TopLine "A played (aaa_1) Foo to the Bench."
                                , TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                                , TopLine "A attached (mee_1) Basic Grass Energy to (aaa_1) Foo in the Active Spot."
                                , TopLine "A retreated (aaa_1) Foo to the Bench."
                                ]

                        active =
                            activeOf inst "A" "aaa_1"
                    in
                    -- retreatToFront puts the retreated instance at the bench head, so
                    -- firstInstance (active-first-then-bench) now surfaces it: its items
                    -- should be the energy that was attached while it was Active, not the
                    -- other instance's Bench-attached energy.
                    ( active
                    , firstInstance "A" "aaa_1" inst |> Maybe.map (lookupAttachments atts)
                    )
                        |> Expect.equal ( Nothing, Just [ { id = "mee_1", name = "Basic Grass Energy" } ] )
            , test "NCardsDiscardedFrom on a retreat only strips the retreated instance, not the untouched bench duplicate" <|
                \_ ->
                    let
                        ( inst, atts ) =
                            finalAttachments
                                [ TopLine "A played (aaa_1) Foo to the Bench."
                                , TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                                , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo in the Active Spot."
                                , TopLine "A retreated (aaa_1) Foo to the Bench."
                                , DetailLine "1 cards were discarded from A's (aaa_1) Foo."
                                , BulletLine "(mee_8) Basic Metal Energy"
                                ]

                        benchCounts =
                            benchOf inst "A" "aaa_1"
                                |> List.map (\iid -> lookupAttachments atts iid |> List.length)
                    in
                    List.sort benchCounts |> Expect.equal [ 0, 1 ]
            , test "MovedToActive promotes the untouched bench instance, not the one that just retreated" <|
                \_ ->
                    let
                        -- Instance ids are assigned in appearance order starting at 0:
                        -- the 1st "played to the Bench" line is instance 0, the 2nd is
                        -- instance 1. Instance 0 gets promoted then retreated; the final
                        -- MovedToActive must promote instance 1 instead of re-promoting 0.
                        ( inst, _ ) =
                            finalAttachments
                                [ TopLine "A played (aaa_1) Foo to the Bench."
                                , TopLine "A played (aaa_1) Foo to the Bench."
                                , TopLine "A's (aaa_1) Foo is now in the Active Spot."
                                , TopLine "A retreated (aaa_1) Foo to the Bench."
                                , TopLine "A's (aaa_1) Foo is now in the Active Spot."
                                ]

                        finalActive =
                            activeOf inst "A" "aaa_1"
                    in
                    finalActive |> Expect.equal (Just 1)
            , test "Switched with the same card id swaps active and bench instances without losing either" <|
                \_ ->
                    let
                        ( inst, atts ) =
                            finalAttachments
                                [ TopLine "A played (aaa_1) Foo to the Bench."
                                , TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A attached (mee_8) Basic Metal Energy to (aaa_1) Foo on the Bench."
                                , TopLine "A attached (mee_1) Basic Grass Energy to (aaa_1) Foo in the Active Spot."
                                , TopLine "A's (aaa_1) Foo was switched with A's (aaa_1) Foo to become the Active Pokémon."
                                ]

                        activeItems =
                            activeOf inst "A" "aaa_1"
                                |> Maybe.map (lookupAttachments atts)
                                |> Maybe.withDefault []
                    in
                    activeItems |> Expect.equal [ { id = "mee_8", name = "Basic Metal Energy" } ]
            ]
        , describe "discard modal popups"
            [ test "DiscardClicked opens the discard modal for that player" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        ctx =
                            { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty }
                    in
                    update (DiscardClicked "A") (Loaded "url" replay 0 0 Nothing Dict.empty ctx)
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (ShowingPile DiscardPile "A" Nothing)) Dict.empty ctx)
            , test "clicking a cached card in the discard modal shows the big card inside the modal" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        ctx =
                            { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty }

                        cache =
                            Dict.fromList [ ( "sv04_160", cardDataWithImage "https://assets.tcgdex.net/en/sv/sv04/160" ) ]
                    in
                    update (PileCardClicked "sv04_160" "Foo") (Loaded "url" replay 0 0 (Just (ShowingPile DiscardPile "A" Nothing)) cache ctx)
                        |> Tuple.first
                        |> Expect.equal
                            (Loaded "url" replay 0 0 (Just (ShowingPile DiscardPile "A" (Just (ShowingCard "sv04_160" (cardDataWithImage "https://assets.tcgdex.net/en/sv/sv04/160"))))) cache ctx)
            , test "CloseCard on a card opened from the discard modal returns to the modal, then closes it" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        ctx =
                            { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty }

                        open =
                            Loaded "url" replay 0 0 (Just (ShowingPile DiscardPile "A" (Just (CardNotFound "x")))) Dict.empty ctx

                        modalOnly =
                            update CloseCard open |> Tuple.first
                    in
                    ( modalOnly
                    , update CloseCard modalOnly |> Tuple.first
                    )
                        |> Expect.equal
                            ( Loaded "url" replay 0 0 (Just (ShowingPile DiscardPile "A" Nothing)) Dict.empty ctx
                            , Loaded "url" replay 0 0 Nothing Dict.empty ctx
                            )
            , test "Escape closes the open popup, one layer at a time" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        ctx =
                            { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty }

                        stacked =
                            Loaded "url" replay 0 0 (Just (ShowingPile DiscardPile "A" (Just (CardNotFound "x")))) Dict.empty ctx

                        afterFirst =
                            update (KeyDown "Escape") stacked |> Tuple.first
                    in
                    ( afterFirst, update (KeyDown "Escape") afterFirst |> Tuple.first )
                        |> Expect.equal
                            ( Loaded "url" replay 0 0 (Just (ShowingPile DiscardPile "A" Nothing)) Dict.empty ctx
                            , Loaded "url" replay 0 0 Nothing Dict.empty ctx
                            )
            , test "Escape closes a plain card popup" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        ctx =
                            { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty }
                    in
                    update (KeyDown "Escape") (Loaded "url" replay 0 0 (Just (CardNotFound "x")) Dict.empty ctx)
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 Nothing Dict.empty ctx)
            , test "choices survive being written to and read back from the URL" <|
                \_ ->
                    let
                        choices =
                            Dict.fromList [ ( choiceKey 6 4 1 0, 5 ), ( choiceKey 2 0 0 1, 3 ) ]
                    in
                    ( encodeChoices choices, decodeChoices (encodeChoices choices) == choices )
                        |> Expect.equal ( "2.0.0.1:3,6.4.1.0:5", True )
            , test "malformed choices are ignored" <|
                \_ ->
                    decodeChoices "6.4.1.0:5,junk,1.2:3,a.b.c.d:1,6.4.1.1:x,"
                        |> Dict.toList
                        |> Expect.equal [ ( "6.4.1.0", 5 ) ]
            , test "only the choices for a group are handed to it, keyed by line and role" <|
                \_ ->
                    decodeChoices "6.4.1.0:5,6.4.0.1:2,6.5.1.0:9,7.4.1.0:8"
                        |> (\c -> groupChoicesFor c 6 4)
                        |> Dict.toList
                        |> Expect.equal [ ( ( 0, 1 ), 2 ), ( ( 1, 0 ), 5 ) ]
            , test "choosing records the choice and choosing it again takes it back" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        ctx =
                            { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty }

                        start =
                            Loaded "url" replay 0 0 Nothing Dict.empty ctx

                        choicesOf m =
                            case m of
                                Loaded _ _ _ _ _ _ c ->
                                    Dict.toList c.choices

                                _ ->
                                    []

                        chosen =
                            update (ChoiceMade "0.0.0.0" 3) start |> Tuple.first
                    in
                    ( choicesOf chosen, choicesOf (update (ChoiceMade "0.0.0.0" 3) chosen |> Tuple.first) )
                        |> Expect.equal ( [ ( "0.0.0.0", 3 ) ], [] )
            , test "choices saved next to a fixture fill in, but never override, the ones in the URL" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        ctx =
                            { flipOpponent = True, debug = False, choices = Dict.fromList [ ( "0.0.0.0", 1 ) ], language = "en", decklists = Dict.empty }

                        loaded =
                            Loaded "url" replay 0 0 Nothing Dict.empty ctx
                    in
                    update (GotSidecarChoices (Ok "choices=0.0.0.0:9,1.2.3.0:4\n")) loaded
                        |> Tuple.first
                        |> (\m ->
                                case m of
                                    Loaded _ _ _ _ _ _ c ->
                                        Dict.toList c.choices

                                    _ ->
                                        []
                           )
                        |> Expect.equal [ ( "0.0.0.0", 1 ), ( "1.2.3.0", 4 ) ]
            , test "resetting the choices forgets them all and clears them from the URL" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        ctx =
                            { flipOpponent = True, debug = True, choices = Dict.fromList [ ( "1.2.3.0", 4 ), ( "5.6.0.0", 7 ) ], language = "en", decklists = Dict.empty }

                        ( after, _ ) =
                            update ResetChoices (Loaded "url" replay 0 0 Nothing Dict.empty ctx)
                    in
                    case after of
                        Loaded _ _ _ _ _ _ c ->
                            Dict.toList c.choices |> Expect.equal []

                        _ ->
                            Expect.fail "expected a loaded model"
            , test "going to a group sets the section and group, and clamps to what exists" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n\nTurn # 1 - A's Turn\nA drew a card.\nA played (aaa_1) Foo.\n"

                        ctx =
                            { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty }

                        start =
                            Loaded "url" replay 0 0 (Just (CardNotFound "x")) Dict.empty ctx

                        position m =
                            case m of
                                Loaded _ _ i g popup _ _ ->
                                    ( i, g, popup )

                                _ ->
                                    ( -1, -1, Nothing )
                    in
                    ( update (GoToGroup 1 1) start |> Tuple.first |> position
                    , update (GoToGroup 9 9) start |> Tuple.first |> position
                    )
                        |> Expect.equal ( ( 1, 1, Nothing ), ( 1, 1, Nothing ) )
            , test "deciding a choice takes it out of the pending ambiguities" <|
                \_ ->
                    let
                        log =
                            String.join "\n"
                                [ "Setup"
                                , "Mom chose tails for the opening coin flip."
                                , "zosiu won the coin toss."
                                , "zosiu decided to go first."
                                , "zosiu drew 7 cards for the opening hand."
                                , "- 7 drawn cards."
                                , "   \u{2022} (aaa_1) Foo, (aaa_2) Bar"
                                , "Mom drew 7 cards for the opening hand."
                                , "- 7 drawn cards."
                                , "zosiu played (aaa_1) Foo to the Active Spot."
                                , "zosiu played (aaa_1) Foo to the Bench."
                                , "Mom played (bbb_1) Bar to the Active Spot."
                                , ""
                                , "zosiu's Turn"
                                , "zosiu's (aaa_1) Foo was Knocked Out!"
                                ]

                        replay =
                            Replay.parse log

                        pending choices =
                            case replay.players of
                                Just players ->
                                    enrichEverything players choices replay |> attentionPlaces |> .pendingCount

                                Nothing ->
                                    -1
                    in
                    ( pending Dict.empty, pending (Dict.fromList [ ( choiceKey 1 0 0 0, 0 ) ]) )
                        |> Expect.equal ( 1, 0 )
            , test "attention places list each undecided choice and problem with its group, so the list and the count agree" <|
                \_ ->
                    let
                        group choicePoints problems =
                            { raw = "", action = Action.UnknownAction "", details = [], moves = [], effects = [], targets = [], choicePoints = choicePoints, problems = problems }

                        point decided =
                            { line = 0, role = 0, player = "A", card = { id = "a", name = "Foo" }, candidates = [], guess = 0, chosen = 0, decided = decided, label = "Which Foo?" }

                        entry section g enriched =
                            { section = section, group = g, enriched = enriched }

                        places =
                            attentionPlaces
                                [ entry 1 0 (group [] [])
                                , entry 1 1 (group [ point False, point False ] [])
                                , entry 1 2 (group [ point True ] [])
                                , entry 2 0 (group [ point False ] [ { line = 0, message = "x" } ])
                                ]
                    in
                    ( ( places.pending, places.pendingCount ), ( places.problems, places.problemCount ) )
                        |> Expect.equal ( ( [ ( 1, 1 ), ( 1, 1 ), ( 2, 0 ) ], 3 ), ( [ ( 2, 0 ) ], 1 ) )
            , test "arrow keys do not move the game history while a modal is open" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n\nTurn # 1 - A's Turn\nA drew a card.\n"

                        ctx =
                            { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty }

                        open popup =
                            Loaded "url" replay 0 0 (Just popup) Dict.empty ctx

                        unchanged popup =
                            update (KeyDown "ArrowRight") (open popup) |> Tuple.first |> Expect.equal (open popup)
                    in
                    Expect.all
                        [ \_ -> unchanged (CardNotFound "x")
                        , \_ -> unchanged (ShowingPile DiscardPile "A" Nothing)
                        , \_ ->
                            update (KeyDown "ArrowLeft") (open (CardNotFound "x")) |> Tuple.first |> Expect.equal (open (CardNotFound "x"))
                        ]
                        ()
            , test "arrow keys still move the game history with no modal open" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n\nTurn # 1 - A's Turn\nA drew a card.\n"

                        ctx =
                            { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty }

                        start =
                            Loaded "url" replay 0 0 Nothing Dict.empty ctx
                    in
                    update (KeyDown "ArrowRight") start
                        |> Tuple.first
                        |> (\m ->
                                case m of
                                    Loaded _ _ i _ _ _ _ ->
                                        i

                                    _ ->
                                        -1
                           )
                        |> Expect.equal 1
            , test "a card stack is energies, then tools, then the Pokémon in evolution order, opening on the Pokémon" <|
                \_ ->
                    let
                        card id name =
                            { id = id, name = name }

                        -- Attached in this order: tool, energy, tool, energy.
                        attached =
                            [ card "t1" "Hero's Cape", card "e1" "Basic Fire Energy", card "t2" "Air Balloon", card "e2" "Basic Water Energy" ]

                        -- Evolved Basic -> Stage 1 -> Stage 2; Instances keeps nearest first.
                        preEvos =
                            [ card "s1" "Stage One", card "b" "Basic" ]
                    in
                    case stackClicked Dict.empty preEvos attached (card "s2" "Stage Two") of
                        StackClicked cards index ->
                            ( List.map (Tuple.first >> .name) cards, index )
                                |> Expect.equal
                                    ( [ "Basic Fire Energy", "Basic Water Energy", "Hero's Cape", "Air Balloon", "Basic", "Stage One", "Stage Two" ]
                                    , 6
                                    )

                        _ ->
                            Expect.fail "expected StackClicked"
            , test "identical attached cards are grouped into one entry with a count" <|
                \_ ->
                    let
                        fire =
                            { id = "e1", name = "Basic Fire Energy" }

                        water =
                            { id = "e2", name = "Basic Water Energy" }
                    in
                    case stackClicked Dict.empty [] [ fire, water, fire, fire ] { id = "p", name = "Pokémon" } of
                        StackClicked cards index ->
                            ( List.map (\( c, n ) -> ( c.name, n )) cards, index )
                                |> Expect.equal
                                    ( [ ( "Basic Fire Energy", 3 ), ( "Basic Water Energy", 1 ), ( "Pokémon", 1 ) ], 2 )

                        _ ->
                            Expect.fail "expected StackClicked"
            , test "a card stack gallery opens at the clicked card and the arrows page through it" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        ctx =
                            { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty }

                        cards =
                            [ ( { id = "a", name = "Pokémon" }, 1 ), ( { id = "b", name = "Energy" }, 3 ), ( { id = "c", name = "Tool" }, 1 ) ]

                        opened =
                            update (StackClicked cards 0) (Loaded "url" replay 0 0 Nothing Dict.empty ctx) |> Tuple.first

                        popupOf m =
                            case m of
                                Loaded _ _ _ _ p _ _ ->
                                    p

                                _ ->
                                    Nothing

                        step key m =
                            update (KeyDown key) m |> Tuple.first
                    in
                    [ popupOf opened
                    , popupOf (step "ArrowRight" opened)
                    , popupOf (step "ArrowLeft" opened)
                    , popupOf (step "ArrowRight" (step "ArrowRight" (step "ArrowRight" opened)))
                    ]
                        |> Expect.equal
                            [ Just (ShowingStack cards 0)
                            , Just (ShowingStack cards 1)
                            , Just (ShowingStack cards 0)
                            , Just (ShowingStack cards 2)
                            ]
            , test "a fetched card image resolves inside the discard modal's card popup" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        ctx =
                            { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty }

                        url =
                            "https://images.pokedata.ovh/en/SSH/1"
                    in
                    update (GotCards [ { id = "swsh1_1", name = "Foo" } ] (Ok (pokemonJson "SSH" "1" "Foo" url))) (Loaded "url" replay 0 0 (Just (ShowingPile DiscardPile "A" (Just (FetchingCard "swsh1_1" "Foo")))) Dict.empty ctx)
                        |> Tuple.first
                        |> Expect.equal
                            (Loaded "url" replay 0 0 (Just (ShowingPile DiscardPile "A" (Just (ShowingCard "swsh1_1" (pokemonCardData "Foo" url))))) (Dict.fromList [ ( "swsh1_1", pokemonCardData "Foo" url ) ]) ctx)
            ]
        , describe "prize cards"
            [ test "a prize taken by the recorder is recorded face up from the following hand lines" <|
                \_ ->
                    finalPrizes
                        [ TopLine "A took 2 Prize cards."
                        , TopLine "(aaa_1) Rosa's Encouragement was added to A's hand."
                        , TopLine "(aaa_2) Munkidori was added to A's hand."
                        ]
                        |> Expect.equal { red = [ Just { id = "aaa_1", name = "Rosa's Encouragement" }, Just { id = "aaa_2", name = "Munkidori" } ], blue = [] }
            , test "prizes taken accumulate across turns" <|
                \_ ->
                    finalPrizes
                        [ TopLine "A took 1 Prize cards."
                        , TopLine "(aaa_1) Boss's Orders was added to A's hand."
                        , TopLine "A took 1 Prize cards."
                        , TopLine "(aaa_2) Pikachu was added to A's hand."
                        ]
                        |> .red
                        |> List.filterMap (Maybe.map .name)
                        |> Expect.equal [ "Boss's Orders", "Pikachu" ]
            , test "the opponent's hidden prize cards are recorded as taken with unknown identity" <|
                \_ ->
                    finalPrizes
                        [ TopLine "B took 2 Prize cards."
                        , TopLine "A card was added to B's hand."
                        , TopLine "A card was added to B's hand."
                        ]
                        |> Expect.equal { red = [], blue = [ Nothing, Nothing ] }
            , test "no prize slots remain before setup lays the prizes out" <|
                \_ ->
                    ( prizesRemaining { red = "A", blue = "B" } emptyPiles "A"
                    , prizesRemaining { red = "A", blue = "B" } emptyPiles "B"
                    )
                        |> Expect.equal ( 0, 0 )
            , test "six prize slots remain once setup places each player's active pokemon" <|
                \_ ->
                    let
                        piles =
                            Enrich.groupSection
                                [ TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "B played (bbb_1) Bar to the Active Spot."
                                ]
                                |> List.foldl (\g p -> pilesStep "A" True p g) emptyPiles
                    in
                    ( prizesRemaining { red = "A", blue = "B" } piles "A"
                    , prizesRemaining { red = "A", blue = "B" } piles "B"
                    )
                        |> Expect.equal ( 6, 6 )
            , test "remaining slots shrink as prizes are taken" <|
                \_ ->
                    let
                        piles =
                            Enrich.groupSection
                                [ TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A took 2 Prize cards."
                                , TopLine "(aaa_2) Pikachu was added to A's hand."
                                , TopLine "(aaa_3) Boss's Orders was added to A's hand."
                                ]
                                |> List.foldl (\g p -> pilesStep "A" True p g) emptyPiles
                    in
                    prizesRemaining { red = "A", blue = "B" } piles "A" |> Expect.equal 4
            , test "prize slots are taken from the bottom row first" <|
                \_ ->
                    -- positions 0..5 are row-major in 2 columns: [0 1] / [2 3] / [4 5]
                    prizeSlots 3 3
                        |> Expect.equal [ SlotUnknown, SlotUnknown, SlotTaken 2, SlotUnknown, SlotTaken 0, SlotTaken 1 ]
            , test "prize slots with nothing taken are all face down" <|
                \_ ->
                    prizeSlots 0 6 |> Expect.equal (List.repeat 6 SlotUnknown)
            , test "prize slots before setup are all empty" <|
                \_ ->
                    prizeSlots 0 0 |> Expect.equal (List.repeat 6 SlotEmpty)
            , test "prize slots after the last prize is taken are all taken" <|
                \_ ->
                    prizeSlots 6 0
                        |> Expect.equal [ SlotTaken 4, SlotTaken 5, SlotTaken 2, SlotTaken 3, SlotTaken 0, SlotTaken 1 ]
            , test "PrizesClicked opens the prize modal for that player" <|
                \_ ->
                    let
                        replay =
                            Replay.parse "Setup\nSome setup.\n"

                        ctx =
                            { flipOpponent = True, debug = False, choices = Dict.empty, language = "en", decklists = Dict.empty }
                    in
                    update (PrizesClicked "A") (Loaded "url" replay 0 0 Nothing Dict.empty ctx)
                        |> Tuple.first
                        |> Expect.equal (Loaded "url" replay 0 0 (Just (ShowingPile PrizePile "A" Nothing)) Dict.empty ctx)
            ]
        , describe "discard sections"
            [ test "discardKind uses the cached category, ignoring the name" <|
                \_ ->
                    let
                        withCategory cat =
                            Dict.fromList [ ( "x_1", { imageUrl = Nothing, attacks = [], abilities = [], category = Just cat, name = Nothing, regulation = Nothing, subtypes = [], rule = Nothing, stats = Nothing, localized = Nothing } ) ]

                        card =
                            { id = "x_1", name = "Energy Recycler" }
                    in
                    ( discardKind (withCategory "Pokemon") card
                    , discardKind (withCategory "Trainer") card
                    , discardKind (withCategory "Energy") card
                    )
                        |> Expect.equal ( 0, 1, 2 )
            , test "discardKind falls back to the name when the card isn't cached" <|
                \_ ->
                    ( discardKind Dict.empty { id = "a_1", name = "Basic Metal Energy" }
                    , discardKind Dict.empty { id = "a_2", name = "Dragapult ex" }
                    )
                        |> Expect.equal ( 2, 0 )
            ]
        , describe "discard pile contents"
            [ test "PlayedTrainer puts the trainer card in that player's discard" <|
                \_ ->
                    finalDiscard [ TopLine "A played (aaa_1) Boss's Orders." ]
                        |> Expect.equal { red = [ { id = "aaa_1", name = "Boss's Orders" } ], blue = [] }
            , test "KnockedOut puts the knocked out pokemon in its owner's discard" <|
                \_ ->
                    finalDiscard
                        [ TopLine "A played (aaa_1) Foo to the Active Spot."
                        , TopLine "B's (bbb_1) Bar used Tackle on A's (aaa_1) Foo for 200 damage."
                        , TopLine "A's (aaa_1) Foo was Knocked Out!"
                        ]
                        |> Expect.equal { red = [ { id = "aaa_1", name = "Foo" } ], blue = [] }
            , test "NCardsDiscardedFrom adds the bullet cards to the pokemon owner's discard" <|
                \_ ->
                    finalDiscard
                        [ TopLine "A played (aaa_1) Foo to the Active Spot."
                        , TopLine "B's (bbb_1) Bar used Tackle on A's (aaa_1) Foo for 200 damage."
                        , TopLine "A's (aaa_1) Foo was Knocked Out!"
                        , DetailLine "2 cards were discarded from A's (aaa_1) Foo."
                        , BulletLine "(mee_8) Basic Metal Energy, (aaa_0) Pre Foo"
                        ]
                        |> .red
                        |> List.map .name
                        |> Expect.equal [ "Foo", "Basic Metal Energy", "Pre Foo" ]
            , test "Discarded with a card list adds the listed cards to that player's discard" <|
                \_ ->
                    finalDiscard
                        [ TopLine "B played (bbb_1) Ultra Ball."
                        , DetailLine "B discarded 2 cards."
                        , BulletLine "(ccc_1) Dunsparce, (ccc_2) Yveltal"
                        ]
                        |> .blue
                        |> List.map .name
                        |> Expect.equal [ "Ultra Ball", "Dunsparce", "Yveltal" ]
            , test "MovedToHand removes the retrieved card from the discard pile" <|
                \_ ->
                    finalDiscard
                        [ TopLine "A played (aaa_1) Boss's Orders."
                        , TopLine "A played (aaa_2) Night Stretcher."
                        , DetailLine "A moved A's (aaa_1) Boss's Orders to their hand."
                        ]
                        |> .red
                        |> List.map .name
                        |> Expect.equal [ "Night Stretcher" ]
            , test "MovedToHand for a card that isn't in the discard (a bounced pokemon) leaves it unchanged" <|
                \_ ->
                    finalDiscard
                        [ TopLine "A played (aaa_2) Night Stretcher."
                        , DetailLine "A moved A's (aaa_5) Meowth ex to their hand."
                        ]
                        |> .red
                        |> List.map .name
                        |> Expect.equal [ "Night Stretcher" ]
            , test "Energy Recycler removes the shuffled cards from the discard pile" <|
                \_ ->
                    finalDiscard
                        [ TopLine "A played (bbb_1) Ultra Ball."
                        , DetailLine "A discarded 2 cards."
                        , BulletLine "(mee_8) Basic Metal Energy, (mee_8) Basic Metal Energy"
                        , TopLine "A played (aaa_9) Energy Recycler."
                        , DetailLine "A shuffled 2 cards into their deck."
                        , BulletLine "(mee_8) Basic Metal Energy, (mee_8) Basic Metal Energy"
                        ]
                        |> .red
                        |> List.map .name
                        |> Expect.equal [ "Ultra Ball", "Energy Recycler" ]
            ]
        , describe "special conditions (regression)"
            [ test "ConditionApplied sets a condition on the Active instance" <|
                \_ ->
                    let
                        ( inst, conds ) =
                            finalConditions
                                [ TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A's (aaa_1) Foo is now Poisoned."
                                ]
                    in
                    firstInstance "A" "aaa_1" inst
                        |> Maybe.map (lookupConditions conds)
                        |> Expect.equal (Just [ "Poisoned" ])
            , test "ConditionRemoved clears a previously applied condition" <|
                \_ ->
                    let
                        ( inst, conds ) =
                            finalConditions
                                [ TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A's (aaa_1) Foo is now Confused."
                                , TopLine "A's (aaa_1) Foo is no longer Confused."
                                ]
                    in
                    firstInstance "A" "aaa_1" inst
                        |> Maybe.map (lookupConditions conds)
                        |> Expect.equal (Just [])
            , test "Retreated clears every condition on the instance leaving the Active Spot" <|
                \_ ->
                    let
                        ( inst, conds ) =
                            finalConditions
                                [ TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A's (aaa_1) Foo is now Confused."
                                , TopLine "A retreated (aaa_1) Foo to the Bench."
                                ]
                    in
                    -- retreated instance moves to the bench head, so firstInstance
                    -- (active-first-then-bench) still surfaces it.
                    firstInstance "A" "aaa_1" inst
                        |> Maybe.map (lookupConditions conds)
                        |> Expect.equal (Just [])
            , test "Same-card Switched clears the instance that was Active, leaving the other instance's (empty) state alone" <|
                \_ ->
                    let
                        ( inst, conds ) =
                            finalConditions
                                [ TopLine "A played (aaa_1) Foo to the Bench."
                                , TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A's (aaa_1) Foo is now Confused."
                                , TopLine "A's (aaa_1) Foo was switched with A's (aaa_1) Foo to become the Active Pokémon."
                                ]

                        -- Instance 1 (the 2nd "played to the Bench" line) was Active and
                        -- Confused, then got swapped to the Bench by the same-card switch.
                        formerlyActiveConditions =
                            lookupConditions conds 1
                    in
                    formerlyActiveConditions |> Expect.equal []
            , test "Switched to a different card clears the Pokémon going out, not the one coming in" <|
                \_ ->
                    let
                        -- Instance 0 (Bar) is benched; instance 1 (Foo) is active and Confused.
                        ( _, conds ) =
                            finalConditions
                                [ TopLine "A played (bbb_1) Bar to the Bench."
                                , TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A's (aaa_1) Foo is now Confused."
                                , TopLine "A's (bbb_1) Bar was switched with A's (aaa_1) Foo to become the Active Pokémon."
                                ]
                    in
                    lookupConditions conds 1 |> Expect.equal []
            , test "KnockedOut clears the KO'd instance's conditions" <|
                \_ ->
                    let
                        ( inst, conds ) =
                            finalConditions
                                [ TopLine "A played (aaa_1) Foo to the Active Spot."
                                , TopLine "A's (aaa_1) Foo is now Poisoned."
                                , TopLine "B's (bbb_1) Bar used Tackle on A's (aaa_1) Foo for 200 damage."
                                , TopLine "A's (aaa_1) Foo was Knocked Out!"
                                ]
                    in
                    lookupConditions conds 0 |> Expect.equal []
            , test "ConditionRemoved inside an Evolved group's detail resolves via the post-evolution card id" <|
                \_ ->
                    let
                        -- Regression: the pokemon's card id changes mid-group (Drakloak ->
                        -- Dragapult). A "no longer Confused" detail for the NEW card id must
                        -- resolve against postInstances, since preInstances only knows the
                        -- pokemon under its OLD (pre-evolution) card id.
                        ( inst, conds ) =
                            finalConditions
                                [ TopLine "A played (aaa_1) Drakloak to the Active Spot."
                                , TopLine "A's (aaa_1) Drakloak is now Confused."
                                , TopLine "A evolved (aaa_1) Drakloak to (bbb_1) Dragapult in the Active Spot."
                                , DetailLine "A's (bbb_1) Dragapult is no longer Confused."
                                ]
                    in
                    firstInstance "A" "bbb_1" inst
                        |> Maybe.map (lookupConditions conds)
                        |> Expect.equal (Just [])
            , test "ConditionApplied on a benched (non-Active) pokemon is a no-op" <|
                \_ ->
                    let
                        ( inst, conds ) =
                            finalConditions
                                [ TopLine "A played (aaa_1) Foo to the Bench."
                                , TopLine "A's (aaa_1) Foo is now Confused."
                                ]
                    in
                    firstInstance "A" "aaa_1" inst
                        |> Maybe.map (lookupConditions conds)
                        |> Expect.equal (Just [])
            ]
        ]



-- HELPERS


{-| Corrections and moves are applied before anything is displayed, so run a
literal group through Enrich as the real pipeline does. -}
enrichedGroup : { red : String, blue : String } -> Action.ActionGroup -> Action.ActionGroup
enrichedGroup players group =
    Enrich.enrichGroup (enrichContext players False Dict.empty { instances = emptyInstances, hand = emptyHand, discard = emptyDiscard, preEvo = Set.empty, attachments = emptyAttachments, stadium = Nothing, deckTop = Dict.empty, damage = Dict.empty, piles = emptyPiles, stadiumCard = Nothing, totals = { red = 60, blue = 60 } }) group


{-| The hand tracker only applies explicit moves, so run a literal group through
Enrich first (as the real pipeline does). -}
handStep : String -> HandState -> Action.ActionGroup -> HandState
handStep red hand group =
    applyGroupToHand red hand (Enrich.enrichGroup (enrichContext { red = red, blue = "B" } False Dict.empty { instances = emptyInstances, hand = hand, discard = emptyDiscard, preEvo = Set.empty, attachments = emptyAttachments, stadium = Nothing, deckTop = Dict.empty, damage = Dict.empty, piles = emptyPiles, stadiumCard = Nothing, totals = { red = 60, blue = 60 } }) group)


pilesStep : String -> Bool -> PileState -> Action.ActionGroup -> PileState
pilesStep red isSetup piles group =
    applyGroupToPiles red piles (Enrich.enrichGroup (enrichContext { red = red, blue = "B" } isSetup Dict.empty { instances = emptyInstances, hand = emptyHand, discard = emptyDiscard, preEvo = Set.empty, attachments = emptyAttachments, stadium = Nothing, deckTop = Dict.empty, damage = Dict.empty, piles = emptyPiles, stadiumCard = Nothing, totals = { red = 60, blue = 60 } }) group)


{-| Run a flat list of replay lines (as one section's worth of groups) through
the same instance-tracking + attachment pipeline the app uses, returning the
final InstanceState and AttachmentState. Mirrors Main's private
collectAndCorrectGroups/computeAttachments using only exposed functions.
-}
finalAttachments : List Replay.ReplayLine -> ( InstanceState, AttachmentState )
finalAttachments lines =
    let
        players =
            { red = "A", blue = "B" }
    in
    Enrich.groupSection lines
        |> List.foldl
            (\group ( instState, atts ) ->
                let
                    corrected =
                        Enrich.enrichGroup (enrichContext players False Dict.empty { instances = instState, hand = emptyHand, discard = emptyDiscard, preEvo = Set.empty, attachments = atts, stadium = Nothing, deckTop = Dict.empty, damage = Dict.empty, piles = emptyPiles, stadiumCard = Nothing, totals = { red = 60, blue = 60 } }) group

                    newInstState =
                        applyGroupToInstances corrected instState
                in
                ( newInstState, applyGroupToAttachments corrected atts )
            )
            ( emptyInstances, emptyAttachments )


finalPrizes : List Replay.ReplayLine -> PrizeCards
finalPrizes lines =
    Enrich.groupSection lines
        |> List.foldl (\group st -> applyGroupToPrizeCards "A" st group) emptyPrizeCards


{-| Run replay lines through the same correction + group pipeline the app uses
and return the resulting discard pile contents. -}
finalDiscard : List Replay.ReplayLine -> DiscardState
finalDiscard lines =
    let
        players =
            { red = "A", blue = "B" }
    in
    Enrich.groupSection lines
        |> List.foldl
            (\group ( instState, hand, discard ) ->
                let
                    enriched =
                        Enrich.enrichGroup (enrichContext players False Dict.empty { instances = instState, hand = hand, discard = discard, preEvo = Set.empty, attachments = emptyAttachments, stadium = Nothing, deckTop = Dict.empty, damage = Dict.empty, piles = emptyPiles, stadiumCard = Nothing, totals = { red = 60, blue = 60 } }) group
                in
                ( applyGroupToInstances enriched instState
                , applyGroupToHand players.red hand enriched
                , applyGroupToDiscard players.red discard enriched
                )
            )
            ( emptyInstances, emptyHand, emptyDiscard )
        |> (\( _, _, discard ) -> discard)


{-| Same pipeline as finalAttachments, but for special-condition tracking. -}
finalConditions : List Replay.ReplayLine -> ( InstanceState, ConditionState )
finalConditions lines =
    let
        players =
            { red = "A", blue = "B" }
    in
    Enrich.groupSection lines
        |> List.foldl
            (\group ( instState, conds ) ->
                let
                    corrected =
                        Enrich.enrichGroup (enrichContext players False Dict.empty { instances = instState, hand = emptyHand, discard = emptyDiscard, preEvo = Set.empty, attachments = emptyAttachments, stadium = Nothing, deckTop = Dict.empty, damage = Dict.empty, piles = emptyPiles, stadiumCard = Nothing, totals = { red = 60, blue = 60 } }) group

                    newInstState =
                        applyGroupToInstances corrected instState
                in
                ( newInstState, applyGroupToConditions corrected conds )
            )
            ( emptyInstances, emptyConditions )


sectionKind : Replay.Section -> String
sectionKind section =
    case section of
        SetupSection _ ->
            "setup"

        TurnSection _ _ ->
            "turn"

        CheckupSection _ ->
            "checkup"

        ResultSection _ ->
            "result"


firstTurn : Replay.Replay -> Maybe Replay.Turn
firstTurn replay =
    replay.sections
        |> List.filterMap
            (\s ->
                case s of
                    TurnSection turn _ ->
                        Just turn

                    _ ->
                        Nothing
            )
        |> List.head


firstTurnLines : Replay.Replay -> List Replay.ReplayLine
firstTurnLines replay =
    replay.sections
        |> List.filterMap
            (\s ->
                case s of
                    TurnSection _ lines ->
                        Just lines

                    _ ->
                        Nothing
            )
        |> List.head
        |> Maybe.withDefault []


setupWith : { redFirst : Bool } -> String
setupWith { redFirst } =
    let
        revealedDraw player =
            [ player ++ " drew 7 cards for the opening hand."
            , "- 7 drawn cards."
            , "   • Card1, Card2"
            ]

        hiddenDraw player =
            [ player ++ " drew 7 cards for the opening hand."
            , "- 7 drawn cards."
            ]

        draws =
            if redFirst then
                revealedDraw "A" ++ hiddenDraw "B"

            else
                hiddenDraw "B" ++ revealedDraw "A"
    in
    String.join "\n" ([ "Setup" ] ++ draws)


multiSectionInput : String
multiSectionInput =
    String.join "\n"
        [ "Setup"
        , "Some setup line."
        , ""
        , "Turn # 1 - A's Turn"
        , "A drew a card."
        , ""
        , "Pokémon Checkup"
        , "1 damage counter placed."
        , ""
        ]
