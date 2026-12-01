module ReplayTest exposing (suite)

import Expect
import Replay exposing (Section(..))
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Replay.parse"
        [ test "curly apostrophes are normalized so Pokémon references parse" <|
            \_ ->
                Replay.parse "zosiu won the coin toss.\n\nTurn # 1 - zosiu\u{2019}s Turn\nA\u{2019}s (aaa_1) Foo used Tackle on zosiu\u{2019}s (bbb_1) Bar for 10 damage."
                    |> Debug.toString
                    |> String.contains "\u{2019}"
                    |> Expect.equal False
        , test "a card list whose bullet arrived as replacement characters is still a bullet line" <|
            \_ ->
                Replay.parse "Setup\nA played (aaa_1) Foo to the Bench.\n- 2 cards were discarded from A's (aaa_1) Foo.\n   \u{FFFD}\u{FFFD}\u{FFFD} (bbb_1) Bar, (bbb_2) Baz"
                    |> Debug.toString
                    |> String.contains "BulletLine \"(bbb_1) Bar, (bbb_2) Baz\""
                    |> Expect.equal True
        , test "an unfilled turn header takes the player who acts in it, then alternates" <|
            \_ ->
                let
                    log =
                        String.join "\n"
                            [ "Setup"
                            , "Mom3nt chose tails for the opening coin flip."
                            , "zosiu won the coin toss."
                            , "zosiu decided to go second."
                            , "Mom3nt drew 7 cards for the opening hand."
                            , "- 7 drawn cards."
                            , "zosiu drew 7 cards for the opening hand."
                            , "- 7 drawn cards."
                            , "   \u{2022} (aaa_1) Foo, (aaa_2) Bar"
                            , ""
                            , "[playerName]'s Turn"
                            , "Mom3nt drew a card."
                            , ""
                            , "[playerName]'s Turn"
                            , "zosiu drew a card."
                            , ""
                            , "[playerName]'s Turn"
                            , "Nothing identifies the actor here."
                            ]
                in
                Replay.parse log
                    |> .sections
                    |> List.filterMap
                        (\section ->
                            case section of
                                TurnSection turn _ ->
                                    Just turn.player

                                _ ->
                                    Nothing
                        )
                    |> Expect.equal [ "Mom3nt", "zosiu", "Mom3nt" ]
        ]
