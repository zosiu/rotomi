module DocsTest exposing (suite)

import Docs
import Expect
import Test exposing (Test, describe, test)


sample : String
sample =
    "Intro text\n\n## Deck and setup\n60 cards.\n\n## Special conditions\nPoisoned: damage.\n\n## Winning the game\nPrizes or sudden-death."


suite : Test
suite =
    describe "Docs"
        [ test "rules are split by their headings, the intro first" <|
            \_ ->
                Docs.sections sample
                    |> List.map .title
                    |> Expect.equal [ "Introduction", "Deck and setup", "Special conditions", "Winning the game" ]
        , test "a section is found by part of its title, in any case" <|
            \_ ->
                let
                    result =
                        Docs.rules sample (Just "special COND")
                in
                Expect.all
                    [ \r -> Expect.equal True r.found
                    , \r -> Expect.equal True (String.contains "Poisoned" r.text)
                    , \r -> Expect.equal False (String.contains "sudden-death" r.text)
                    ]
                    result
        , test "an unknown section is reported with the valid titles" <|
            \_ ->
                let
                    result =
                        Docs.rules sample (Just "nonsense")
                in
                Expect.equal ( False, True ) ( result.found, List.member "Deck and setup" result.titles )
        , test "no section returns the whole document" <|
            \_ ->
                Expect.equal sample (Docs.rules sample Nothing).text
        ]
