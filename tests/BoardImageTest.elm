module BoardImageTest exposing (suite)

import BoardImage exposing (Board, Pokemon, Side)
import Dict
import Expect
import Test exposing (Test, describe, test)


card : String -> String -> BoardImage.Card
card id name =
    { id = id, name = name }


pikachu : Pokemon
pikachu =
    { card = card "sv1_1" "Pikachu ex"
    , evolvedFrom = [ card "sv1_0" "Pichu" ]
    , attached = [ card "sve_4" "Basic Lightning Energy", card "x_1" "Heavy Tool" ]
    , damage = 120
    , conditions = [ "Asleep" ]
    }


emptySide : String -> Side
emptySide name =
    { player = name
    , active = Nothing
    , bench = []
    , handKnown = []
    , handHidden = 0
    , deck = 0
    , discardCount = 0
    , prizes = 0
    }


opponentSide : Side
opponentSide =
    let
        base =
            emptySide "them"
    in
    { base | handHidden = 5, prizes = 4, deck = 30 }


board : Board
board =
    { title = "Turn 3 — me  ·  step 3.2"
    , subtitle = "me played (sv1_173) Boss's Orders & more."
    , opponent = opponentSide
    , recorder =
        { player = "me"
        , active = Just pikachu
        , bench = [ { pikachu | card = card "sv1_2" "Raichu <ex>", damage = 0, conditions = [] } ]
        , handKnown = [ card "sv1_173" "Boss's Orders" ]
        , handHidden = 0
        , deck = 25
        , discardCount = 3
        , prizes = 6
        }
    , stadium = Just { player = "them", cards = [ card "sv2_1" "Artazon" ] }
    }


render : String
render =
    BoardImage.render Dict.empty board


suite : Test
suite =
    describe "BoardImage"
        [ test "it is one SVG document of the stated size" <|
            \_ ->
                Expect.all
                    [ String.startsWith "<svg " >> Expect.equal True
                    , String.endsWith "</svg>" >> Expect.equal True
                    , String.contains "viewBox=\"0 0 1280 1100\"" >> Expect.equal True
                    ]
                    render
        , test "names, players and the stadium are drawn" <|
            \_ ->
                List.map (\needle -> String.contains needle render) [ "Pikachu ex", ">me<", ">them<", "Artazon", "played by them", "Boss's Orders" ]
                    |> Expect.equal [ True, True, True, True, True, True ]
        , test "text is escaped, so a name cannot break the markup" <|
            \_ ->
                Expect.all
                    [ String.contains "Raichu &lt;ex&gt;" >> Expect.equal True
                    , String.contains "Raichu <ex>" >> Expect.equal False
                    , String.contains "&amp; more" >> Expect.equal True
                    ]
                    render
        , test "card ids are taken out of the subtitle" <|
            \_ ->
                Expect.all
                    [ String.contains "(sv1_173)" >> Expect.equal False
                    , String.contains "me played Boss" >> Expect.equal True
                    ]
                    render
        , test "damage is shown as a counter, with no HP" <|
            \_ ->
                Expect.all
                    [ String.contains ">120<" >> Expect.equal True
                    , String.contains "HP" >> Expect.equal False
                    ]
                    render
        , test "a condition token and the evolution stack are shown" <|
            \_ ->
                Expect.all
                    [ String.contains ">zZ<" >> Expect.equal True
                    , String.contains "← Pichu" >> Expect.equal True
                    ]
                    render
        , test "a basic Energy is a coloured disc, a Tool a tile with its initials" <|
            \_ ->
                Expect.all
                    [ String.contains "#f6d12e" >> Expect.equal True
                    , String.contains ">HT<" >> Expect.equal True
                    ]
                    render
        , test "a card with a picture uses it, one without is a name tile" <|
            \_ ->
                let
                    withArt =
                        BoardImage.render (Dict.fromList [ ( "sv1_1", "data:image/png;base64,AAAA" ) ]) board
                in
                Expect.all
                    [ String.contains "<image href=\"data:image/png;base64,AAAA\"" >> Expect.equal True
                    , \_ -> Expect.equal False (String.contains "<image" render)
                    ]
                    withArt
        , test "copies of a card in hand are one card with a count" <|
            \_ ->
                let
                    side =
                        emptySide "me"

                    crowded =
                        BoardImage.render Dict.empty
                            { board
                                | recorder =
                                    { side
                                        | handKnown = [ card "a" "Ultra Ball", card "b" "Iono", card "a" "Ultra Ball", card "a" "Ultra Ball" ]
                                    }
                            }
                in
                Expect.all
                    [ String.contains ">×3<" >> Expect.equal True
                    , \r -> List.length (String.indexes ">Ultra Ball<" r) |> Expect.equal 1
                    ]
                    crowded
        , test "hidden hand cards are one back with a count" <|
            \_ ->
                String.contains ">×5<" render |> Expect.equal True
        , test "prizes, deck and discard are one stack each with a number" <|
            \_ ->
                Expect.all
                    [ String.contains ">Prizes<" >> Expect.equal True
                    , String.contains ">Deck<" >> Expect.equal True
                    , String.contains ">Discard<" >> Expect.equal True
                    , String.contains ">30<" >> Expect.equal True
                    ]
                    render
        , test "a long bench draws every Pokémon and no placeholders" <|
            \_ ->
                let
                    side =
                        emptySide "me"

                    many =
                        BoardImage.render (Dict.fromList [ ( "sv1_1", "x.png" ) ])
                            { board | recorder = { side | bench = List.repeat 8 pikachu } }
                in
                Expect.all
                    [ \r -> List.length (String.indexes ">Pikachu ex<" r) |> Expect.equal 8
                    , \r -> List.length (String.indexes "<image " r) |> Expect.equal 8
                    ]
                    many
        , test "the hand count counts known and hidden cards" <|
            \_ ->
                Expect.all
                    [ String.contains ">Hand 5 (hidden)<" >> Expect.equal True
                    , String.contains ">Hand 1<" >> Expect.equal True
                    ]
                    render
        , test "both halves of a Legendary Stadium are drawn" <|
            \_ ->
                let
                    halves =
                        BoardImage.render (Dict.fromList [ ( "me6_98", "a.png" ), ( "me6_99", "b.png" ) ])
                            { board | stadium = Just { player = "me", cards = [ card "me6_98" "Legendary Trench", card "me6_99" "Legendary Trench" ] } }
                in
                Expect.all
                    [ String.contains "href=\"a.png\"" >> Expect.equal True
                    , String.contains "href=\"b.png\"" >> Expect.equal True
                    ]
                    halves
        , test "an empty board still renders" <|
            \_ ->
                BoardImage.render Dict.empty { board | opponent = emptySide "a", recorder = emptySide "b", stadium = Nothing }
                    |> String.contains "none in play"
                    |> Expect.equal True
        ]
