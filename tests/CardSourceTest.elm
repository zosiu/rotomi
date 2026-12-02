module CardSourceTest exposing (suite)

import CardSource
import Expect
import Test exposing (Test, describe, test)


card : String -> String -> { id : String, name : String }
card id name =
    { id = id, name = name }


suite : Test
suite =
    describe "CardSource"
        [ describe "smallPictureUrl"
            [ test "a real set code is turned into the server's own set id" <|
                \_ ->
                    CardSource.smallPictureUrl "https://images.pokedata.ovh/en/PRE/4"
                        |> Expect.equal (Just "https://images.pokedata.ovh/en/sv8pt5/4.webp")
            , test "an id the server already uses is kept" <|
                \_ ->
                    CardSource.smallPictureUrl "https://images.pokedata.ovh/en/svalt/221"
                        |> Expect.equal (Just "https://images.pokedata.ovh/en/svalt/221.webp")
            , test "basic energy pictures" <|
                \_ ->
                    CardSource.smallPictureUrl "https://images.pokedata.ovh/en/SVE/1"
                        |> Expect.equal (Just "https://images.pokedata.ovh/en/sve/1.webp")
            , test "other languages keep their language folder" <|
                \_ ->
                    CardSource.smallPictureUrl "https://images.pokedata.ovh/de/PRE/4"
                        |> Expect.equal (Just "https://images.pokedata.ovh/de/sv8pt5/4.webp")
            , test "a language the server does not have stays as it is" <|
                \_ ->
                    CardSource.smallPictureUrl "https://images.pokedata.ovh/xx/PRE/4"
                        |> Expect.equal Nothing
            , test "an unknown set or another host stays as it is" <|
                \_ ->
                    ( CardSource.smallPictureUrl "https://images.pokedata.ovh/en/ZZZ/4", CardSource.smallPictureUrl "https://example.com/a.png" )
                        |> Expect.equal ( Nothing, Nothing )
            ]
        , describe "lookupFor"
            [ test "an ordinary log id is asked for by its real set code and number, the special-print suffix dropped" <|
                \_ ->
                    CardSource.lookupFor (card "sv8-5_71_sph" "Dreepy")
                        |> Expect.equal (Just { key = "pre|71", line = "1 X PRE 71" })
            , test "a set whose log id the image server knows is still asked for by its real code" <|
                \_ ->
                    CardSource.lookupFor (card "sv9_146" "Brock's Scouting")
                        |> Expect.equal (Just { key = "jtg|146", line = "1 X JTG 146" })
            , test "an alternate id is translated before it is asked for" <|
                \_ ->
                    CardSource.lookupFor (card "svalt_113" "Basic Fire Energy")
                        |> Expect.equal (Just { key = "sve|2", line = "1 X SVE 2" })
            , test "an alternate print of a promo is translated to the promo set" <|
                \_ ->
                    CardSource.lookupFor (card "mealt_1" "Alakazam")
                        |> Expect.equal (Just { key = "mep|9", line = "1 X MEP 9" })
            , test "the Unbroken Bonds alternate Pokégear 3.0 is asked for as the Unbroken Bonds card" <|
                \_ ->
                    CardSource.lookupFor (card "smalt_154" "Pokégear 3.0")
                        |> Expect.equal (Just { key = "unb|182", line = "1 X UNB 182" })
            , test "an id with no number can't be looked up" <|
                \_ ->
                    CardSource.lookupFor (card "Dreepy" "Dreepy")
                        |> Expect.equal Nothing
            ]
        , describe "fallback lookups"
            [ test "a basic energy is asked for by its type" <|
                \_ ->
                    CardSource.energyLookup (card "ec_28_ph" "Basic Fire Energy")
                        |> Expect.equal (Just { key = "sve|2", line = "1 X SVE 2" })
            , test "a special energy has no type shortcut" <|
                \_ ->
                    CardSource.energyLookup (card "me3_88" "Telepathic Psychic Energy")
                        |> Expect.equal Nothing
            , test "by name alone, as the last resort" <|
                \_ ->
                    CardSource.nameLookup (card "swshalt_127" "Boss's Orders")
                        |> Expect.equal { key = "name|boss's orders", line = "1 Boss's Orders" }
            ]
        , describe "exactImageFor"
            [ test "an alternate print has the picture the image server keeps under its own id" <|
                \_ ->
                    CardSource.exactImageFor (card "smalt_154" "Pokégear 3.0")
                        |> Expect.equal (Just "https://images.pokedata.ovh/en/smalt/154")
            , test "the special-print suffix is dropped" <|
                \_ ->
                    CardSource.exactImageFor (card "ec_28_ph" "Basic Fire Energy")
                        |> Expect.equal (Just "https://images.pokedata.ovh/en/ec/28")
            , test "an ordinary print has none (its picture comes with the card data)" <|
                \_ ->
                    CardSource.exactImageFor (card "sv8-5_4" "Budew")
                        |> Expect.equal Nothing
            ]
        , describe "inLanguage"
            [ test "the language is the first part of the path" <|
                \_ ->
                    CardSource.inLanguage "fr" "https://images.pokedata.ovh/en/svalt/221"
                        |> Expect.equal "https://images.pokedata.ovh/fr/svalt/221"
            , test "an address of another shape stays as it is" <|
                \_ ->
                    CardSource.inLanguage "fr" "https://example.com/a.png"
                        |> Expect.equal "https://example.com/a.png"
            ]
        , describe "requestBody"
            [ test "is a form body with the lines percent-encoded" <|
                \_ ->
                    CardSource.requestBody "en" [ "1 X sv8-5 71", "1 X sve 2" ]
                        |> Expect.equal "decklist=1%20X%20sv8-5%2071%0A1%20X%20sve%202&lang=en"
            ]
        , describe "decodeResponse"
            [ test "reads each group's category, the regulation mark, the rule text and the lines it could not place" <|
                \_ ->
                    CardSource.decodeResponse
                        "{\"cards\":{\"Trainer\":[{\"id\":\"sv6_150\",\"name\":\"Handheld Fan\",\"set\":\"SV6\",\"#\":\"150\",\"image\":\"https://images.pokedata.ovh/en/SV6/150\",\"regulation\":\"H\",\"subtypes\":[\"Tool\"],\"rule\":\"Move <i>an</i> Energy.\"}],\"error\":[\"SVALT_1\"]}}"
                        |> Expect.equal
                            (Just
                                { cards =
                                    [ { key = "sv6|150"
                                      , category = "trainer"
                                      , name = "Handheld Fan"
                                      , image = "https://images.pokedata.ovh/en/SV6/150"
                                      , regulation = Just "H"
                                      , subtypes = [ "Tool" ]
                                      , rule = Just "Move an Energy."
                                      , hp = Nothing
                                      , types = []
                                      , weakness = Nothing
                                      , resistance = Nothing
                                      , retreatCost = []
                                      , evolvesFrom = Nothing
                                      , attacks = []
                                      , abilities = []
                                      }
                                    ]
                                , errors = [ "SVALT_1" ]
                                }
                            )
            , test "the energy types in a name become words" <|
                \_ ->
                    CardSource.decodeResponse
                        "{\"cards\":{\"Energy\":[{\"id\":\"svalt_113\",\"name\":\"Basic {R} Energy\",\"set\":\"SVE\",\"#\":\"2\",\"image\":\"i\",\"subtypes\":[\"Basic Energy\"]}]}}"
                        |> Maybe.map (.cards >> List.map .name)
                        |> Expect.equal (Just [ "Basic Fire Energy" ])
            , test "an empty request answers with an empty list of cards" <|
                \_ ->
                    CardSource.decodeResponse "{\"cards\":[]}"
                        |> Expect.equal (Just { cards = [], errors = [] })
            , test "damage can be text like 50x" <|
                \_ ->
                    CardSource.decodeResponse
                        "{\"cards\":{\"Pokémon\":[{\"id\":\"a\",\"name\":\"A\",\"set\":\"S\",\"#\":\"1\",\"image\":\"i\",\"attacks\":[{\"name\":\"Hit\",\"text\":\"\",\"cost\":[\"Fire\"],\"damage\":\"50x\"}]}]}}"
                        |> Maybe.map (.cards >> List.concatMap .attacks >> List.map .damage)
                        |> Expect.equal (Just [ "50x" ])
            , test "not JSON at all is no answer" <|
                \_ ->
                    CardSource.decodeResponse "<html>"
                        |> Expect.equal Nothing
            ]
        , describe "energy icons"
            [ test "a type name or letter has its icon" <|
                \_ ->
                    ( CardSource.energyIconUrl "Fire", CardSource.energyIconUrl "L", CardSource.energyIconUrl "Colorless" )
                        |> Expect.equal
                            ( Just "https://images.pokedata.ovh/energies/R.png"
                            , Just "https://images.pokedata.ovh/energies/L.png"
                            , Just "https://images.pokedata.ovh/energies/C.png"
                            )
            , test "the API calls Darkness just Dark in costs, types and weaknesses" <|
                \_ ->
                    CardSource.energyIconUrl "Dark"
                        |> Expect.equal (Just "https://images.pokedata.ovh/energies/D.png")
            , test "an unknown type has none" <|
                \_ ->
                    CardSource.energyIconUrl "Banana"
                        |> Expect.equal Nothing
            , test "a basic Energy card has its type's icon, a special one has none" <|
                \_ ->
                    ( CardSource.energyIconOfName "Basic Psychic Energy", CardSource.energyIconOfName "Telepathic Psychic Energy" )
                        |> Expect.equal ( Just "https://images.pokedata.ovh/energies/P.png", Nothing )
            ]
        , describe "Energy types written as words"
            [ test "'fire Energy' in a description becomes the type's token, so it shows as an icon" <|
                \_ ->
                    CardSource.cleanText "50 damage for each fire Energy and each Lightning Energy; Basic metal Energy; darkness Energy; Special Energy"
                        |> Expect.equal "50 damage for each {R} Energy and each {L} Energy; Basic {M} Energy; {D} Energy; Special Energy"
            ]
        , describe "cleanText"
            [ test "keeps the Energy tokens for icons but removes markup and placeholders" <|
                \_ ->
                    CardSource.cleanText "Pokémon {ex} and v_atk <i>(rules)</i> take {R}{R} damage"
                        |> Expect.equal "Pokémon ex and V (rules) take {R}{R} damage"
            ]
        , describe "sanitiseText"
            [ test "removes markup and placeholders" <|
                \_ ->
                    CardSource.sanitiseText "Pokémon {ex} and v_atk <i>(rules)</i> {ACE SPEC} {G}"
                        |> Expect.equal "Pokémon ex and V (rules) ACE SPEC Grass"
            ]
        ]
