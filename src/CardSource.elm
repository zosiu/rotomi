module CardSource exposing
    ( ApiCard
    , ApiMatchup
    , ApiMove
    , Lookup
    , cleanText
    , decodeResponse
    , energyIconUrl
    , energyIconOfName
    , energyLookup
    , energyTypeNumber
    , exactImageFor
    , lookupFor
    , nameKey
    , nameLookup
    , inLanguage
    , languages
    , requestBody
    , smallPictureUrl
    , sanitiseName
    , sanitiseText
    )

{-| The card data source (pokedata.ovh): which lines to ask it for, and how to read
what it answers.

One POST carries a whole decklist, one line per card: `1 <name> <set> <number>`.
When the set and number are known the name is ignored, and ordinary log set ids
(sv8-5, me2-5, mebsp, ...) are accepted as the set, but the image server only
knows the real set codes (PRE, SFA, ...), so `CardIdAliases` translates the set
code too. PTCG Live's alternate ids (svalt_113, mealt_1) are not accepted at all;
`CardIdAliases` translates those first.

-}

import Action
import CardIdAliases
import Dict
import Json.Decode as Decode exposing (Decoder)
import Url


{-| What to ask for and how to recognise the answer: `key` is the lower-cased
`set|number` (or `name|<name>`) the answer will carry. -}
type alias Lookup =
    { key : String
    , line : String
    }


type alias ApiMove =
    { name : String
    , text : String
    , cost : List String
    , damage : String
    }


{-| A weakness or resistance: the type and what it does ("x2", "-30"). -}
type alias ApiMatchup =
    { energy : String
    , value : String
    }


{-| A card as the API describes it. `category` is "pokemon", "trainer" or "energy"
(the group it came in); `key` is `set|number`, lower-cased. -}
type alias ApiCard =
    { key : String
    , category : String
    , name : String
    , image : String
    , regulation : Maybe String
    , subtypes : List String
    , rule : Maybe String
    , attacks : List ApiMove
    , abilities : List ApiMove
    , hp : Maybe String
    , types : List String
    , weakness : Maybe ApiMatchup
    , resistance : Maybe ApiMatchup
    , retreatCost : List String
    , evolvesFrom : Maybe String
    }



-- WHAT TO ASK FOR


{-| The log id `sv8-5_71_sph` is set `sv8-5`, number `71` (the suffix only says it
is a special print of the same card). -}
splitId : String -> Maybe ( String, String )
splitId id =
    case String.split "_" id of
        setCode :: number :: _ ->
            if String.isEmpty setCode || String.isEmpty number then
                Nothing

            else
                Just ( setCode, number )

        _ ->
            Nothing


{-| The line for a card, given only its log id. An id with an alias entry is
translated first, so an id the API cannot know is never sent. -}
lookupFor : Action.CardRef -> Maybe Lookup
lookupFor card =
    splitId card.id
        |> Maybe.map
            (\( setCode, number ) ->
                let
                    ( logSet, num ) =
                        CardIdAliases.alias setCode number
                            |> Maybe.withDefault ( setCode, number )

                    -- The real set code: the API accepts a log set id, but then
                    -- hands back a picture address the image server can't serve.
                    set =
                        CardIdAliases.setCodeFor logSet
                in
                { key = String.toLower set ++ "|" ++ num
                , line = "1 X " ++ set ++ " " ++ num
                }
            )


{-| PTCG Live's alternate prints (svalt_113, smalt_154, ec_28, ...) the card API
cannot describe by their own id, but the image server serves under that id: the
exact print the player used, which no substitute card has. -}
exactImageFor : Action.CardRef -> Maybe String
exactImageFor card =
    splitId card.id
        |> Maybe.andThen
            (\( setCode, number ) ->
                if List.member setCode exactImageSets then
                    Just ("https://images.pokedata.ovh/en/" ++ setCode ++ "/" ++ number)

                else
                    Nothing
            )


exactImageSets : List String
exactImageSets =
    [ "svalt", "smalt", "swshalt", "mealt", "bwalt", "xyalt", "ec", "swsh12a" ]


{-| A basic Energy the API did not know by id: ask for the Energy of its type
(SVE 1 to 8 are the eight basics) instead. -}
energyLookup : Action.CardRef -> Maybe Lookup
energyLookup card =
    energyTypeNumber card.name
        |> Maybe.map
            (\n ->
                { key = "sve|" ++ String.fromInt n
                , line = "1 X SVE " ++ String.fromInt n
                }
            )


{-| Last resort: ask by name alone. The API answers with some printing of the
card: the same rules text, possibly different art. -}
nameLookup : Action.CardRef -> Lookup
nameLookup card =
    { key = "name|" ++ String.toLower card.name
    , line = "1 " ++ card.name
    }


{-| Names compared without case, spaces or punctuation: the API answers a
name-only request for "Latias ex" with "Latias-EX" when it picks the old card. -}
nameKey : String -> String
nameKey name =
    name
        |> String.toLower
        |> String.filter Char.isAlphaNum


{-| Which of the eight basic Energies a name is (number in SVE), "Basic" optional. -}
energyTypeNumber : String -> Maybe Int
energyTypeNumber name =
    case String.replace "Basic " "" name of
        "Grass Energy" ->
            Just 1

        "Fire Energy" ->
            Just 2

        "Water Energy" ->
            Just 3

        "Lightning Energy" ->
            Just 4

        "Psychic Energy" ->
            Just 5

        "Fighting Energy" ->
            Just 6

        "Darkness Energy" ->
            Just 7

        "Metal Energy" ->
            Just 8

        _ ->
            Nothing


{-| The languages the card server has (its image folders: images.pokedata.ovh/de/…),
as code and the name in that language. -}
languages : List ( String, String )
languages =
    [ ( "de", "Deutsch" )
    , ( "en", "English" )
    , ( "es", "Español" )
    , ( "fr", "Français" )
    , ( "it", "Italiano" )
    , ( "ptbr", "Português" )
    ]


{-| A card picture address in another language: the language is its first path
part (`/en/PRE/4` is `/de/PRE/4`). -}
inLanguage : String -> String -> String
inLanguage lang url =
    case String.split "/" url of
        [ "https:", "", host, _, set, number ] ->
            String.join "/" [ "https:", "", host, lang, set, number ]

        _ ->
            url


{-| The form body for a list of lines, with the cards in that language. -}
requestBody : String -> List String -> String
requestBody lang lines =
    "decklist=" ++ Url.percentEncode (String.join "\n" lines) ++ "&lang=" ++ lang



-- READING THE ANSWER


{-| The cards in an answer and the lines it could not place ("SVALT_113"). An
empty request answers with `"cards": []`, which counts as nothing. -}
decodeResponse : String -> Maybe { cards : List ApiCard, errors : List String }
decodeResponse body =
    Decode.decodeString
        (Decode.oneOf
            [ Decode.field "cards"
                (Decode.map4
                    (\pokemon trainer energy errors ->
                        { cards = pokemon ++ trainer ++ energy, errors = errors }
                    )
                    (group "Pokémon" "pokemon")
                    (group "Trainer" "trainer")
                    (group "Energy" "energy")
                    (Decode.oneOf [ Decode.field "error" (Decode.list Decode.string), Decode.succeed [] ])
                )
            , Decode.succeed { cards = [], errors = [] }
            ]
        )
        body
        |> Result.toMaybe


group : String -> String -> Decoder (List ApiCard)
group key category =
    Decode.oneOf
        [ Decode.field key (Decode.list (cardDecoder category))
        , Decode.succeed []
        ]


cardDecoder : String -> Decoder ApiCard
cardDecoder category =
    let
        listOf field decoder =
            Decode.oneOf [ Decode.field field (Decode.list decoder), Decode.succeed [] ]

        matchup field =
            Decode.maybe
                (Decode.field field
                    (Decode.map2 ApiMatchup
                        (Decode.field "type" Decode.string)
                        (Decode.field "value" Decode.string)
                    )
                )
    in
    Decode.succeed
        (\set number name image regulation subtypes rarity rule attacks abilities hp types weakness resistance retreat evolves ->
            { key = String.toLower set ++ "|" ++ number
            , category = category
            , name = sanitiseName name
            , image = image
            , regulation = regulation
            , -- The ACE SPEC rule (one per deck) is a rarity in the data, and on
              -- some cards also a subtype already.
              subtypes =
                if rarity == Just "Ace" && not (List.member "ACE SPEC" subtypes) then
                    subtypes ++ [ "ACE SPEC" ]

                else
                    subtypes
            , rule = Maybe.map cleanText rule
            , attacks = attacks
            , abilities = abilities
            , hp = hp
            , types = types
            , weakness = weakness
            , resistance = resistance
            , retreatCost = retreat
            , evolvesFrom = evolves
            }
        )
        |> andMap (Decode.field "set" Decode.string)
        |> andMap (Decode.field "#" Decode.string)
        |> andMap (Decode.field "name" Decode.string)
        |> andMap (Decode.field "image" Decode.string)
        |> andMap (Decode.maybe (Decode.field "regulation" Decode.string))
        |> andMap (listOf "subtypes" Decode.string)
        |> andMap (Decode.maybe (Decode.field "rarity" Decode.string))
        |> andMap (Decode.maybe (Decode.field "rule" Decode.string))
        |> andMap (listOf "attacks" moveDecoder)
        |> andMap (listOf "abilities" moveDecoder)
        |> andMap (Decode.maybe (Decode.field "HP" Decode.string))
        |> andMap (listOf "types" Decode.string)
        |> andMap (matchup "weakness")
        |> andMap (matchup "resistance")
        |> andMap (listOf "retreatCost" Decode.string)
        |> andMap (Decode.maybe (Decode.field "Evolves From" Decode.string))


andMap : Decoder a -> Decoder (a -> b) -> Decoder b
andMap =
    Decode.map2 (|>)


moveDecoder : Decoder ApiMove
moveDecoder =
    Decode.map4
        (\name text cost damage ->
            { name = name
            , text = cleanText text
            , cost = cost
            , damage = damage
            }
        )
        (Decode.field "name" Decode.string)
        (Decode.oneOf [ Decode.field "text" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.field "cost" (Decode.list Decode.string), Decode.succeed [] ])
        (Decode.oneOf
            [ Decode.field "damage" Decode.string
            , Decode.field "damage" Decode.int |> Decode.map String.fromInt
            , Decode.succeed ""
            ]
        )



-- ENERGY ICONS


{-| The little icon of an Energy type, by its letter (`G`, `R`, `W`, `L`, `P`,
`F`, `D`, `M`, `C`, `N`, `Y`) or its name ("Fire", "Colorless"). -}
energyIconUrl : String -> Maybe String
energyIconUrl typeOrLetter =
    let
        letter =
            case typeOrLetter of
                "Grass" ->
                    Just "G"

                "Fire" ->
                    Just "R"

                "Water" ->
                    Just "W"

                "Lightning" ->
                    Just "L"

                "Psychic" ->
                    Just "P"

                "Fighting" ->
                    Just "F"

                "Darkness" ->
                    Just "D"

                -- the card API calls it Dark in attack costs, types and weaknesses
                "Dark" ->
                    Just "D"

                "Metal" ->
                    Just "M"

                "Colorless" ->
                    Just "C"

                "Dragon" ->
                    Just "N"

                "Fairy" ->
                    Just "Y"

                other ->
                    if List.member other [ "G", "R", "W", "L", "P", "F", "D", "M", "C", "N", "Y" ] then
                        Just other

                    else
                        Nothing
    in
    letter |> Maybe.map (\l -> "https://images.pokedata.ovh/energies/" ++ l ++ ".png")


{-| The icon of a basic Energy card, by its name ("Basic Fire Energy"). -}
energyIconOfName : String -> Maybe String
energyIconOfName name =
    case String.replace "Basic " "" name of
        "Grass Energy" ->
            energyIconUrl "Grass"

        "Fire Energy" ->
            energyIconUrl "Fire"

        "Water Energy" ->
            energyIconUrl "Water"

        "Lightning Energy" ->
            energyIconUrl "Lightning"

        "Psychic Energy" ->
            energyIconUrl "Psychic"

        "Fighting Energy" ->
            energyIconUrl "Fighting"

        "Darkness Energy" ->
            energyIconUrl "Darkness"

        "Metal Energy" ->
            energyIconUrl "Metal"

        _ ->
            Nothing



-- CLEANING UP THE TEXT


{-| Description text: the markup and placeholders removed, but the Energy type
tokens (`{R}`) kept, so the app can show them as icons. -}
cleanText : String -> String
cleanText text =
    text
        |> String.replace "<i>" ""
        |> String.replace "</i>" ""
        |> String.replace "v_atk" "V"
        |> String.replace "{ex}" "ex"
        |> typeWordsToTokens


{-| Card text names an Energy by its type in plain words ("each fire Energy",
"Basic metal Energy"); the printed card shows the type's symbol there. -}
typeWordsToTokens : String -> String
typeWordsToTokens text =
    List.foldl
        (\( word, token ) acc ->
            acc
                |> String.replace (word ++ " Energy") (token ++ " Energy")
                |> String.replace (capitalise word ++ " Energy") (token ++ " Energy")
        )
        text
        [ ( "grass", "{G}" )
        , ( "fire", "{R}" )
        , ( "water", "{W}" )
        , ( "lightning", "{L}" )
        , ( "psychic", "{P}" )
        , ( "fighting", "{F}" )
        , ( "darkness", "{D}" )
        , ( "metal", "{M}" )
        , ( "colorless", "{C}" )
        ]


capitalise : String -> String
capitalise word =
    String.toUpper (String.left 1 word) ++ String.dropLeft 1 word


{-| Card text arrives with markup and placeholders: `<i>…</i>`, `{ex}`, `v_atk`,
`{R}` for an Energy type. -}
sanitiseText : String -> String
sanitiseText text =
    text
        |> String.replace "<i>" ""
        |> String.replace "</i>" ""
        |> String.replace "v_atk" "V"
        |> replaceTypeTokens
        |> String.replace "{ex}" "ex"
        |> String.replace "{" ""
        |> String.replace "}" ""


{-| Names carry the same placeholders: "Basic {R} Energy" is "Basic Fire Energy". -}
sanitiseName : String -> String
sanitiseName =
    sanitiseText


replaceTypeTokens : String -> String
replaceTypeTokens text =
    List.foldl (\( token, word ) acc -> String.replace token word acc)
        text
        [ ( "{G}", "Grass" )
        , ( "{R}", "Fire" )
        , ( "{W}", "Water" )
        , ( "{L}", "Lightning" )
        , ( "{P}", "Psychic" )
        , ( "{F}", "Fighting" )
        , ( "{D}", "Darkness" )
        , ( "{M}", "Metal" )
        , ( "{C}", "Colorless" )
        , ( "{N}", "Dragon" )
        , ( "{Y}", "Fairy" )
        ]

{-| The small (245x342 webp) version of a card picture on the image server, or
Nothing when its set is not one the server has small pictures for. The server
only makes them under its own set ids (sv8pt5), not the real codes (PRE) the
full pictures use, and answers an unknown one with a "missing" placeholder, so a
set not in this list stays on the full picture. Set list: images.pokedata.ovh/en/ -}
smallPictureUrl : String -> Maybe String
smallPictureUrl url =
    case String.split "/" url of
        [ "https:", "", "images.pokedata.ovh", lang, set, number ] ->
            let
                lower =
                    String.toLower set

                internal =
                    if List.member lower smallPictureSets then
                        Just lower

                    else
                        Dict.get lower smallPictureCodes
            in
            if List.member lang (List.map Tuple.first languages) then
                internal |> Maybe.map (\id -> "https://images.pokedata.ovh/" ++ lang ++ "/" ++ id ++ "/" ++ number ++ ".webp")

            else
                Nothing

        _ ->
            Nothing


smallPictureSets : List String
smallPictureSets =
    [ "bw11r", "me5pt5c", "me5pt5m", "swsh7pt5r", "swsh9a", "swsh10a", "swsh11a", "swsh12pt5a", "xy9pt5r", "bw1", "bw2", "bw3", "bw4", "bw5", "bw6", "bw6pt5", "bw7", "bw8", "bw9", "bw10", "bw11", "bwbsp", "gum", "me1", "me2", "me2pt5", "me3", "me4", "me5", "me5pt5", "me6", "mebsp", "rsv10pt5", "sm1", "sm2", "sm3", "sm3pt5", "sm4", "sm5", "sm6", "sm7", "sm7pt5", "sm8", "sm9", "sm10", "sm11", "sm11pt5", "sm12", "smbsp", "sv1", "sv2", "sv3", "sv3pt5", "sv4", "sv4pt5", "sv5", "sv6", "sv6pt5", "sv7", "sv8", "sv8pt5", "sv9", "sv10", "svbsp", "swsh1", "swsh2", "swsh3", "swsh3pt5", "swsh4", "swsh4pt5", "swsh5", "swsh6", "swsh7", "swsh7pt5", "swsh8", "swsh9", "swsh10", "swsh10pt5", "swsh11", "swsh12", "swsh12pt5", "swshbsp", "xy0", "xy1", "xy2", "xy3", "xy4", "xy5", "xy5pt5", "xy6", "xy7", "xy8", "xy9", "xy9pt5", "xy10", "xy11", "xy12", "xybsp", "zsv10pt5", "ec", "ecalt", "mealt", "svalt", "smalt", "swshalt", "bwalt", "xyalt", "sve", "mee", "swsh12a" ]


smallPictureCodes : Dict.Dict String String
smallPictureCodes =
    Dict.fromList
        [ ( "blw", "bw1" )
        , ( "epo", "bw2" )
        , ( "nvi", "bw3" )
        , ( "nxd", "bw4" )
        , ( "dex", "bw5" )
        , ( "drx", "bw6" )
        , ( "bcr", "bw7" )
        , ( "pls", "bw8" )
        , ( "plf", "bw9" )
        , ( "plb", "bw10" )
        , ( "ltr", "bw11" )
        , ( "pr-blw", "bwbsp" )
        , ( "det", "gum" )
        , ( "meg", "me1" )
        , ( "pfl", "me2" )
        , ( "asc", "me2pt5" )
        , ( "por", "me3" )
        , ( "cri", "me4" )
        , ( "pbl", "me5" )
        , ( "30c", "me5pt5" )
        , ( "dlr", "me6" )
        , ( "mep", "mebsp" )
        , ( "wht", "rsv10pt5" )
        , ( "sum", "sm1" )
        , ( "gri", "sm2" )
        , ( "bus", "sm3" )
        , ( "slg", "sm3pt5" )
        , ( "cin", "sm4" )
        , ( "upr", "sm5" )
        , ( "fli", "sm6" )
        , ( "ces", "sm7" )
        , ( "drm", "sm7pt5" )
        , ( "lot", "sm8" )
        , ( "teu", "sm9" )
        , ( "unb", "sm10" )
        , ( "unm", "sm11" )
        , ( "hif", "sm11pt5" )
        , ( "cec", "sm12" )
        , ( "pr-sm", "smbsp" )
        , ( "svi", "sv1" )
        , ( "pal", "sv2" )
        , ( "obf", "sv3" )
        , ( "mew", "sv3pt5" )
        , ( "par", "sv4" )
        , ( "paf", "sv4pt5" )
        , ( "tef", "sv5" )
        , ( "twm", "sv6" )
        , ( "sfa", "sv6pt5" )
        , ( "scr", "sv7" )
        , ( "ssp", "sv8" )
        , ( "pre", "sv8pt5" )
        , ( "jtg", "sv9" )
        , ( "dri", "sv10" )
        , ( "pr-sv", "svbsp" )
        , ( "ssh", "swsh1" )
        , ( "rcl", "swsh2" )
        , ( "daa", "swsh3" )
        , ( "cpa", "swsh3pt5" )
        , ( "viv", "swsh4" )
        , ( "shf", "swsh4pt5" )
        , ( "bst", "swsh5" )
        , ( "cre", "swsh6" )
        , ( "evs", "swsh7" )
        , ( "cel", "swsh7pt5" )
        , ( "fst", "swsh8" )
        , ( "brs", "swsh9" )
        , ( "asr", "swsh10" )
        , ( "pgo", "swsh10pt5" )
        , ( "lor", "swsh11" )
        , ( "sit", "swsh12" )
        , ( "crz", "swsh12pt5" )
        , ( "pr-sw", "swshbsp" )
        , ( "kss", "xy0" )
        , ( "xy", "xy1" )
        , ( "flf", "xy2" )
        , ( "ffi", "xy3" )
        , ( "phf", "xy4" )
        , ( "prc", "xy5" )
        , ( "ros", "xy6" )
        , ( "aor", "xy7" )
        , ( "bkt", "xy8" )
        , ( "bkp", "xy9" )
        , ( "gen", "xy9pt5" )
        , ( "fco", "xy10" )
        , ( "sts", "xy11" )
        , ( "evo", "xy12" )
        , ( "pr-xy", "xybsp" )
        , ( "blk", "zsv10pt5" )
        ]
