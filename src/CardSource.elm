module CardSource exposing
    ( ApiCard
    , ApiMove
    , Lookup
    , decodeResponse
    , energyLookup
    , energyTypeNumber
    , exactImageFor
    , lookupFor
    , nameKey
    , nameLookup
    , requestBody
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


{-| The form body for a list of lines. -}
requestBody : List String -> String
requestBody lines =
    "decklist=" ++ Url.percentEncode (String.join "\n" lines) ++ "&lang=en"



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
    Decode.map8
        (\set number name image regulation subtypes rule ( attacks, abilities ) ->
            { key = String.toLower set ++ "|" ++ number
            , category = category
            , name = sanitiseName name
            , image = image
            , regulation = regulation
            , subtypes = subtypes
            , rule = Maybe.map sanitiseText rule
            , attacks = attacks
            , abilities = abilities
            }
        )
        (Decode.field "set" Decode.string)
        (Decode.field "#" Decode.string)
        (Decode.field "name" Decode.string)
        (Decode.field "image" Decode.string)
        (Decode.maybe (Decode.field "regulation" Decode.string))
        (Decode.oneOf [ Decode.field "subtypes" (Decode.list Decode.string), Decode.succeed [] ])
        (Decode.maybe (Decode.field "rule" Decode.string))
        (Decode.map2 Tuple.pair
            (Decode.oneOf [ Decode.field "attacks" (Decode.list moveDecoder), Decode.succeed [] ])
            (Decode.oneOf [ Decode.field "abilities" (Decode.list moveDecoder), Decode.succeed [] ])
        )


moveDecoder : Decoder ApiMove
moveDecoder =
    Decode.map4
        (\name text cost damage ->
            { name = name
            , text = sanitiseText text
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



-- CLEANING UP THE TEXT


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
