module Odds exposing (Facts, Need, RawAction, RawEvent, RawFetch, RawPile, chainOdds, chainOddsWith, choose, drawOdds, chosenSide, drawOddsWithFacts, hasFacts, nameKey, decklistLines, printsOf, seenCounts, stateOf, parseDecklist, pmf)

{-| Draw odds from a pasted decklist and a position.

Model: the cards a player has not seen (decklist minus everything visible to them)
are in the deck, in the Prize cards, or (for an opponent) in the hidden part of the
hand. None of those is known to be special, so the top n cards of the deck are a
uniform random n-subset of that unseen pool: a hypergeometric draw. Cards are matched
by name, not id, because different printings of a card have different ids.

-}

import Chain
import Dict exposing (Dict)
import Json.Encode as Encode exposing (Value)
import Position exposing (Position, Side)


{-| "Basic Fire Energy", "Fire Energy" and "fire energy" are one name. -}
nameKey : String -> String
nameKey name =
    let
        lower =
            String.toLower (String.trim name)

        withoutBasic =
            if String.startsWith "basic " lower then
                String.dropLeft 6 lower

            else
                lower

        energyTail =
            if String.endsWith " energy" (String.trimRight withoutBasic) then
                String.trimRight withoutBasic

            else
                withoutBasic
    in
    energyTail
        |> String.filter (\c -> Char.isDigit c || Char.toUpper c /= Char.toLower c)



-- DECKLIST


type alias DeckCard =
    { name : String, count : Int }


type alias Deck =
    { cards : List DeckCard
    , total : Int
    , unreadable : List String
    }


isHeader : String -> Bool
isHeader line =
    let
        lower =
            String.toLower line

        after word =
            if String.startsWith word lower then
                Just (String.dropLeft (String.length word) lower)

            else
                Nothing

        -- A header is the word and then no more words: "Pokémon: 8", "Trainer (4)", "Total Cards: 60".
        bare rest =
            not (String.any (\c -> c >= 'a' && c <= 'z') rest)
    in
    [ "pokémon", "pokemon", "trainers", "trainer", "energy", "total cards", "total card" ]
        |> List.any (\word -> after word |> Maybe.map bare |> Maybe.withDefault False)


{-| "4 Pikachu ex", "4x Boss's Orders": the count and the rest of the line. -}
countAndName : String -> Maybe ( Int, String )
countAndName line =
    let
        digits =
            takeDigits line

        rest =
            String.dropLeft (String.length digits) line

        afterX =
            let
                trimmed =
                    String.trimLeft rest
            in
            case String.uncons trimmed of
                Just ( x, more ) ->
                    if (x == 'x' || x == 'X') && startsWithSpace more then
                        Just (String.trim more)

                    else
                        Nothing

                Nothing ->
                    Nothing

        plain =
            if startsWithSpace rest then
                Just (String.trim rest)

            else
                Nothing
    in
    if digits == "" then
        Nothing

    else
        case ( afterX, plain ) of
            ( Just name, _ ) ->
                finish digits name

            ( Nothing, Just name ) ->
                finish digits name

            _ ->
                Nothing


finish : String -> String -> Maybe ( Int, String )
finish digits name =
    if name == "" then
        Nothing

    else
        String.toInt digits |> Maybe.map (\n -> ( n, name ))


takeDigits : String -> String
takeDigits text =
    case String.uncons text of
        Just ( c, rest ) ->
            if Char.isDigit c then
                String.cons c (takeDigits rest)

            else
                ""

        Nothing ->
            ""


startsWithSpace : String -> Bool
startsWithSpace text =
    String.uncons text |> Maybe.map (\( c, _ ) -> c == ' ' || c == '\t') |> Maybe.withDefault False


{-| A trailing "SVI 172" / "sv8pt5 4" set code and number, as PTCG Live exports it. -}
withoutSetAndNumber : String -> String
withoutSetAndNumber name =
    let
        words =
            String.words name

        isNumber w =
            case String.uncons (String.reverse w) of
                Just ( last, _ ) ->
                    let
                        body =
                            if Char.isAlpha last then
                                String.dropRight 1 w

                            else
                                w
                    in
                    body /= "" && String.all Char.isDigit body

                Nothing ->
                    False

        isSetCode w =
            String.length w >= 2 && String.length w <= 8 && (String.uncons w |> Maybe.map (Tuple.first >> Char.isAlpha) |> Maybe.withDefault False) && String.all (\c -> Char.isAlphaNum c || c == '-') w
    in
    case List.reverse words of
        number :: set :: before :: more ->
            if isNumber number && isSetCode set then
                String.join " " (List.reverse (before :: more))

            else
                name

        _ ->
            name


{-| Each card line of a decklist as written (no merging of prints): count, name and the set code and number if it has them. -}
decklistLines : String -> List { name : String, count : Int, print : Maybe ( String, String ) }
decklistLines text =
    String.lines text
        |> List.filterMap
            (\raw ->
                let
                    line =
                        String.trim raw
                in
                if line == "" || String.startsWith "#" line || String.startsWith "//" line || isHeader line then
                    Nothing

                else
                    countAndName line
                        |> Maybe.map
                            (\( count, name ) ->
                                let
                                    bare =
                                        String.trim (withoutSetAndNumber name)
                                in
                                { name = bare
                                , count = count
                                , print =
                                    case List.reverse (String.words name) of
                                        number :: set :: _ ->
                                            if bare /= String.trim name then
                                                Just ( set, number )

                                            else
                                                Nothing

                                        _ ->
                                            Nothing
                                }
                            )
            )


{-| The set code and number a decklist line names ("10 Basic Fire Energy MEG 992"), by the card's name key. -}
printsOf : String -> Dict String ( String, String )
printsOf text =
    String.lines text
        |> List.filterMap
            (\raw ->
                countAndName (String.trim raw)
                    |> Maybe.andThen
                        (\( _, name ) ->
                            let
                                bare =
                                    String.trim (withoutSetAndNumber name)
                            in
                            case List.reverse (String.words name) of
                                number :: set :: _ ->
                                    if bare /= String.trim name then
                                        Just ( nameKey bare, ( set, number ) )

                                    else
                                        Nothing

                                _ ->
                                    Nothing
                        )
            )
        |> Dict.fromList


parseDecklist : String -> Deck
parseDecklist text =
    let
        step raw ( entries, unreadable ) =
            let
                line =
                    String.trim raw
            in
            if line == "" || String.startsWith "#" line || String.startsWith "//" line || isHeader line then
                ( entries, unreadable )

            else
                case countAndName line of
                    Just ( count, name ) ->
                        ( { name = String.trim (withoutSetAndNumber name), count = count } :: entries, unreadable )

                    Nothing ->
                        ( entries, line :: unreadable )

        ( reversedEntries, reversedUnreadable ) =
            List.foldl step ( [], [] ) (String.lines text)

        merge entry merged =
            let
                key =
                    nameKey entry.name
            in
            if List.any (\c -> nameKey c.name == key) merged then
                List.map (\c -> if nameKey c.name == key then { c | count = c.count + entry.count } else c) merged

            else
                merged ++ [ entry ]

        cards =
            List.foldl merge [] (List.reverse reversedEntries)
    in
    { cards = cards, total = List.sum (List.map .count cards), unreadable = List.reverse reversedUnreadable }



-- THE MATHS


choose : Float -> Float -> Float
choose n k =
    if k < 0 || k > n then
        0

    else
        let
            small =
                min k (n - k)
        in
        List.foldl (\i result -> result * (n - small + i) / i) 1 (List.map toFloat (List.range 1 (round small)))


{-| P(exactly k of the K wanted cards are among n cards drawn from M). -}
pmf : Float -> Float -> Float -> Float -> Float
pmf m wanted n k =
    choose wanted k * choose (m - wanted) (n - k) / choose m n


round4 : Float -> Float
round4 x =
    toFloat (round (x * 10000)) / 10000


oddsFor : Int -> Int -> List Int -> Int -> List ( String, Value )
oddsFor poolSize copies draws prizes =
    let
        m =
            toFloat poolSize

        wanted =
            toFloat copies

        forDraws n =
            let
                drawn =
                    min n poolSize
            in
            Encode.object
                [ ( "draws", Encode.int n )
                , ( "atLeastOne", Encode.float (round4 (1 - pmf m wanted (toFloat drawn) 0)) )
                , ( "exactly"
                  , Encode.object
                        (List.range 0 (min copies (min drawn 6))
                            |> List.map (\k -> ( String.fromInt k, Encode.float (round4 (pmf m wanted (toFloat drawn) (toFloat k))) ))
                        )
                  )
                , ( "expectedCopies", Encode.float (round4 (toFloat drawn * wanted / m)) )
                ]
    in
    [ ( "copiesUnseen", Encode.int copies )
    , ( "byDraws", Encode.list forDraws draws )
    ]
        ++ (if prizes > 0 && copies > 0 then
                [ ( "prizes"
                  , Encode.object
                        [ ( "atLeastOneInPrizes", Encode.float (round4 (1 - choose (m - wanted) (toFloat prizes) / choose m (toFloat prizes))) )
                        , ( "allCopiesInPrizes", Encode.float (round4 (choose (toFloat prizes) wanted / choose m wanted)) )
                        ]
                  )
                ]

            else
                []
           )



-- THE ODDS


{-| Every card name the player can see: in play, attached, under Pokémon, known hand, discard, Stadium. -}
seenNames : Side -> Maybe Position.Stadium -> List String
seenNames side stadium =
    let
        -- A position described in words holds its in-play cards on a stand-in Pokémon named "(in play)": it is not a card.
        pokemonNames ( _, p ) =
            List.map .name (p.card :: p.evolvedFrom ++ p.attached) |> List.filter (\name -> name /= "(in play)")
    in
    List.concatMap pokemonNames (Position.listPokemon side)
        ++ List.map .name side.hand.known
        ++ List.map .name side.discard
        ++ (case stadium of
                Just st ->
                    if st.player == side.player then
                        List.map .name (st.card :: st.otherHalves)

                    else
                        []

                Nothing ->
                    []
           )


{-| How many copies of each card (by name key) the player can see right now. -}
seenCounts : Side -> Maybe Position.Stadium -> Dict String Int
seenCounts side stadium =
    seenNames side stadium
        |> List.foldl (\name -> Dict.update (nameKey name) (\m -> Just (Maybe.withDefault 0 m + 1))) Dict.empty


type alias Pool =
    { deck : Deck
    , side : Side
    , seen : List String
    , unseen : Dict String Int
    , deckCount : Int
    , prizes : Int
    , hiddenHand : Int
    , pool : Int
    , warnings : List String
    }


{-| The cards the player has not seen (decklist minus what is visible), the size of the pool the next cards are drawn from
(deck + prizes + hidden hand), and warnings when those disagree. -}
poolOf : { a | position : Position, decklist : String, player : Maybe String } -> Pool
poolOf input =
    let
        deck =
            parseDecklist input.decklist

        side =
            case input.player of
                Just p ->
                    if p == "blue" || p == input.position.blue.player then
                        input.position.blue

                    else
                        input.position.red

                Nothing ->
                    input.position.red

        seen =
            seenNames side input.position.stadium

        -- Unseen = decklist minus seen, by name.
        ( unseen, notInList ) =
            List.foldl
                (\name ( counts, missing ) ->
                    case Dict.get (nameKey name) counts of
                        Just n ->
                            if n > 0 then
                                ( Dict.insert (nameKey name) (n - 1) counts, missing )

                            else
                                ( counts, name :: missing )

                        Nothing ->
                            ( counts, name :: missing )
                )
                ( Dict.fromList (List.map (\c -> ( nameKey c.name, c.count )) deck.cards), [] )
                seen

        missingList =
            List.reverse notInList
                |> List.foldl
                    (\name acc ->
                        if List.any (\( n, _ ) -> n == name) acc then
                            List.map (\( n, c ) -> if n == name then ( n, c + 1 ) else ( n, c )) acc

                        else
                            acc ++ [ ( name, 1 ) ]
                    )
                    []

        unseenTotal =
            List.sum (Dict.values unseen)

        deckCount =
            side.deck

        prizes =
            side.prizesLeft

        hiddenHand =
            side.hand.unknown

        pool =
            deckCount + prizes + hiddenHand

        warningsAll =
            List.filterMap identity
                [ if deck.total /= 60 then
                    Just ("The decklist has " ++ String.fromInt deck.total ++ " cards, not 60.")

                  else
                    Nothing
                , if List.isEmpty deck.unreadable then
                    Nothing

                  else
                    Just ("Lines that could not be read: " ++ String.join " | " deck.unreadable)
                , if List.isEmpty missingList then
                    Nothing

                  else
                    Just
                        ("Seen in the game but not (or not often enough) in the decklist: "
                            ++ String.join ", " (List.map (\( name, n ) -> if n > 1 then name ++ " ×" ++ String.fromInt n else name) missingList)
                            ++ ". Is this the right list?"
                        )
                , if unseenTotal /= pool then
                    Just
                        ("The decklist minus the cards seen leaves "
                            ++ String.fromInt unseenTotal
                            ++ " cards, but the game says deck "
                            ++ String.fromInt deckCount
                            ++ " + prizes "
                            ++ String.fromInt prizes
                            ++ " + hidden hand "
                            ++ String.fromInt hiddenHand
                            ++ " = "
                            ++ String.fromInt pool
                            ++ " ("
                            ++ String.fromInt (abs (unseenTotal - pool))
                            ++ (if unseenTotal > pool then " more unseen cards than the game has: some card already seen is missing from the position" else " fewer unseen cards than the game has: a card is counted twice or the decklist is wrong")
                            ++ "). If you typed the position by hand, list every card in play (attached Energy, Tools, cards under evolutions), the Stadium, and the whole discard pile. The odds below use "
                            ++ String.fromInt pool
                            ++ " as the pool size and the decklist for the copies, so they are off until this is fixed: fix the input and rerun before trusting them."
                        )

                  else
                    Nothing
                ]

        warnings =
            if String.trim input.decklist == "" then
                []

            else
                warningsAll
    in
    { deck = deck
    , side = side
    , seen = seen
    , unseen = unseen
    , deckCount = deckCount
    , prizes = prizes
    , hiddenHand = hiddenHand
    , pool = pool
    , warnings = warnings
    }


{-| `targets` are card names; "A|B" means any of those. -}
drawOdds : { position : Position, decklist : String, targets : List String, draws : List Int, player : Maybe String } -> Result String (List ( String, Value ))
drawOdds input =
    let
        { deck, side, seen, unseen, deckCount, prizes, hiddenHand, pool, warnings } =
            poolOf input

        resultFor target =
            let
                wanted =
                    String.split "|" target |> List.map String.trim |> List.filter (\t -> t /= "")

                ( inList, copiesUnseen, unknownNames ) =
                    List.foldl
                        (\name ( listed, unseenCopies, unknown ) ->
                            let
                                key =
                                    nameKey name
                            in
                            case List.filter (\c -> nameKey c.name == key) deck.cards |> List.head of
                                Nothing ->
                                    ( listed, unseenCopies, unknown ++ [ name ] )

                                Just card ->
                                    ( listed + card.count, unseenCopies + (Dict.get key unseen |> Maybe.withDefault 0), unknown )
                        )
                        ( 0, 0, [] )
                        wanted
            in
            ( target
            , Encode.object
                (( "copiesInDeckList", Encode.int inList )
                    :: oddsFor pool (min copiesUnseen pool) input.draws prizes
                    ++ (if List.isEmpty unknownNames then
                            []

                        else
                            [ ( "notInDecklist", Encode.list Encode.string unknownNames ) ]
                       )
                )
            )
    in
    if List.isEmpty deck.cards then
        Err "The decklist has no card lines (expected lines like `4 Boss's Orders`)."

    else
        Ok
            ([ ( "player", Encode.string side.player )
                 , ( "pool"
                   , Encode.object
                        [ ( "size", Encode.int pool )
                        , ( "deck", Encode.int deckCount )
                        , ( "prizes", Encode.int prizes )
                        , ( "hiddenHand", Encode.int hiddenHand )
                        , ( "handKnown", Encode.int (List.length side.hand.known) )
                        ]
                   )
                 , ( "seenCardCount", Encode.int (List.length seen) )
                 , ( "results", Encode.object (List.map resultFor input.targets) )
                 ]
                    ++ (if List.isEmpty warnings then
                            []

                        else
                            [ ( "warnings", Encode.list Encode.string warnings ) ]
                       )
                    ++ [ ( "method", Encode.string "Hypergeometric: the top n cards of the deck are a uniform random n-subset of the unseen pool (deck + prizes + hidden hand). Cards matched by name. Ignores any information from earlier searches or shuffles." ) ]
            )



-- A CHAIN OF EVENTS


{-| A condition on copies of `card` (`card` may be "A|B"), at least `atLeast`, at most `atMost`, in a zone: hand, board, moved,
total, unused, discard, handSize, and for goals top or bottom (of the deck, among the first `depth` cards). -}
type alias Need =
    { card : String, atLeast : Int, atMost : Maybe Int, zone : String, depth : Int }


{-| `count` copies of `card` (`card` may be "A|B": any of them, in order of preference). -}
type alias RawFetch =
    { card : String, count : Int }


{-| One state change. `kind`: reveal (`count` cards from `from`: stack_top, stack_bottom or hidden), put (`to`: where the rest of
the revealed cards go), move (`card`, `count`, `from`, `to`), shuffle_stack, shuffle_into_stack (`pile`), remove_any (`pile`, `count`),
offer_revealed, close_offer, change_limit (`name`, `count`: how much to add, negative to take). -}
type alias RawAction =
    { kind : String, card : String, count : Int, from : String, to : String, name : String, pile : String }


{-| A named pile of cards given by the caller (its size is the number of cards). -}
type alias RawPile =
    { name : String, cards : List RawFetch }


type alias RawEvent =
    { label : String
    , actions : List RawAction
    , optional : Bool
    , when : List Need
    , repeat : Int
    , once : Bool
    , limits : List { name : String, max : Int }
    }


dropWhile : (a -> Bool) -> List a -> List a
dropWhile pred list =
    case list of
        x :: rest ->
            if pred x then
                dropWhile pred rest

            else
                list

        [] ->
            []


keysOf : String -> List String
keysOf card =
    String.split "|" card |> List.map String.trim |> List.filter (\t -> t /= "") |> List.map nameKey


placeOf : String -> Chain.Place
placeOf name =
    case String.toLower name of
        "revealed" ->
            Chain.PRevealed

        "stack" ->
            Chain.PStack

        "stack_top" ->
            Chain.PStackTop

        "stack_bottom" ->
            Chain.PStackBottom

        "hidden" ->
            Chain.PHidden

        _ ->
            Chain.PPile name


{-| Where cards are counted: `<pile>`, `moved:<pile>` (arrived this chain), `size:<pile>` (cards in it, known or not),
stack_top, stack_bottom, stacked, revealed, offer_pending, limit_left (the card is the limit's name). Several joined with `+`
are summed. -}
zoneOf : String -> Chain.Zone
zoneOf name =
    let
        one raw =
            let
                part =
                    String.trim raw
            in
            case String.toLower part of
                "stack_top" ->
                    Chain.StackTop

                "stack_bottom" ->
                    Chain.StackBottom

                "stacked" ->
                    Chain.Stacked

                "offer_pending" ->
                    Chain.OfferPending

                "revealed" ->
                    Chain.InRevealed

                _ ->
                    if String.startsWith "moved:" (String.toLower part) then
                        Chain.MovedIn (String.dropLeft 6 part)

                    else if String.startsWith "size:" (String.toLower part) then
                        Chain.SizeOf (String.dropLeft 5 part)

                    else
                        Chain.InPile part
    in
    case String.split "+" name of
        [ single ] ->
            one single

        many ->
            Chain.Sum (List.map one many)


{-| The world the chain starts in, for every card it names: unseen copies, how many are known to be in the deck (so not
Prized), and the chance at least one copy is a Prize card. A baseline to compare against the facts you meant to give.
-}
assumedWorld : Int -> Int -> Dict String Int -> Dict String Int -> Dict String String -> Encode.Value
assumedWorld pool prizes unseen sure labels =
    let
        poolOpen =
            pool - List.sum (Dict.values sure)

        noneInPrizes open =
            List.foldl (\i acc -> acc * toFloat (max 0 (poolOpen - open - i)) / toFloat (max 1 (poolOpen - i))) 1 (List.range 0 (prizes - 1))

        row ( key, name ) =
            let
                total =
                    Dict.get key unseen |> Maybe.withDefault 0

                known =
                    Dict.get key sure |> Maybe.withDefault 0

                open =
                    max 0 (total - known)
            in
            Encode.object
                [ ( "card", Encode.string name )
                , ( "unseenCopies", Encode.int total )
                , ( "knownInDeck", Encode.int known )
                , ( "chanceAtLeastOnePrized", Encode.float (toFloat (round (10000 * (1 - noneInPrizes open))) / 10000) )
                ]
    in
    Encode.list row (Dict.toList labels)


{-| A raw condition (a `when` entry or a goal) as an engine condition. In zone `limit_left` the card is the limit's name. -}
conditionOf : Need -> Chain.Condition
conditionOf n =
    if String.toLower n.zone == "limit_left" then
        { names = [], atLeast = n.atLeast, atMost = n.atMost, zone = Chain.LimitLeft n.card, depth = n.depth }

    else
        { names = keysOf n.card, atLeast = n.atLeast, atMost = n.atMost, zone = zoneOf n.zone, depth = n.depth }


{-| The cards a list of conditions names: a `limit_left` condition names a limit, not a card. -}
cardNames : List Need -> List String
cardNames needs =
    needs |> List.filter (\n -> String.toLower n.zone /= "limit_left") |> List.map .card


countsOf : List String -> Dict String Int
countsOf names =
    names |> List.foldl (\name acc -> Dict.update (nameKey name) (\n -> Just (Maybe.withDefault 0 n + 1)) acc) Dict.empty


{-| An event as plain state changes, in order. A `move` out of a pile also becomes a condition (the cards must be there), and
`remove_any` needs that many cards in its pile: an event that cannot do them does not happen. -}
compileEvent : RawEvent -> Chain.Event
compileEvent e =
    let
        move names count from to =
            Chain.Move { names = names, count = count, from = from, to = to }

        isPile place =
            case place of
                Chain.PPile _ ->
                    True

                _ ->
                    False

        written a =
            case String.toLower a.kind of
                "reveal" ->
                    case String.toLower a.from of
                        "hidden" ->
                            [ Chain.RevealHidden a.count ]

                        "stack_bottom" ->
                            [ Chain.Reveal Chain.FromBottom a.count ]

                        _ ->
                            [ Chain.Reveal Chain.FromTop a.count ]

                "put" ->
                    [ Chain.Rest (placeOf a.to) ]

                "move" ->
                    [ move (keysOf a.card) a.count (placeOf a.from) (placeOf a.to) ]

                "shuffle_stack" ->
                    [ Chain.Shuffle ]

                "shuffle_into_stack" ->
                    [ Chain.ShuffleIntoStack a.pile ]

                "remove_any" ->
                    [ Chain.RemoveAny a.pile a.count ]

                "change_limit" ->
                    [ Chain.ChangeLimit a.name a.count ]

                "offer_revealed" ->
                    [ Chain.OfferRevealed ]

                "close_offer" ->
                    [ Chain.CloseOffer ]

                _ ->
                    []

        need =
            conditionOf

        costConditions =
            e.actions
                |> List.concatMap
                    (\a ->
                        case String.toLower a.kind of
                            "move" ->
                                if isPile (placeOf a.from) then
                                    [ { names = keysOf a.card, atLeast = a.count, atMost = Nothing, zone = Chain.InPile a.from, depth = 0 } ]

                                else
                                    []

                            "remove_any" ->
                                [ { names = [], atLeast = a.count, atMost = Nothing, zone = Chain.SizeOf a.pile, depth = 0 } ]

                            _ ->
                                []
                    )
    in
    { label = e.label
    , when = List.map need e.when ++ costConditions
    , actions = List.concatMap written e.actions
    , optional = e.optional
    , once = e.once
    , limits = e.limits
    }


{-| What is known about where cards are, beyond what the log shows. The facts are taken as they are: none is derived from another.
`prizes`: how many Prize cards are still unknown (default: the Prize cards the game says are left, minus `prized`).
`prized`: copies in the Prize cards (they stay there until an effect moves them). `inDeck`: copies in the deck, at random places
(so never Prize cards). `notInDeck`: every unseen copy is not in the deck. `notPrized`: every unseen copy is not a Prize card.
`top` / `bottom`: cards known to be at the top / bottom of the deck, in order. `inTop`, `inBottom`: at least `count` copies among
the first / last `depth` cards, `notInTop`, `notInBottom`: none there; any number of them with any depths. `copies`: how many
copies are unseen (the default is the decklist minus what was seen, or just what the facts need when there is no decklist). -}
type alias Facts =
    { prizes : Maybe Int
    , prized : List RawFetch
    , inDeck : List RawFetch
    , top : List String
    , bottom : List String
    , inTop : List Located
    , inBottom : List Located
    , notInTop : List Located
    , notInBottom : List Located
    , notInDeck : List String
    , notPrized : List String
    , copies : List RawFetch
    }


{-| A card (`count` copies, at least) within the first `depth` cards of an end of the deck; for a negation `count` is not used. -}
type alias Located =
    { card : String, count : Int, depth : Int }


regionOf : List Located -> List Located -> Chain.Region
regionOf has forbid =
    { has = has |> List.concatMap (\l -> List.repeat (max 1 l.count) ( nameKey l.card, l.depth ))
    , forbid = forbid |> List.map (\l -> ( nameKey l.card, l.depth ))
    }


{-| Odds for a chain of events where each one changes the state the next one sees (see `Chain`). -}
chainOdds :
    { position : Position, decklist : String, player : Maybe String, events : List RawEvent, limits : List { name : String, max : Int }, piles : List RawPile, goals : List Need, includeHand : Bool, facts : Facts }
    -> Result String { fields : List ( String, Value ), objective : Float, how : String }
chainOdds =
    chainOddsWith Chain.defaultOptions


{-| Same, with the choice of what to do when the chain is too big to follow exactly (see `Chain.Options`). -}
chainOddsWith :
    Chain.Options
    -> { position : Position, decklist : String, player : Maybe String, events : List RawEvent, limits : List { name : String, max : Int }, piles : List RawPile, goals : List Need, includeHand : Bool, facts : Facts }
    -> Result String { fields : List ( String, Value ), objective : Float, how : String }
chainOddsWith options input =
    let
        p00 =
            poolOf input

        decklistGiven =
            String.trim input.decklist /= ""

        factCounts list =
            list |> List.foldl (\f acc -> Dict.insert (nameKey f.card) (f.count + (Dict.get (nameKey f.card) acc |> Maybe.withDefault 0)) acc) Dict.empty

        topRegion =
            regionOf input.facts.inTop input.facts.notInTop

        bottomRegion =
            regionOf input.facts.inBottom input.facts.notInBottom

        placedCopies =
            List.foldl (\k acc -> Dict.insert k (1 + (Dict.get k acc |> Maybe.withDefault 0)) acc)
                Dict.empty
                (List.map nameKey (input.facts.top ++ input.facts.bottom) ++ List.map Tuple.first (topRegion.has ++ bottomRegion.has))

        addCounts a b =
            Dict.foldl (\k c acc -> Dict.insert k (c + (Dict.get k acc |> Maybe.withDefault 0)) acc) a b

        -- `in_deck` counts the copies in the deck INCLUDING the ones placed by known_top / known_bottom / in_top / in_bottom: "Stamp is in
        -- the deck" and "Stamp is among the bottom 4" are one copy, not two. Only the copies beyond the placed ones are at random places.
        inDeckBeyondPlaced =
            factCounts input.facts.inDeck
                |> Dict.map (\k c -> max 0 (c - (Dict.get k placedCopies |> Maybe.withDefault 0)))

        -- The copies the facts talk about exist, even with no decklist.
        needed =
            addCounts (addCounts (factCounts input.facts.prized) inDeckBeyondPlaced) placedCopies

        listed =
            p00.unseen

        withNeeded =
            Dict.foldl (\k c acc -> Dict.insert k (max c (Dict.get k acc |> Maybe.withDefault 0)) acc) listed needed

        withCopies =
            List.foldl (\f acc -> Dict.insert (nameKey f.card) (max 0 f.count) acc) withNeeded input.facts.copies

        awayKeys =
            List.map nameKey input.facts.notInDeck

        unseenAll =
            Dict.map (\k c -> if List.member k awayKeys then 0 else c) withCopies

        p0 =
            { p00 | unseen = unseenAll }

        prizedWanted =
            factCounts input.facts.prized

        prizedCounts =
            Dict.map (\k c -> min c (Dict.get k p0.unseen |> Maybe.withDefault 0)) prizedWanted

        prizedTotal =
            List.sum (Dict.values prizedCounts)

        unknownPrizes =
            case input.facts.prizes of
                Just n ->
                    max 0 n

                Nothing ->
                    max 0 (p0.prizes - prizedTotal)

        p =
            { p0
                | unseen = Dict.map (\k c -> c - (Dict.get k prizedCounts |> Maybe.withDefault 0)) p0.unseen
                , prizes = unknownPrizes
                , pool = p0.deckCount + unknownPrizes + p0.hiddenHand
            }

        -- Copies in the deck for sure: what was said, and every copy that is not a Prize card; the cards placed one by one or
        -- in a stretch of the deck are counted there already.
        room k =
            max 0 ((Dict.get k p.unseen |> Maybe.withDefault 0) - (Dict.get k placedCopies |> Maybe.withDefault 0))

        sureWanted =
            addCounts inDeckBeyondPlaced (factCounts (List.map (\name -> { card = name, count = 1000 }) input.facts.notPrized))

        sureCounts =
            Dict.map (\k c -> min c (room k)) sureWanted

        factWarnings0 =
            (if Dict.toList prizedWanted /= Dict.toList prizedCounts then
                [ "Some cards said to be prized are not left in the unseen cards: counted as many as are left." ]

             else
                []
            )
                ++ (if decklistGiven && Dict.foldl (\k c bad -> bad || c > (Dict.get k listed |> Maybe.withDefault 0)) False needed then
                        [ "The facts need more copies of some card than the decklist leaves after what was seen: the facts were believed." ]

                    else
                        []
                   )

        hiddenMoveAt =
            input.events
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, e ) -> List.any (\x -> (String.toLower x.kind == "reveal" && String.toLower x.from == "hidden") || String.toLower x.to == "hidden" || String.toLower x.from == "hidden") e.actions)
                |> List.map Tuple.first
                |> List.head

        peeking =
            case hiddenMoveAt of
                Just i ->
                    List.any .optional (List.drop (i + 1) input.events)

                Nothing ->
                    False

        -- Things the chain's own shape suggests are missing (they are legal, so only a warning).
        placesRevealed action =
            case String.toLower action.kind of
                "put" ->
                    True

                "offer_revealed" ->
                    True

                "move" ->
                    String.toLower action.from == "revealed"

                _ ->
                    False

        isReveal a =
            String.toLower a.kind == "reveal"

        unplacedReveals =
            input.events
                |> List.filter
                    (\e ->
                        case dropWhile (\a -> not (isReveal a)) e.actions of
                            [] ->
                                False

                            fromReveal ->
                                not (List.any placesRevealed fromReveal)
                    )
                |> List.map (\e -> if e.label == "" then "(unnamed)" else e.label)

        movesIntoPlay =
            List.any (\e -> List.any (\a -> String.toLower a.kind == "move" && String.toLower a.to == "board") e.actions) input.events

        usesChangeLimit =
            List.any (\e -> List.any (\a -> String.toLower a.kind == "change_limit") e.actions) input.events

        multiUseLimit =
            List.any (\l -> l.max > 1) (input.limits ++ List.concatMap .limits input.events)

        -- A stretch of the deck known only through "none of these cards is in it" is exact when every listed depth is the same
        -- (the draws before it feel the fact). With different depths the stretch is only told once the draws reach it.
        regionWarnings =
            let
                mixedDepths located =
                    List.length (List.foldl (\l acc -> if List.member l.depth acc then acc else l.depth :: acc) [] located) > 1
            in
            [ ( "not_in_top", input.facts.notInTop ), ( "not_in_bottom", input.facts.notInBottom ) ]
                |> List.filter (\( _, located ) -> mixedDepths located)
                |> List.map
                    (\( fact, _ ) ->
                        "`" ++ fact ++ "` lists cards with different depths. That is only approximate: the draws that come before the stretch is reached are computed as if the fact were not stated (it is applied once they reach it). Use one depth for all the cards (the longest stretch that holds for all of them) for an exact answer."
                    )

        modelWarnings =
            regionWarnings
                ++ (if List.isEmpty unplacedReveals then
                []

             else
                [ "Event(s) reveal cards but never place them (no `put`, no `move` from revealed, no `choose`): " ++ String.join ", " unplacedReveals ++ ". Revealed cards that are not placed go back on top of the stack, as if nothing happened. If the card text puts them somewhere (hand, bottom, discard), add a `put` or a `move`." ]
            )
                ++ (if movesIntoPlay && multiUseLimit && not usesChangeLimit then
                        [ "A limit allows more than one use and events put cards into play, but no `change_limit` action exists. If those cards are the copies that give the uses (Metang with Metal Maker), add `{do: 'change_limit', name, by: 1}` to the event that puts one into play, or the uses stay at their starting number." ]

                    else
                        []
                   )

        factWarnings =
            modelWarnings
                ++ factWarnings0
                ++ (if peeking then
                        [ "A choice (optional event) comes after cards moved to or from the Prize zone. Those cards are face down, but the chain knows what they are, so the best choice found may be slightly better than a player could really make (it can peek)." ]

                    else
                        []
                   )

        handCounts =
            if input.includeHand then
                countsOf (List.map .name p.side.hand.known)

            else
                Dict.empty

        boardCounts =
            countsOf (Position.listPokemon p.side |> List.concatMap (\( _, pk ) -> List.map .name (pk.card :: pk.evolvedFrom ++ pk.attached)))

        sized counts =
            { counts = counts, size = List.sum (Dict.values counts) }

        startPiles =
            Dict.fromList
                ([ ( "hand", { counts = handCounts, size = List.length p.side.hand.known + p.side.hand.unknown } )
                 , ( "board", sized boardCounts )
                 , ( "discard", sized (countsOf (List.map .name p.side.discard)) )
                 ]
                    ++ List.map
                        (\pl ->
                            ( pl.name
                            , sized (pl.cards |> List.foldl (\f acc -> Dict.update (nameKey f.card) (\n -> Just (Maybe.withDefault 0 n + f.count)) acc) Dict.empty)
                            )
                        )
                        input.piles
                )

        limitsAtStart =
            (input.limits ++ List.concatMap .limits input.events)
                |> List.foldl (\l acc -> if Dict.member l.name acc then acc else Dict.insert l.name l.max acc) Dict.empty

        expanded =
            input.events |> List.concatMap (\e -> List.repeat (max 1 e.repeat) (compileEvent e))

        goals =
            List.map conditionOf input.goals

        namedInActions e =
            List.map .card (List.filter (\a -> a.card /= "") e.actions)

        labels =
            (cardNames input.goals ++ List.concatMap (\e -> cardNames e.when ++ namedInActions e) input.events)
                |> List.concatMap (String.split "|")
                |> List.map String.trim
                |> List.filter (\name -> name /= "")
                |> List.foldl (\name acc -> if Dict.member (nameKey name) acc then acc else Dict.insert (nameKey name) name acc) Dict.empty

        -- Cards already in the hand, in play or in the discard pile exist, whether or not any copy is left in the deck.
        presentKeys =
            List.map (\c -> nameKey c.name) (p.side.hand.known ++ p.side.discard ++ List.concatMap (\( _, pk ) -> pk.card :: pk.evolvedFrom ++ pk.attached) (Position.listPokemon p.side))

        unknown =
            (cardNames input.goals
                ++ List.concatMap
                    (\e ->
                        cardNames e.when
                            ++ namedInActions e
                    )
                    input.events
            )
                |> List.concatMap (String.split "|")
                |> List.map String.trim
                |> List.filter (\name -> name /= "" && not (List.member (nameKey name) presentKeys) && (if decklistGiven then not (List.any (\c -> nameKey c.name == nameKey name) p.deck.cards) else not (Dict.member (nameKey name) unseenAll)))
    in
    if decklistGiven && List.isEmpty p.deck.cards then
        Err "The decklist has no card lines (expected lines like `4 Boss's Orders`)."

    else if List.isEmpty input.events then
        Err "The chain has no events."

    else
        Ok ( topRegion, bottomRegion )
            |> Result.andThen
                (\( _, _ ) ->
                Chain.runWith options
                    { pool = p.pool
                    , prizes = p.prizes
                    , unseen = p.unseen
                    , sure = sureCounts
                    , topRegion = topRegion
                    , bottomRegion = bottomRegion
                    , prized = prizedCounts
                    , top = List.map nameKey input.facts.top
                    , bottom = List.map nameKey input.facts.bottom
                    , piles = startPiles
                    , limits = limitsAtStart
                    , labels = labels
                    , events = expanded
                    , goals = goals
                    }
                    |> Result.map
                        (\r ->
                            { objective = List.head r.goals |> Maybe.withDefault 0
                            , how =
                                case r.method of
                                    Chain.Exact ->
                                        "exact"

                                    Chain.Bounded ->
                                        "bounded"

                                    Chain.Refined ->
                                        "refined"

                                    Chain.Sampled ->
                                        "simulated"
                            , fields =
                            [ ( "player", Encode.string p.side.player )
                            , ( "pool"
                              , Encode.object
                                    [ ( "size", Encode.int p.pool )
                                    , ( "deck", Encode.int p.deckCount )
                                    , ( "prizes", Encode.int p.prizes )
                                    , ( "knownPrized", Encode.int prizedTotal )
                                    , ( "knownInDeck", Encode.int (List.sum (Dict.values sureCounts)) )
                                    , ( "hiddenHand", Encode.int p.hiddenHand )
                                    ]
                              )
                            , ( "assumed", assumedWorld p.pool p.prizes p.unseen sureCounts labels )
                            , ( "events"
                              , Encode.list identity
                                    (List.map3
                                        (\i e f ->
                                            Encode.object
                                                [ ( "n", Encode.int i )
                                                , ( "label", Encode.string e.label )
                                                , ( "probabilityItHappens", Encode.float (round4 f) )
                                                ]
                                        )
                                        (List.range 1 (List.length expanded))
                                        expanded
                                        r.fired
                                    )
                              )
                            , ( "goals"
                              , Encode.list identity
                                    (List.map5
                                        (\g prob exp hi lo ->
                                            Encode.object
                                                ([ ( "card", Encode.string g.card )
                                                 , ( "atLeast", Encode.int g.atLeast )
                                                 , ( "zone", Encode.string (if g.zone == "" then "total" else g.zone) )
                                                 , ( "probability", Encode.float (round4 prob) )
                                                 , ( "expectedCopies", Encode.float (round4 exp) )
                                                 ]
                                                    ++ (if r.method == Chain.Bounded || r.method == Chain.Refined then
                                                            [ ( "atMost", Encode.float (round4 hi) ) ]

                                                        else
                                                            []
                                                       )
                                                    ++ (if r.method == Chain.Refined then
                                                            [ ( "floor", Encode.float (round4 lo) ) ]

                                                        else
                                                            []
                                                       )
                                                )
                                        )
                                        input.goals
                                        r.goals
                                        r.expected
                                        r.high
                                        r.floor
                                    )
                              )
                            , ( "size", if r.method == Chain.Sampled then Encode.object [ ( "samples", Encode.int r.samples ) ] else Encode.object [ ( "states", Encode.int r.totalStates ), ( "transitions", Encode.int r.totalTransitions ), ( "limits", Encode.object [ ( "states", Encode.int Chain.maxStates ), ( "transitions", Encode.int Chain.maxTransitions ) ] ), ( "layers", Encode.list Encode.int r.layerSizes ), ( "layerTransitions", Encode.list Encode.int r.layerEdges ) ] )
                            , ( "method", if r.method == Chain.Bounded then Encode.string "BOUNDED, NOT EXACT: the chain was too big to follow every state, so the states that carry the least probability (together `lostMass`) were left out, most likely first, within the work budget. Everything else is followed exactly and the best play is chosen over what was followed. Each goal's `probability` is what the best play reaches counting the left-out states as failures (a floor, and the chance of the strategy it names is at least that); `atMost` counts them as successes: the best chance there could be lies between the two (for the first goal it is the best play's; for later goals `probability` + `lostMass` at most). `decisions` cover the states that were followed. Pass `simulate: \"never\"` to insist on an exact answer (the tool then refuses a chain that is too big). Cards matched by name." else if r.method == Chain.Refined then Encode.string ("REFINED ESTIMATE, NOT EXACT: the chain was too big to follow every state, so the states that carry the least probability (together `lostMass`) were left out of the exact run, and then SAMPLED: " ++ String.fromInt r.samples ++ " paths, each starting at one of the left-out states (chosen in proportion to its probability) and played to the end with the exact run's best play where it has one (otherwise: play it). `probability` is the followed part plus the sampled part; `floor` is the followed part alone (a hard lower bound) and `atMost` the hard upper bound (best play with every left-out state a success). `standardError` is the sampling error of `probability` (it is small because only the left-out share is sampled): the chance of this strategy is within about 2 x `standardError` of `probability`, always inside [floor, atMost]. `decisions` cover the followed states. Pass `simulate: \"never\"` to insist on an exact answer (the tool then refuses a chain that is too big). Cards matched by name.") else if r.method == Chain.Sampled then Encode.string ("ESTIMATE, NOT EXACT: the chain was too big to follow every way the cards can fall, so it was played out " ++ String.fromInt r.samples ++ " times (see `samples`), each time drawing every random outcome (draw, reveal, search) with its true probability, over the cards named in the chain. At an optional event the choice is made from what the player knows at that point only (both options are played out many times from that state and the better average wins), so it is a strategy a player could really follow and each chance is a fair floor for the best play, give or take the sampling error: the chance of this strategy is within about 2 x `standardError` of the first goal. BUT `standardError` is only the sampling error: the choices are made by noisy playouts, so the true BEST chance can be several points higher than the figure (measured gaps of 1 to 4 points on Judge / Lillie's / Stamp chains, against error bars of 0.3). Do not rank it against an exact or bounded line by a smaller difference than about 5 points. `decisions` are not available. Pass `simulate: \"never\"` to insist on an exact answer (the tool then refuses a chain that is too big). Cards matched by name.") else Encode.string "Exact: every way the cards can fall is followed, over the cards named in the chain. The deck is a stack: the unseen cards in random order (deck + prizes + hidden hand), except the blocks the chain put on its top or bottom, which later draws reach in order; a shuffle forgets them. An event happens only when its conditions hold; an optional event is played when that gives the first goal the better chance, given what the player knows at that point. Cards matched by name." )
                            ]
                                ++ (if r.method == Chain.Sampled then
                                        [ ( "simulated", Encode.bool True )
                                        , ( "samples", Encode.int r.samples )
                                        , ( "standardError", Encode.float (round4 r.standardError) )
                                        , ( "exactFailure", r.exactFailure |> Maybe.map Encode.string |> Maybe.withDefault Encode.null )
                                        ]

                                    else if r.method == Chain.Bounded then
                                        [ ( "simulated", Encode.bool False ), ( "bounded", Encode.bool True ), ( "lostMass", Encode.float (round4 r.lostMass) ) ]

                                    else if r.method == Chain.Refined then
                                        [ ( "simulated", Encode.bool False ), ( "bounded", Encode.bool True ), ( "refined", Encode.bool True ), ( "lostMass", Encode.float (round4 r.lostMass) ), ( "samples", Encode.int r.samples ), ( "standardError", Encode.float (round4 r.standardError) ) ]

                                    else
                                        [ ( "simulated", Encode.bool False ) ]
                                   )
                                ++ (if List.isEmpty r.decisions then
                                        []

                                    else
                                        [ ( "decisions"
                                          , Encode.list
                                                (\d ->
                                                    Encode.object
                                                        [ ( "event", Encode.int d.event )
                                                        , ( "label", Encode.string d.label )
                                                        , ( "situations"
                                                          , Encode.list
                                                                (\x ->
                                                                    Encode.object
                                                                        [ ( "situation", Encode.string x.text )
                                                                        , ( "probability", Encode.float (round4 x.probability) )
                                                                        , ( "bestToPlay", Encode.bool x.play )
                                                                        , ( "chanceIfPlayed", Encode.float (round4 x.ifPlayed) )
                                                                        , ( "chanceIfSkipped", Encode.float (round4 x.ifSkipped) )
                                                                        , ( "options", Encode.list (\( label, chance ) -> Encode.object [ ( "action", Encode.string label ), ( "chance", Encode.float (round4 chance) ) ]) x.options )
                                                                        ]
                                                                )
                                                                d.situations
                                                          )
                                                        ]
                                                )
                                                r.decisions
                                          )
                                        ]
                                   )
                                ++ (if List.isEmpty (p.warnings ++ factWarnings) && List.isEmpty unknown then
                                        []

                                    else
                                        [ ( "warnings", Encode.list Encode.string (p.warnings ++ factWarnings ++ (if List.isEmpty unknown then [] else [ (if decklistGiven then "Not in the decklist (0 copies assumed): " else "No copy of these is anywhere in the situation (0 copies assumed), so searches for them find nothing and events or goals that need them never happen: ") ++ String.join ", " (List.foldl (\n acc -> if List.member (nameKey n) (List.map nameKey acc) then acc else acc ++ [ n ]) [] unknown) ++ ". If a copy exists (in the deck or the Prize cards), say so with `copies`, `in_deck`, `prized` or a decklist and run it again; do not drop the tool or simulate by hand." ])) ) ]
                                   )
                            }
                        )
                )


{-| Whether any fact is given (then the odds are worked out by the chain engine, which knows about them). -}
hasFacts : Facts -> Bool
hasFacts f =
    f.prizes /= Nothing
        || not (List.isEmpty (f.prized ++ f.inDeck ++ f.copies))
        || not (List.isEmpty (f.top ++ f.bottom ++ f.notInDeck ++ f.notPrized))
        || not (List.isEmpty (f.inTop ++ f.inBottom ++ f.notInTop ++ f.notInBottom))


{-| `drawOdds` with facts about where cards are: the next `n` cards are drawn from the deck as the facts describe it (a card known to
be in the top 3 comes up early, a card known not to be in the deck never does). Works with no decklist. -}
drawOddsWithFacts :
    { position : Position, decklist : String, targets : List String, draws : List Int, player : Maybe String, facts : Facts }
    -> Result String (List ( String, Value ))
drawOddsWithFacts input =
    let
        drawEvent n =
            { label = "draw " ++ String.fromInt n
            , actions =
                [ { kind = "reveal", card = "", count = n, from = "stack_top", to = "", name = "", pile = "" }
                , { kind = "put", card = "", count = 1, from = "", to = "hand", name = "", pile = "" }
                ]
            , optional = False
            , once = False
            , limits = []
            , when = []
            , repeat = 1
            }

        exactly target n k =
            chainOdds
                { position = input.position
                , decklist = input.decklist
                , player = input.player
                , events = [ drawEvent n ]
                , limits = []
                , piles = []
                , goals = [ { card = target, atLeast = k, atMost = Just k, zone = "hand", depth = 0 } ]
                , includeHand = False
                , facts = input.facts
                }

        field name fields =
            fields |> List.filter (\( k, _ ) -> k == name) |> List.head |> Maybe.map Tuple.second

        forDraws target n =
            List.range 0 6
                |> List.map (\k -> exactly target n k |> Result.map (\r -> ( k, r )))
                |> List.foldr (Result.map2 (::)) (Ok [])
                |> Result.map
                    (\runs ->
                        let
                            p k =
                                runs |> List.filter (\( i, _ ) -> i == k) |> List.head |> Maybe.map (\( _, r ) -> r.objective) |> Maybe.withDefault 0

                            reachable =
                                List.filter (\( _, r ) -> r.objective > 0) runs
                        in
                        ( Encode.object
                            [ ( "draws", Encode.int n )
                            , ( "atLeastOne", Encode.float (round4 (1 - p 0)) )
                            , ( "exactly", Encode.object (reachable |> List.map (\( k, r ) -> ( String.fromInt k, Encode.float (round4 r.objective) ))) )
                            , ( "expectedCopies", Encode.float (round4 (List.sum (List.map (\( k, r ) -> toFloat k * r.objective) runs))) )
                            ]
                        , runs |> List.head |> Maybe.map (\( _, r ) -> r.fields) |> Maybe.withDefault []
                        )
                    )

        perTarget target =
            input.draws
                |> List.map (forDraws target)
                |> List.foldr (Result.map2 (::)) (Ok [])
                |> Result.map (\rows -> ( target, List.map Tuple.first rows, rows |> List.head |> Maybe.map Tuple.second |> Maybe.withDefault [] ))
    in
    input.targets
        |> List.map perTarget
        |> List.foldr (Result.map2 (::)) (Ok [])
        |> Result.map
            (\all ->
                let
                    shared =
                        all |> List.head |> Maybe.map (\( _, _, f ) -> f) |> Maybe.withDefault []
                in
                ([ ( "player", field "player" shared |> Maybe.withDefault Encode.null )
                 , ( "pool", field "pool" shared |> Maybe.withDefault Encode.null )
                 , ( "results", Encode.object (List.map (\( t, rows, _ ) -> ( t, Encode.object [ ( "byDraws", Encode.list identity rows ) ] )) all) )
                 ]
                    ++ (field "warnings" shared |> Maybe.map (\w -> [ ( "warnings", w ) ]) |> Maybe.withDefault [])
                )
                    ++ [ ( "method", Encode.string "Exact, with the facts given (see draw_chain): the next n cards are drawn from the deck as the facts describe it. Expected copies are exact up to 6 copies." ) ]
            )


{-| The position (and an optional decklist) turned into what the odds tools need: the pool, what is in the hand, in play and in the
discard pile, the unseen copies, and `facts` in the shape `draw_odds`, `draw_chain` and `check_plan` accept. Only what the log
really tells goes into `facts` (the unknown Prize count, a card known to be on top of the deck); everything else is for the caller
to add from what it knows of the card effects. -}
stateOf : { position : Position, decklist : String, player : Maybe String, knownTop : List String, everSeen : Dict String Int } -> List ( String, Value )
stateOf input =
    let
        p =
            poolOf input

        side =
            p.side

        byName names =
            names
                |> List.foldl
                    (\name acc ->
                        if List.any (\( n, _ ) -> n == name) acc then
                            List.map (\( n, c ) -> if n == name then ( n, c + 1 ) else ( n, c )) acc

                        else
                            acc ++ [ ( name, 1 ) ]
                    )
                    []

        encodeCounts pairs =
            Encode.object (List.map (\( n, c ) -> ( n, Encode.int c )) pairs)

        board =
            Position.listPokemon side |> List.concatMap (\( _, pk ) -> List.map .name (pk.card :: pk.evolvedFrom ++ pk.attached))

        decklistGiven =
            String.trim input.decklist /= ""

        unseen =
            p.deck.cards
                |> List.filterMap
                    (\c ->
                        let
                            copies =
                                Dict.get (nameKey c.name) p.unseen |> Maybe.withDefault 0
                        in
                        if copies > 0 then
                            Just ( c.name, copies )

                        else
                            Nothing
                    )

        -- A copy the player could see earlier in the game (hand, play, discard) and cannot see now went back into the deck by a
        -- shuffle: Prize cards are set aside before the game and never seen, so such a copy is in the deck, not Prized.
        seenNow =
            seenCounts side input.position.stadium

        knownInDeck =
            p.deck.cards
                |> List.filterMap
                    (\c ->
                        let
                            key =
                                nameKey c.name

                            unseenCopies =
                                Dict.get key p.unseen |> Maybe.withDefault 0

                            returned =
                                min unseenCopies (Dict.get key input.everSeen |> Maybe.withDefault 0 |> (\ever -> ever - (Dict.get key seenNow |> Maybe.withDefault 0)))
                        in
                        if returned > 0 then
                            Just ( c.name, returned )

                        else
                            Nothing
                    )

        facts =
            ( "prizes", Encode.int side.prizesLeft )
                :: (if decklistGiven && not (List.isEmpty knownInDeck) then
                        [ ( "in_deck", Encode.list (\( n, c ) -> Encode.object [ ( "card", Encode.string n ), ( "count", Encode.int c ) ]) knownInDeck ) ]

                    else
                        []
                   )
                ++ (if List.isEmpty input.knownTop then
                        []

                    else
                        [ ( "known_top", Encode.list Encode.string input.knownTop ) ]
                   )
    in
    [ ( "player", Encode.string side.player )
    , ( "pool"
      , Encode.object
            [ ( "size", Encode.int p.pool )
            , ( "deck", Encode.int p.deckCount )
            , ( "prizes", Encode.int p.prizes )
            , ( "hiddenHand", Encode.int p.hiddenHand )
            ]
      )
    , ( "hand", Encode.object [ ( "known", encodeCounts (byName (List.map .name side.hand.known)) ), ( "unknownCount", Encode.int side.hand.unknown ) ] )
    , ( "board", encodeCounts (byName board) )
    , ( "discard", encodeCounts (byName (List.map .name side.discard)) )
    ]
        ++ (case input.position.stadium of
                Just st ->
                    if st.player == side.player then
                        [ ( "stadium", encodeCounts (byName (List.map .name (st.card :: st.otherHalves))) ) ]

                    else
                        []

                Nothing ->
                    []
           )
        ++ (if decklistGiven then
                [ ( "unseenCopies", encodeCounts unseen ) ]
                    ++ (if List.isEmpty knownInDeck then
                            []

                        else
                            [ ( "knownInDeck", encodeCounts knownInDeck ) ]
                       )

            else
                []
           )
        ++ [ ( "facts", Encode.object facts )
           , ( "warnings", Encode.list Encode.string p.warnings )
           ]


{-| The side the odds are about: `blue`, a player's name, or by default the recorder (red). -}
chosenSide : Position -> Maybe String -> Position.Side
chosenSide position player =
    case player of
        Just p ->
            if p == "blue" || p == position.blue.player then
                position.blue

            else
                position.red

        Nothing ->
            position.red
