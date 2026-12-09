module Chain exposing (Action(..), Block, Condition, Decision, End(..), Event, Place(..), Region, Result_, Situation, Zone(..), maxStates, maxTransitions, run)

{-| Odds for a CHAIN of events, where what an earlier event does changes what happens next.

The chain is a small model of the game state, and an event is a list of plain state changes. A card's text is translated
into those changes by whoever reads it (the model); nothing here knows any card.

The deck is a stack. The cards a player has not seen (see `Odds`) are in it in random order, except for the blocks the chain
itself puts on the top or the bottom: a block is a set of cards in a random order among themselves (a single card is a block
of one). So "put 3 cards on the bottom" is remembered: the draws that follow take the unknown middle first, and reaching the
bottom gives those 3 cards. A shuffle forgets all of it.

Places: the hand, the board (in play), the discard pile, the deck (searched, or shuffled into), its top and its bottom, and the
`revealed` cards, which are the ones just looked at and not yet placed.

State changes (`Action`):

  - `Reveal end n`: look at the top (or bottom) n cards of the deck. They are random, as in a draw, or known where the chain put
    them. They wait in the revealed place.
  - `Move`: one card named by one of `names` (in order of preference) from a place to another, `count` times. From the deck it is
    a search: found unless every copy left is a Prize card (a copy in a known block is found for certain).
  - `Rest place`: everything still revealed goes to the place (on top, on the bottom, shuffled in, hand, board, discard).
  - `Shuffle`: the known blocks of the deck dissolve into it.
  - `ShuffleHand`: the whole hand goes into the deck at random places (Judge, Lillie's Determination, Unfair Stamp) and the deck is
    shuffled, so the known blocks dissolve too. Cards drawn afterwards can be any of them again; they are never Prize cards.
  - `Prize n`: n Prize cards (the ones the chain put there, or random unknown ones) are turned over (they become revealed, like a draw; `Rest` or `Move` then puts them somewhere). They are random cards
    of the unseen pool that are not known to be in the deck.
  - `DiscardAny n`: n other cards leave the hand (assumed to be ones the goal does not care about).

Revealed cards left at the end of an event go back on top.

Then the probability of what the end state looks like, including "is this card among the top or bottom k cards of the deck".
It is exact, not a simulation, over the few card names the chain cares about.

Assumption: the Prize cards are a uniformly random part of the unseen pool. After a search found a card that is slightly off.

-}

import Dict exposing (Dict)


type Place
    = PRevealed
    | PHand
    | PBoard
    | PDiscard
    | PDeck
    | PTop
    | PBottom
    | PPrize


type End
    = FromTop
    | FromBottom


type Action
    = Reveal End Int
    | Move { names : List String, count : Int, from : Place, to : Place }
    | Rest Place
    | Shuffle
    | ShuffleHand
    | Prize Int
    | DiscardAny Int
    | -- Keep what is revealed for the next event instead of putting it back, and note that a pick is pending. The first half
      -- of "look at the top cards, then CHOOSE one of these": the options are events that need `Pending` and start with `Release`.
      Hold
    | Release


type Zone
    = InHand
    | OnBoard
    | MovedIn
    | Everywhere
    | NotUsed
    | InDiscard
    | TopOf
    | BottomOf
    | Stacked
    | HandSizeZ
    | -- 1 while a `Hold` waits for its pick, else 0.
      Pending
    | -- Copies among the cards just looked at and not placed yet.
      InRevealed


{-| At least `atLeast` (and at most `atMost`) copies, among cards named by any of `names` (name keys), in a zone:
the hand, the board (what the position already has plus what the chain put there), `MovedIn` (only what the chain put on the
board), `Everywhere` (hand plus moved in), `NotUsed` (that minus copies used up), the discard pile, or, for goals only, among the top
or bottom `depth` cards of the deck. `HandSizeZ` is the number of cards in the hand (names are ignored).
-}
type alias Condition =
    { names : List String
    , atLeast : Int
    , atMost : Maybe Int
    , zone : Zone
    , depth : Int
    }


type alias Event =
    { label : String
    , when : List Condition
    , -- A copy of one of these (name keys) is used up each time the event fires; it needs one unused.
      consumes : List String
    , actions : List Action
    , -- A choice: the player plays it or not, whichever is better for the first goal given what they know.
      optional : Bool
    , -- Happens at most once (events with the same label share the mark): "Roar once per Pokémon", or one of several orders.
      once : Bool
    , -- Turn limits the event uses up: "supporter" (one Supporter per turn) and "attach" (one Energy attachment per turn). Events
      -- that use the same one never both happen.
      slots : List String
    }


{-| Cards in a random order among themselves: tracked copies by name key, and `other` cards of no interest.
-}
type alias Block =
    { counts : Dict String Int
    , other : Int
    , -- Cards of the block not told yet: each is a random card of the unseen pool.
      hidden : Int
    , -- A stretch known only in part, positions counted from the block's near end (the deck end it lies at):
      -- `obls`: (name, depth) the card is among the first `depth` cards; `forbids`: (name, depth) none of the first `depth` is that name.
      obls : List ( String, Int )
    , forbids : List ( String, Int )
    }


type alias State =
    { hand : Dict String Int
    , board : Dict String Int
    , discard : Dict String Int
    , revealed : Dict String Int
    , revealedOther : Int
    , top : List Block
    , bottom : List Block
    , -- Copies of each name key (and cards in all) that left the unknown middle of the deck.
      gone : Dict String Int
    , goneTotal : Int
    , -- Cards known to be in the deck at random places (facts given, and cards put back into the deck): never Prize cards.
      sure : Block
    , prizesTaken : Int
    , -- Cards in the Prize zone whose identity the chain knows (put there by an action). The others are `env.prizes - prizesTaken`.
      prized : Block
    , used : Dict String Int
    , handSize : Int
    }


type alias Env =
    { tracked : List String
    , unseen : Dict String Int
    , pool : Int
    , prizes : Int
    , board0 : Dict String Int
    , labels : Dict String String
    }


type alias Result_ =
    { fired : List Float
    , goals : List Float
    , expected : List Float
    , states : Int
    , totalStates : Int
    , totalTransitions : Int
    , decisions : List Decision
    }



-- SMALL HELPERS


choose : Int -> Int -> Float
choose n k =
    if k < 0 || k > n then
        0

    else
        let
            small =
                min k (n - k)
        in
        List.foldl (\i result -> result * toFloat (n - small + i) / toFloat i) 1 (List.range 1 small)


get : String -> Dict String Int -> Int
get key dict =
    Dict.get key dict |> Maybe.withDefault 0


bump : String -> Int -> Dict String Int -> Dict String Int
bump key by dict =
    Dict.insert key (get key dict + by) dict


addCounts : Dict String Int -> Dict String Int -> Dict String Int
addCounts extra base =
    Dict.foldl (\k c acc -> bump k c acc) base extra


blockSize : Block -> Int
blockSize b =
    b.hidden + List.length b.obls + b.other + Dict.foldl (\_ c total -> total + c) 0 b.counts


replaceAt : Int -> a -> List a -> List a
replaceAt index value list =
    List.indexedMap
        (\i x ->
            if i == index then
                value

            else
                x
        )
        list


nth : Int -> List a -> Maybe a
nth index list =
    List.drop index list |> List.head


blockKey : List String -> Block -> String
blockKey tracked b =
    String.join "," (List.map (\k -> String.fromInt (get k b.counts)) tracked) ++ "/" ++ String.fromInt b.other ++ "?" ++ String.fromInt b.hidden ++ String.join "," (List.map (\( n, d ) -> n ++ "@" ++ String.fromInt d) b.obls) ++ "!" ++ String.join "," (List.map (\( n, d ) -> n ++ "@" ++ String.fromInt d) b.forbids)


onceKey : Event -> String
onceKey event =
    "#" ++ event.label


pendingKey : String
pendingKey =
    "#@pending"


onceMarks : Dict String Int -> String
onceMarks used =
    used |> Dict.toList |> List.filter (\( k, _ ) -> String.startsWith "#" k) |> List.map (\( k, v ) -> k ++ String.fromInt v) |> String.join ","


stateKey : List String -> State -> String
stateKey tracked s =
    let
        part dict =
            String.join "," (List.map (\k -> String.fromInt (get k dict)) tracked)

        blocks bs =
            String.join ";" (List.map (blockKey tracked) bs)
    in
    String.join "|"
        [ part s.revealed ++ "~" ++ String.fromInt s.revealedOther, part s.hand, part s.board, part s.discard, part s.gone, part s.used, onceMarks s.used, String.fromInt s.goneTotal, String.fromInt s.handSize, blockKey tracked s.sure, String.fromInt s.prizesTaken, blockKey tracked s.prized, blocks s.top, blocks s.bottom ]



-- THE DECK


{-| The unknown middle of the deck (with the Prize cards, which are not told apart from it).
-}
middle : Env -> State -> Block
middle env s =
    let
        counts =
            List.foldl (\k d -> Dict.insert k (max 0 (get k env.unseen - get k s.gone)) d) Dict.empty env.tracked
    in
    { counts = counts
    , other = max 0 (env.pool - s.goneTotal - List.sum (Dict.values counts))
    , hidden = 0
    , obls = []
    , forbids = []
    }


{-| Every way `n` cards can leave a block: what is taken, what is left, and the probability.
-}
takeBlock : Env -> Block -> Int -> List ( Block, Block, Float )
takeBlock env block n =
    let
        keys =
            List.map (\k -> ( k, get k block.counts )) env.tracked

        go remaining left =
            case remaining of
                [] ->
                    if left <= block.other then
                        [ ( Dict.empty, left, choose block.other left ) ]

                    else
                        []

                ( key, have ) :: rest ->
                    List.range 0 (min left have)
                        |> List.concatMap
                            (\c ->
                                go rest (left - c)
                                    |> List.map (\( d, o, w ) -> ( Dict.insert key c d, o, w * choose have c ))
                            )

        total =
            choose (blockSize block) n
    in
    go keys n
        |> List.map
            (\( taken, other, w ) ->
                ( { counts = taken, other = other, hidden = 0, obls = [], forbids = [] }
                , { counts = Dict.map (\k c -> c - get k taken) block.counts, other = block.other - other, hidden = block.hidden, obls = block.obls, forbids = block.forbids }
                , w / total
                )
            )


type Slot
    = InTop Int
    | Mid
    | InBottom Int


slotsFor : End -> State -> List Slot
slotsFor end s =
    let
        fromTop =
            List.indexedMap (\i _ -> InTop i) s.top ++ [ Mid ] ++ List.indexedMap (\i _ -> InBottom i) s.bottom
    in
    case end of
        FromTop ->
            fromTop

        FromBottom ->
            List.reverse fromTop


blockAt : Env -> State -> Slot -> Block
blockAt env s slot =
    case slot of
        InTop i ->
            nth i s.top |> Maybe.withDefault { counts = Dict.empty, other = 0, hidden = 0, obls = [], forbids = [] }

        Mid ->
            middle env s

        InBottom i ->
            nth i s.bottom |> Maybe.withDefault { counts = Dict.empty, other = 0, hidden = 0, obls = [], forbids = [] }


{-| The cards taken from a slot are now revealed; the block keeps what is left.
-}
takeFrom : Slot -> Block -> Block -> State -> State
takeFrom slot taken remainder s =
    let
        revealedNow =
            { s | revealed = addCounts taken.counts s.revealed, revealedOther = s.revealedOther + taken.other }
    in
    case slot of
        InTop i ->
            { revealedNow | top = replaceAt i remainder s.top }

        Mid ->
            { revealedNow | gone = addCounts taken.counts s.gone, goneTotal = s.goneTotal + blockSize taken }

        InBottom i ->
            { revealedNow | bottom = replaceAt i remainder s.bottom }


{-| How many Prize cards there are still (the unknown ones).
-}
prizesNow : Env -> State -> Int
prizesNow env s =
    max 0 (env.prizes - s.prizesTaken)


{-| Cards in known stretches of the deck that are still to be told.
-}
hiddenTotal : State -> Int
hiddenTotal s =
    List.sum (List.map .hidden (s.top ++ s.bottom))


{-| The cards of the deck middle that are not known: drawn from the unseen pool together with the Prize cards.
-}
deckOthers : Env -> State -> Int
deckOthers env s =
    max 0 (env.pool - s.goneTotal - prizesNow env s - hiddenTotal s)


slotSize : Env -> State -> Slot -> Int
slotSize env s slot =
    case slot of
        Mid ->
            deckOthers env s + blockSize s.sure

        _ ->
            blockSize (blockAt env s slot)


{-| `m` cards leave a slot and are revealed. In the middle some of them may come from the cards known to be in the deck; the rest
are a uniform part of the unseen pool (which the Prize cards share), so a card known to be in the deck is never a Prize card.
-}
takeSlot : Env -> End -> Slot -> Int -> State -> List ( State, Float )
takeSlot env end slot m s =
    case slot of
        Mid ->
            let
                sureSize =
                    blockSize s.sure

                others =
                    deckOthers env s

                total =
                    choose (others + sureSize) m
            in
            List.range 0 (min m sureSize)
                |> List.concatMap
                    (\j ->
                        let
                            weight =
                                choose sureSize j * choose others (m - j) / total
                        in
                        if weight <= 0 || m - j > others then
                            []

                        else
                            takeBlock env s.sure j
                                |> List.concatMap
                                    (\( fromSure, sureLeft, w1 ) ->
                                        takeBlock env (middle env s) (m - j)
                                            |> List.map
                                                (\( fromPool, _, w2 ) ->
                                                    ( { s
                                                        | sure = sureLeft
                                                        , revealed = addCounts fromPool.counts (addCounts fromSure.counts s.revealed)
                                                        , revealedOther = s.revealedOther + fromSure.other + fromPool.other
                                                        , gone = addCounts fromPool.counts s.gone
                                                        , goneTotal = s.goneTotal + blockSize fromPool
                                                      }
                                                    , weight * w1 * w2
                                                    )
                                                )
                                    )
                    )

        _ ->
            let
                block =
                    blockAt env s slot

                -- Is the card drawn from the end the block's positions are counted from?
                near =
                    case slot of
                        InBottom _ ->
                            end == FromBottom

                        _ ->
                            end == FromTop
            in
            if not (List.isEmpty block.obls) || not (List.isEmpty block.forbids) then
                takeRegion env near block m s
                    |> List.map (\t -> ( takeFrom slot t.got t.remainder t.state, t.weight ))

            else if block.hidden == 0 then
                takeBlock env block m
                    |> List.map (\( taken, remainder, w ) -> ( takeFrom slot taken remainder s, w ))

            else
                let
                    knownBlock =
                        { block | hidden = 0 }

                    knownSize =
                        blockSize knownBlock

                    total =
                        choose (knownSize + block.hidden) m
                in
                List.range 0 (min m block.hidden)
                    |> List.concatMap
                        (\j ->
                            let
                                weight =
                                    choose block.hidden j * choose knownSize (m - j) / total
                            in
                            if weight <= 0 || m - j > knownSize then
                                []

                            else
                                takeBlock env knownBlock (m - j)
                                    |> List.concatMap
                                        (\( fromKnown, knownRest, w1 ) ->
                                            takeBlock env (middle env s) j
                                                |> List.map
                                                    (\( fromPool, _, w2 ) ->
                                                        let
                                                            opened =
                                                                takeFrom slot (mergeBlock fromKnown fromPool) { knownRest | hidden = block.hidden - j } s
                                                        in
                                                        ( { opened | gone = addCounts fromPool.counts opened.gone, goneTotal = opened.goneTotal + blockSize fromPool }
                                                        , weight * w1 * w2
                                                        )
                                                    )
                                        )
                        )



-- REGIONS: a stretch of the deck known only through facts like "X is among its first 3 cards"


type alias Zone_ =
    { low : Int, high : Int }


type alias Outcome =
    { taken : List ( String, Int )
    , free : List ( Int, Int )
    , weight : Float
    }


type alias Taken =
    { got : Block
    , remainder : Block
    , state : State
    , weight : Float
    }


{-| The positions (1 = the near end) are cut into zones at every depth the facts and the draw mention, so each fact allows or
forbids a whole zone.
-}
regionZones : Block -> Int -> Int -> List Zone_
regionZones block size cut =
    let
        clip d =
            max 0 (min size d)

        bounds =
            [ 0, size, cut ]
                ++ List.concatMap (\( k, d ) -> [ clip (forbidDepth block k), clip d ]) block.obls
                ++ List.map (\( _, d ) -> clip d) block.forbids
                |> List.sort
                |> List.foldl
                    (\b acc ->
                        if List.member b acc then
                            acc

                        else
                            acc ++ [ b ]
                    )
                    []
    in
    List.map2 (\lo hi -> { low = lo, high = hi }) bounds (List.drop 1 bounds)


forbidDepth : Block -> String -> Int
forbidDepth block k =
    block.forbids |> List.filter (\( n, _ ) -> n == k) |> List.map Tuple.second |> List.maximum |> Maybe.withDefault 0


{-| Every way to put the obligations into the zones they allow, with the number of placements (the cards of a zone are in a random
order). Each way says which zone every obligation is in and how many obligations each zone holds.
-}
placements : Block -> Int -> List Zone_ -> List ( List ( ( String, Int ), Int ), Dict Int Int, Float )
placements block size zones =
    let
        clip d =
            max 0 (min size d)

        go remaining counts weight =
            case remaining of
                [] ->
                    [ ( [], counts, weight ) ]

                ( k, d ) :: rest ->
                    List.indexedMap Tuple.pair zones
                        |> List.filter (\( _, z ) -> z.low >= clip (forbidDepth block k) && z.high <= clip d)
                        |> List.concatMap
                            (\( zi, z ) ->
                                let
                                    used =
                                        Dict.get zi counts |> Maybe.withDefault 0

                                    room =
                                        z.high - z.low - used
                                in
                                if room <= 0 then
                                    []

                                else
                                    go rest (Dict.insert zi (used + 1) counts) (weight * toFloat room)
                                        |> List.map (\( zs, c, w ) -> ( ( ( k, d ), zi ) :: zs, c, w ))
                            )
    in
    go block.obls Dict.empty 1


{-| `m` cards leave a block known through facts: what was taken, what is left of the block, the state (the free cards come from
the unseen pool) and the probability.
-}
takeRegion : Env -> Bool -> Block -> Int -> State -> List Taken
takeRegion env near block m0 s =
    let
        size =
            blockSize block

        m =
            min m0 size

        cut =
            if near then
                m

            else
                size - m

        zones =
            regionZones block size cut

        inDrawZone z =
            if near then
                z.high <= cut

            else
                z.low >= cut

        all =
            placements block size zones

        total =
            List.sum (List.map (\( _, _, w ) -> w) all)

        -- Merge the ways that give the same obligations drawn and the same number of free cards in each drawn zone.
        merged =
            all
                |> List.map
                    (\( placed, counts, weight ) ->
                        { taken = placed |> List.filter (\( _, zi ) -> List.drop zi zones |> List.head |> Maybe.map inDrawZone |> Maybe.withDefault False) |> List.map Tuple.first
                        , free =
                            zones
                                |> List.indexedMap Tuple.pair
                                |> List.filter (\( _, z ) -> inDrawZone z)
                                |> List.map (\( zi, z ) -> ( z.high - z.low - (Dict.get zi counts |> Maybe.withDefault 0), z.high ))
                        , weight = weight
                        }
                    )
                |> List.foldl
                    (\o acc ->
                        let
                            same x =
                                List.sort x.taken == List.sort o.taken && x.free == o.free
                        in
                        if List.any same acc then
                            List.map
                                (\x ->
                                    if same x then
                                        { x | weight = x.weight + o.weight }

                                    else
                                        x
                                )
                                acc

                        else
                            acc ++ [ o ]
                    )
                    []

        shift d =
            if near then
                d - m

            else
                min d (size - m)

        zonesForbid upper =
            block.forbids |> List.filter (\( _, d ) -> upper <= d) |> List.map Tuple.first

        resolve zonesLeft got st p =
            case zonesLeft of
                [] ->
                    [ ( got, st, p ) ]

                ( count, upper ) :: rest ->
                    if count <= 0 then
                        resolve rest got st p

                    else
                        let
                            mid =
                                middle env st

                            free =
                                { mid | counts = Dict.filter (\k _ -> not (List.member k (zonesForbid upper))) mid.counts }
                        in
                        takeBlock env free count
                            |> List.concatMap
                                (\( fromPool, _, w2 ) ->
                                    resolve rest
                                        (mergeBlock got fromPool)
                                        { st | gone = addCounts fromPool.counts st.gone, goneTotal = st.goneTotal + blockSize fromPool }
                                        (p * w2)
                                )
    in
    if total <= 0 || m <= 0 then
        []

    else
        merged
            |> List.concatMap
                (\o ->
                    let
                        left =
                            List.foldl removeFirst block.obls o.taken

                        remainder =
                            { block
                                | obls = List.map (\( k, d ) -> ( k, max 1 (shift d) )) left
                                , forbids = block.forbids |> List.map (\( k, d ) -> ( k, shift d )) |> List.filter (\( _, d ) -> d > 0)
                                , hidden = block.hidden - List.sum (List.map Tuple.first o.free)
                            }

                        known =
                            List.foldl (\( k, _ ) acc -> mergeBlock acc (singleOrOther env k)) (plainBlock Dict.empty 0) o.taken
                    in
                    resolve o.free known s (o.weight / total)
                        |> List.map (\( got, st, p ) -> { got = got, remainder = remainder, state = st, weight = p })
                )


plainBlock : Dict String Int -> Int -> Block
plainBlock counts other =
    { counts = counts, other = other, hidden = 0, obls = [], forbids = [] }


removeFirst : a -> List a -> List a
removeFirst x list =
    case list of
        [] ->
            []

        y :: rest ->
            if x == y then
                rest

            else
                y :: removeFirst x rest


singleOrOther : Env -> String -> Block
singleOrOther env k =
    if List.member k env.tracked then
        { counts = Dict.singleton k 1, other = 0, hidden = 0, obls = [], forbids = [] }

    else
        { counts = Dict.empty, other = 1, hidden = 0, obls = [], forbids = [] }


nonEmpty : List Block -> List Block
nonEmpty =
    List.filter (\b -> blockSize b > 0)


{-| Look at `n` cards from one end of the deck. Where the end has known blocks, those come first.
-}
reveal : Env -> End -> Int -> State -> List ( State, Float )
reveal env end n start =
    let
        go slots left ( s, p ) =
            case slots of
                _ :: _ ->
                    if left <= 0 then
                        [ ( s, p ) ]

                    else
                        case slots of
                            slot :: rest ->
                                let
                                    m =
                                        min left (slotSize env s slot)
                                in
                                if m <= 0 then
                                    go rest left ( s, p )

                                else
                                    takeSlot env end slot m s
                                        |> List.concatMap (\( s2, w ) -> go rest (left - m) ( s2, p * w ))

                            [] ->
                                [ ( s, p ) ]

                [] ->
                    [ ( s, p ) ]
    in
    go (slotsFor end start) n ( start, 1 )
        |> List.map (\( s, p ) -> ( { s | top = nonEmpty s.top, bottom = nonEmpty s.bottom }, p ))



-- PLACES


{-| A block of cards arrives in a place.
-}
place : Place -> Block -> State -> State
place to b s =
    case to of
        PHand ->
            { s | hand = addCounts b.counts s.hand, handSize = s.handSize + blockSize b }

        PBoard ->
            { s | board = addCounts b.counts s.board }

        PDiscard ->
            { s | discard = addCounts b.counts s.discard }

        PRevealed ->
            { s | revealed = addCounts b.counts s.revealed, revealedOther = s.revealedOther + b.other }

        PTop ->
            if blockSize b > 0 then
                { s | top = b :: s.top }

            else
                s

        PBottom ->
            if blockSize b > 0 then
                { s | bottom = s.bottom ++ [ b ] }

            else
                s

        PDeck ->
            { s | sure = mergeBlock b s.sure }

        PPrize ->
            { s | prized = mergeBlock b s.prized }


{-| One copy of a card leaves a place that holds it, if it does.
-}
takeToken : Place -> String -> State -> Maybe State
takeToken from k s =
    let
        less dict =
            if get k dict > 0 then
                Just (bump k -1 dict)

            else
                Nothing
    in
    case from of
        PHand ->
            less s.hand |> Maybe.map (\d -> { s | hand = d, handSize = s.handSize - 1 })

        PBoard ->
            less s.board |> Maybe.map (\d -> { s | board = d })

        PDiscard ->
            less s.discard |> Maybe.map (\d -> { s | discard = d })

        PRevealed ->
            less s.revealed |> Maybe.map (\d -> { s | revealed = d })

        PPrize ->
            less s.prized.counts |> Maybe.map (\d -> { s | prized = { counts = d, other = s.prized.other, hidden = 0, obls = [], forbids = [] } })

        _ ->
            Nothing


oblCounts : Block -> Dict String Int
oblCounts b =
    List.foldl (\( n, _ ) acc -> bump n 1 acc) Dict.empty b.obls


mergeBlock : Block -> Block -> Block
mergeBlock a b =
    { counts = addCounts (oblCounts b) (addCounts (oblCounts a) (addCounts a.counts b.counts)) |> (\d -> d), other = a.other + b.other, hidden = 0, obls = [], forbids = [] }


single : String -> Block
single k =
    { counts = Dict.singleton k 1, other = 0, hidden = 0, obls = [], forbids = [] }


{-| A chosen card from the deck: a known block gives it for certain, the unknown middle unless every copy is a Prize card.

A card taken out of a stretch known through facts (`obls`) leaves the depths of the other facts as they were. That is exact only if the
deck is shuffled afterwards, which drops those facts. Every search effect seen so far shuffles, but that is an assumption: a search
without a shuffle would make the remaining depths slightly off.

-}
search : Env -> List String -> Place -> ( State, Float ) -> List ( State, Float )
search env names to ( s, p ) =
    let
        contains block k =
            get k block.counts > 0 || List.any (\( n, _ ) -> n == k) block.obls

        known =
            names
                |> List.filterMap
                    (\k ->
                        case List.filter (\i -> nth i s.top |> Maybe.map (\b -> contains b k) |> Maybe.withDefault False) (List.range 0 (List.length s.top - 1)) of
                            i :: _ ->
                                Just ( k, InTop i )

                            [] ->
                                case List.filter (\i -> nth i s.bottom |> Maybe.map (\b -> contains b k) |> Maybe.withDefault False) (List.range 0 (List.length s.bottom - 1)) of
                                    i :: _ ->
                                        Just ( k, InBottom i )

                                    [] ->
                                        Nothing
                    )
                |> List.head
    in
    case known of
        Just ( k, slot ) ->
            let
                block =
                    blockAt env s slot

                shrunk =
                    if get k block.counts > 0 then
                        { block | counts = bump k -1 block.counts }

                    else
                        { block | obls = removeFirst (block.obls |> List.filter (\( n, _ ) -> n == k) |> List.head |> Maybe.withDefault ( k, 0 )) block.obls }

                without =
                    case slot of
                        InTop i ->
                            { s | top = nonEmpty (replaceAt i shrunk s.top) }

                        InBottom i ->
                            { s | bottom = nonEmpty (replaceAt i shrunk s.bottom) }

                        Mid ->
                            s
            in
            [ ( place to (single k) without, p ) ]

        Nothing ->
            case names |> List.filter (\k -> get k s.sure.counts > 0) |> List.head of
                Just k ->
                    [ ( place to (single k) { s | sure = { counts = bump k -1 s.sure.counts, other = s.sure.other, hidden = 0, obls = [], forbids = [] } }, p ) ]

                Nothing ->
                    searchMiddle env names to ( s, p )


{-| A card from the unknown part of the deck: found unless every copy left is a Prize card.
-}
searchMiddle : Env -> List String -> Place -> ( State, Float ) -> List ( State, Float )
searchMiddle env names to ( s, p ) =
    let
        mid =
            middle env s

        present =
            names |> List.filter (\k -> get k mid.counts > 0)

        copies =
            present |> List.map (\k -> get k mid.counts) |> List.sum

        poolLeft =
            env.pool - s.goneTotal

        allPrized =
            if copies == 0 then
                1

            else if copies > prizesNow env s then
                0

            else
                choose (prizesNow env s) copies / choose poolLeft copies
    in
    case present of
        [] ->
            [ ( s, p ) ]

        k :: _ ->
            [ ( place to (single k) { s | gone = bump k 1 s.gone, goneTotal = s.goneTotal + 1 }, p * (1 - allPrized) )
            , ( s, p * allPrized )
            ]
                |> List.filter (\( _, q ) -> q > 0)


{-| Move one card from a place to another; if no card is there, nothing happens.
-}
moveOne : Env -> List String -> Place -> Place -> ( State, Float ) -> List ( State, Float )
moveOne env names from to ( s, p ) =
    case from of
        PDeck ->
            search env names to ( s, p )

        _ ->
            case names |> List.filterMap (\k -> takeToken from k s |> Maybe.map (\without -> ( k, without ))) |> List.head of
                Just ( k, without ) ->
                    [ ( place to (single k) without, p ) ]

                Nothing ->
                    [ ( s, p ) ]


runAction : Env -> Action -> List ( State, Float ) -> List ( State, Float )
runAction env action branches =
    case action of
        Reveal end n ->
            branches |> List.concatMap (\( s, p ) -> reveal env end n s |> List.map (\( s2, w ) -> ( s2, p * w )))

        Move m ->
            List.foldl (\_ acc -> List.concatMap (moveOne env m.names m.from m.to) acc) branches (List.range 1 (max 1 m.count))

        Rest to ->
            branches
                |> List.map
                    (\( s, p ) ->
                        ( place to { counts = s.revealed, other = s.revealedOther, hidden = 0, obls = [], forbids = [] } { s | revealed = Dict.empty, revealedOther = 0 }, p )
                    )

        Shuffle ->
            branches
                |> List.map
                    (\( s, p ) ->
                        let
                            blocks =
                                s.top ++ s.bottom
                        in
                        ( { s | top = [], bottom = [], sure = List.foldl mergeBlock s.sure blocks }, p )
                    )

        ShuffleHand ->
            branches
                |> List.map
                    (\( s, p ) ->
                        let
                            others =
                                max 0 (s.handSize - List.sum (Dict.values s.hand))

                            returned =
                                { counts = s.hand, other = others, hidden = 0, obls = [], forbids = [] }
                        in
                        ( { s
                            | hand = Dict.empty
                            , handSize = 0
                            , top = []
                            , bottom = []
                            , sure = List.foldl mergeBlock (mergeBlock returned s.sure) (s.top ++ s.bottom)
                          }
                        , p
                        )
                    )

        Prize n ->
            branches
                |> List.concatMap
                    (\( s, p ) ->
                        let
                            unknownLeft =
                                min (prizesNow env s) (blockSize (middle env s))

                            knownSize =
                                blockSize s.prized

                            m =
                                min n (unknownLeft + knownSize)

                            total =
                                choose (unknownLeft + knownSize) m
                        in
                        if m <= 0 then
                            [ ( s, p ) ]

                        else
                            List.range 0 (min m knownSize)
                                |> List.concatMap
                                    (\j ->
                                        let
                                            weight =
                                                choose knownSize j * choose unknownLeft (m - j) / total
                                        in
                                        if weight <= 0 then
                                            []

                                        else
                                            takeBlock env s.prized j
                                                |> List.concatMap
                                                    (\( fromKnown, knownRest, w1 ) ->
                                                        takeBlock env (middle env s) (m - j)
                                                            |> List.map
                                                                (\( fromPool, _, w2 ) ->
                                                                    ( { s
                                                                        | prized = knownRest
                                                                        , revealed = addCounts fromPool.counts (addCounts fromKnown.counts s.revealed)
                                                                        , revealedOther = s.revealedOther + fromKnown.other + fromPool.other
                                                                        , gone = addCounts fromPool.counts s.gone
                                                                        , goneTotal = s.goneTotal + blockSize fromPool
                                                                        , prizesTaken = s.prizesTaken + (m - j)
                                                                      }
                                                                    , p * weight * w1 * w2
                                                                    )
                                                                )
                                                    )
                                    )
                    )

        DiscardAny n ->
            branches |> List.map (\( s, p ) -> ( { s | handSize = max 0 (s.handSize - n) }, p ))

        Hold ->
            branches |> List.map (\( s, p ) -> ( { s | used = Dict.insert pendingKey 1 s.used }, p ))

        Release ->
            branches |> List.map (\( s, p ) -> ( { s | used = Dict.remove pendingKey s.used }, p ))



-- CONDITIONS


zoneCount : Env -> Zone -> String -> State -> Int
zoneCount env zone k s =
    case zone of
        InHand ->
            get k s.hand

        OnBoard ->
            get k s.board

        MovedIn ->
            get k s.board - get k env.board0

        Everywhere ->
            get k s.hand + get k s.board - get k env.board0

        NotUsed ->
            get k s.hand + get k s.board - get k env.board0 - get k s.used

        InDiscard ->
            get k s.discard

        Pending ->
            get pendingKey s.used

        InRevealed ->
            get k s.revealed

        Stacked ->
            List.sum (List.map (\b -> get k b.counts) (s.top ++ s.bottom))

        _ ->
            0


inRange : Condition -> Int -> Bool
inRange c n =
    n >= c.atLeast && (c.atMost |> Maybe.map (\m -> n <= m) |> Maybe.withDefault True)


isDeckZone : Zone -> Bool
isDeckZone zone =
    zone == TopOf || zone == BottomOf


amount : Env -> Condition -> State -> Int
amount env c s =
    case c.zone of
        HandSizeZ ->
            s.handSize

        Pending ->
            get pendingKey s.used

        _ ->
            c.names |> List.map (\k -> zoneCount env c.zone k s) |> List.sum


holds : Env -> State -> Condition -> Bool
holds env s c =
    inRange c (amount env c s)


{-| How likely a goal holds in a state, and how many copies are expected: 0 or 1 for the zones the state knows, a chance for
the top or bottom of the deck, where the cards are random.
-}
goalIn : Env -> Condition -> State -> ( Float, Float )
goalIn env c s =
    if isDeckZone c.zone then
        let
            end =
                if c.zone == TopOf then
                    FromTop

                else
                    FromBottom
        in
        reveal env end c.depth { s | revealed = Dict.empty, revealedOther = 0 }
            |> List.foldl
                (\( looked, w ) ( prob, exp ) ->
                    let
                        n =
                            c.names |> List.map (\k -> get k looked.revealed) |> List.sum
                    in
                    ( prob
                        + (if inRange c n then
                            w

                           else
                            0
                          )
                    , exp + w * toFloat n
                    )
                )
                ( 0, 0 )

    else
        let
            v =
                amount env c s
        in
        ( if inRange c v then
            1

          else
            0
        , toFloat v
        )



-- RUNNING


type alias Situation =
    { text : String
    , probability : Float
    , play : Bool
    , ifPlayed : Float
    , ifSkipped : Float
    , -- Every action that could be played in this situation (this event and the later optional ones, which can be played
      -- instead by skipping the ones between), with the chance of success after playing it.
      options : List ( String, Float )
    }


{-| For an `optional` event: the situations it came up in, and whether playing it is better.
-}
type alias Decision =
    { event : Int
    , label : String
    , situations : List Situation
    }


type alias Transition =
    { canFire : Bool
    , optional : Bool
    , outcomes : List ( String, Float )
    }


pickUnused : Env -> List String -> State -> Maybe String
pickUnused env ks s =
    ks |> List.filter (\k -> zoneCount env NotUsed k s >= 1) |> List.head


canFire : Env -> Event -> State -> Bool
canFire env event s =
    List.all (holds env s) event.when
        && (List.isEmpty event.consumes || pickUnused env event.consumes s /= Nothing)
        && (not event.once || get (onceKey event) s.used == 0)
        && List.all (\slot -> get (slotKey slot) s.used == 0) event.slots


slotKey : String -> String
slotKey slot =
    "#slot:" ++ slot


spend : Env -> Event -> State -> State
spend env event s =
    let
        marked =
            List.foldl (\slot acc -> { acc | used = bump (slotKey slot) 1 acc.used })
                (if event.once then
                    { s | used = bump (onceKey event) 1 s.used }

                 else
                    s
                )
                event.slots
    in
    case pickUnused env event.consumes marked of
        Just k ->
            { marked | used = bump k 1 marked.used }

        Nothing ->
            marked


{-| Cards looked at and not placed go back on top.
-}
finish : List ( State, Float ) -> List ( State, Float )
finish branches =
    branches
        |> List.map
            (\( s, p ) ->
                if (Dict.isEmpty s.revealed && s.revealedOther == 0) || get pendingKey s.used > 0 then
                    ( s, p )

                else
                    ( place PTop { counts = s.revealed, other = s.revealedOther, hidden = 0, obls = [], forbids = [] } { s | revealed = Dict.empty, revealedOther = 0 }, p )
            )


mergeStates : Env -> List ( State, Float ) -> List ( State, Float )
mergeStates env pairs =
    pairs
        |> List.foldl
            (\( s, p ) acc ->
                let
                    key =
                        stateKey env.tracked s
                in
                case Dict.get key acc of
                    Just ( s0, p0 ) ->
                        Dict.insert key ( s0, p0 + p ) acc

                    Nothing ->
                        Dict.insert key ( s, p ) acc
            )
            Dict.empty
        |> Dict.values


{-| What playing the event does to a state: where it can end up, with what probability.
-}
fireOutcomes : Env -> Event -> State -> List ( State, Float )
fireOutcomes env event s =
    [ ( spend env event s, 1 ) ]
        |> (\begun -> List.foldl (runAction env) begun event.actions)
        |> finish
        |> mergeStates env


{-| What a player in this state can see, as a sentence.
-}
describe : Env -> State -> String
describe env s =
    let
        label k =
            Dict.get k env.labels |> Maybe.withDefault k

        counts dict =
            env.tracked
                |> List.filter (\k -> get k dict > 0)
                |> List.map (\k -> label k ++ " ×" ++ String.fromInt (get k dict))
                |> String.join ", "

        moved =
            Dict.map (\k c -> c - get k env.board0) s.board

        block b =
            let
                shown =
                    counts b.counts

                others =
                    if b.other > 0 then
                        [ String.fromInt b.other ++ " other" ]

                    else
                        []
            in
            "[" ++ String.join ", " (List.filter (\x -> x /= "") (shown :: others)) ++ "]"

        part name text =
            if text == "" || text == "[]" then
                Nothing

            else
                Just (name ++ " " ++ text)
    in
    [ part "just looked at:"
        (counts s.revealed
            ++ (if s.revealedOther > 0 then
                    ", " ++ String.fromInt s.revealedOther ++ " other"

                else
                    ""
               )
            |> (\t ->
                    if String.startsWith ", " t then
                        String.dropLeft 2 t

                    else
                        t
               )
        )
    , part "in hand:" (counts s.hand)
    , part "put on the board:" (counts (Dict.filter (\_ c -> c > 0) moved))
    , part "in discard:" (counts s.discard)
    , part "already played:" (s.used |> Dict.toList |> List.filter (\( k, v ) -> String.startsWith "#" k && not (String.startsWith "#@" k) && v > 0) |> List.map (\( k, _ ) -> String.dropLeft 1 k) |> String.join ", ")
    , part "known on top:" (String.join " " (List.map block s.top))
    , part "known on the bottom:" (String.join " " (List.map block s.bottom))
    ]
        |> List.filterMap identity
        |> String.join "; "
        |> (\text ->
                if text == "" then
                    "nothing special known"

                else
                    text
           )


{-| Facts about one end of the deck, as (name, depth) pairs counted from that end: `has`: a copy of the card is among the first
`depth` cards (one entry per copy); `forbid`: none of the first `depth` cards is that card. Any number of them, with any depths.
The other cards of the stretch are random cards of the unseen pool.
-}
type alias Region =
    { has : List ( String, Int ), forbid : List ( String, Int ) }


{-| The most states (summed over all layers) a chain may build before it gives up: past this the answer would take minutes and
gigabytes, so it stops early with a message instead of running out of memory.
-}
maxStates : Int
maxStates =
    5000000


{-| The most transitions (one per way an event can turn out, summed over all layers): memory grows with these as much as with the
states, and one wide reveal (a hand reset and 4 new cards) makes many per state. Stopped inside the layer, before it is built.
-}
maxTransitions : Int
maxTransitions =
    3000000


overflowMessage : Event -> Int -> Int -> Int -> String
overflowMessage event states transitions layerNumber =
    "Too many states: at event "
        ++ String.fromInt layerNumber
        ++ " (\""
        ++ event.label
        ++ "\") the chain already holds "
        ++ String.fromInt states
        ++ " states (limit "
        ++ String.fromInt maxStates
        ++ ") and "
        ++ String.fromInt transitions
        ++ " transitions (limit "
        ++ String.fromInt maxTransitions
        ++ "). Do not retry the same request. Split it: one call per question (the order; the playbook after a reveal; `cases` for the unknowns such as Prize configurations), put what is certain into in_play / hand / facts instead of events, replace a `choose` between equal options with one `A|B` move, merge actions that are always used together, and drop actions that cannot change the goal."


{-| `pool`: cards in the deck and Prize cards (what the unknown part of the deck is drawn from); `prizes` of them are Prize cards.
`unseen`: copies of each name key in it. `prized`: copies already in the Prize zone with known identity (not in `unseen`, `pool` or `prizes`; `Prize` can take them). `top`, `bottom`: name keys of cards known to be at the top / bottom of the deck, in order (they are in `unseen`; `pool` counts them). `sure`: copies of a name key that are known to be in the deck (also counted in `unseen`; never Prize cards). `hand`, `board`, `discard`: copies of each name key there now (the board is what is in play:
Pokémon, evolutions, attached cards); `handSize`: all cards in the hand. `labels`: how to show a name key.

Events marked `optional` are choices: the player plays them or not, whichever gives the first goal the better chance given what they
know at that point (the situations that came up are listed in `decisions`). All other events happen when their conditions hold.

-}
type alias Input =
    { pool : Int
    , prizes : Int
    , unseen : Dict String Int
    , sure : Dict String Int
    , prized : Dict String Int
    , top : List String
    , bottom : List String
    , topRegion : Region
    , bottomRegion : Region
    , hand : Dict String Int
    , board : Dict String Int
    , discard : Dict String Int
    , handSize : Int
    , labels : Dict String String
    , events : List Event
    , goals : List Condition
    }


{-| Names that are always asked about together (the same `A|B` lists, in conditions, goals, moves and consumed copies, and nowhere
else) cannot be told apart by anything in the chain, so they share one tracked name with the sum of their copies in every place.
This is exact, and frees names under the limit of 6. Returns the input with the names merged and, for the messages, the groups.
-}
mergeEquivalentNames : Input -> ( Input, List (List String) )
mergeEquivalentNames input =
    let
        names action =
            case action of
                Move m ->
                    m.names

                _ ->
                    []

        references =
            List.filter (\r -> not (List.isEmpty r))
                (List.map .names (List.filter (\c -> c.zone /= HandSizeZ) (List.concatMap .when input.events ++ input.goals))
                    ++ List.filter (\r -> not (List.isEmpty r)) (List.map .consumes input.events)
                    ++ List.concatMap (\e -> List.map names e.actions) input.events
                )

        -- Cards placed one by one, or required to be in a stretch of the deck, keep their own name. A card that only has to be
        -- ABSENT from a stretch ("no Stamp among the bottom 4") can be merged with another that has the same constraint.
        pinned =
            input.top ++ input.bottom ++ List.map Tuple.first (input.topRegion.has ++ input.bottomRegion.has)

        forbidDepths region k =
            region.forbid |> List.filter (\( n, _ ) -> n == k) |> List.map Tuple.second |> List.sort

        candidates =
            List.concat references
                |> List.foldl
                    (\k acc ->
                        if List.member k acc || List.member k pinned then
                            acc

                        else
                            acc ++ [ k ]
                    )
                    []

        signature k =
            ( List.indexedMap
                (\i r ->
                    if List.member k r then
                        Just i

                    else
                        Nothing
                )
                references
                |> List.filterMap identity
            , ( forbidDepths input.topRegion k, forbidDepths input.bottomRegion k )
            )

        groups =
            candidates
                |> List.foldl
                    (\k acc ->
                        case List.partition (\( sig, _ ) -> sig == signature k) acc of
                            ( ( sig, members ) :: _, others ) ->
                                others ++ [ ( sig, members ++ [ k ] ) ]

                            ( [], _ ) ->
                                acc ++ [ ( signature k, [ k ] ) ]
                    )
                    []
                |> List.map Tuple.second
                |> List.filter (\g -> List.length g > 1)

        alias_ =
            groups |> List.concatMap (\g -> List.map (\k -> ( k, List.head g |> Maybe.withDefault k )) g) |> Dict.fromList

        rn k =
            Dict.get k alias_ |> Maybe.withDefault k

        rnList ks =
            List.foldl
                (\k acc ->
                    if List.member (rn k) acc then
                        acc

                    else
                        acc ++ [ rn k ]
                )
                []
                ks

        rnDict d =
            Dict.foldl (\k v acc -> Dict.update (rn k) (\old -> Just (Maybe.withDefault 0 old + v)) acc) Dict.empty d

        rnCondition c =
            { c | names = rnList c.names }

        rnRegion region =
            { region
                | forbid =
                    List.foldl
                        (\( n, d ) acc ->
                            if List.member ( rn n, d ) acc then
                                acc

                            else
                                acc ++ [ ( rn n, d ) ]
                        )
                        []
                        region.forbid
            }

        rnAction a =
            case a of
                Move m ->
                    Move { m | names = rnList m.names }

                other ->
                    other

        rnEvent e =
            { e | when = List.map rnCondition e.when, consumes = rnList e.consumes, actions = List.map rnAction e.actions }

        labelOf k =
            Dict.get k input.labels |> Maybe.withDefault k

        labels =
            List.foldl
                (\g acc ->
                    case g of
                        first :: _ ->
                            Dict.insert first (String.join " | " (List.map labelOf g)) acc

                        [] ->
                            acc
                )
                input.labels
                groups
    in
    if List.isEmpty groups then
        ( input, [] )

    else
        ( { input
            | unseen = rnDict input.unseen
            , sure = rnDict input.sure
            , prized = rnDict input.prized
            , hand = rnDict input.hand
            , board = rnDict input.board
            , discard = rnDict input.discard
            , labels = labels
            , events = List.map rnEvent input.events
            , goals = List.map rnCondition input.goals
            , topRegion = rnRegion input.topRegion
            , bottomRegion = rnRegion input.bottomRegion
          }
        , List.map (List.map labelOf) groups
        )


run : Input -> Result String Result_
run input =
    let
        ( merged, groups ) =
            mergeEquivalentNames input
    in
    runPlain merged
        |> Result.mapError
            (\message ->
                if List.isEmpty groups then
                    message

                else
                    message ++ " (Names that are always used together were already merged into one: " ++ String.join "; " (List.map (String.join " + ") groups) ++ ".)"
            )


runPlain : Input -> Result String Result_
runPlain input =
    let
        names action =
            case action of
                Move m ->
                    m.names

                _ ->
                    []

        -- A card that is only ever asked about as "is it in play" (Mega Rayquaza ex for Ruler's Roar, already on the
        -- board) and never moved, used up or aimed at never changes: it is read from the board as it is, not tracked.
        otherNames =
            List.concatMap
                (\c ->
                    if c.zone == HandSizeZ then
                        []

                    else
                        c.names
                )
                (List.filter (\c -> c.zone /= OnBoard) (List.concatMap .when input.events) ++ input.goals)
                ++ List.concatMap .consumes input.events
                ++ List.concatMap (\e -> List.concatMap names e.actions) input.events
                ++ List.concatMap groupNames [ input.topRegion, input.bottomRegion ]

        tracked =
            otherNames
                |> List.foldl
                    (\k acc ->
                        if List.member k acc then
                            acc

                        else
                            acc ++ [ k ]
                    )
                    []

        env =
            { tracked = tracked, unseen = Dict.map (\k c -> max 0 (c - get k input.sure - get k placedCounts - get k groupCounts)) input.unseen, pool = input.pool - sureTotal - List.length placedNames - groupKnown - topInfo.settledUnnamed - bottomInfo.settledUnnamed, prizes = input.prizes, board0 = input.board, labels = input.labels }

        sureTotal =
            List.sum (Dict.values input.sure)

        -- Cards whose place in the deck is known (everything in a known block is known).
        placedNames =
            input.top ++ input.bottom

        groupNames g =
            List.map Tuple.first g.has ++ List.map Tuple.first g.forbid

        groupKnown =
            List.length input.topRegion.has + List.length input.bottomRegion.has

        groupCounts =
            List.foldl (\( k, _ ) acc -> bump k 1 acc) Dict.empty (input.topRegion.has ++ input.bottomRegion.has)

        -- The stretch below the cards known one by one; depths are counted from the end of the deck.
        --
        -- A fact like "none of Stamp, Red Card, Energy is among the last 4" says something about EVERY other card too: the 4
        -- are unnamed cards, so the cards the chain draws first come from a pool where those 4 are already gone (5 draws are
        -- 5 of 28, not 5 of 32). Left to be resolved when the draws reach the stretch, the draws before it would not feel
        -- the fact at all (a copy that may be in the Prizes). So when the facts leave nothing else open about the stretch
        -- (every depth is the whole stretch; every named card is forbidden in it, or required in it with all its copies;
        -- no card that is certainly in the deck could be in it), its contents are settled now: the required cards plus
        -- unnamed cards, and those leave the pool.
        regionInfo exactCount r =
            let
                depths =
                    List.map Tuple.second (r.has ++ r.forbid)

                size =
                    (List.maximum depths |> Maybe.withDefault 0) - exactCount

                obls =
                    List.map (\( k, d ) -> ( k, max 1 (d - exactCount) )) r.has

                hasNames =
                    List.map Tuple.first r.has

                forbidNames =
                    Dict.keys (Dict.fromList (List.map (\k -> ( k, () )) (List.map Tuple.first r.forbid)))

                left k =
                    get k input.unseen - get k input.sure - get k placedCounts - get k groupCounts

                namedElsewhere =
                    List.filter (\k -> not (List.member k forbidNames) && not (List.member k hasNames)) tracked

                untrackedUnseen =
                    input.pool - sureTotal - List.length placedNames - groupKnown - List.sum (List.map (\k -> max 0 (left k)) tracked)

                unnamed =
                    size - List.length hasNames

                settled =
                    size > 0
                        && List.all (\d -> d - exactCount == size) depths
                        && List.all (\k -> left k <= 0 && get k input.sure == 0) (hasNames ++ namedElsewhere)
                        && sureTotal == List.sum (List.map (\k -> get k input.sure) forbidNames)
                        && unnamed >= 0
                        && unnamed <= untrackedUnseen
            in
            if size <= 0 then
                { blocks = [], settledUnnamed = 0 }

            else if settled then
                { blocks =
                    [ { counts = List.foldl (\k acc -> bump k 1 acc) Dict.empty hasNames
                      , other = unnamed
                      , hidden = 0
                      , obls = []
                      , forbids = []
                      }
                    ]
                , settledUnnamed = unnamed
                }

            else
                { blocks =
                    [ { counts = Dict.empty
                      , other = 0
                      , hidden = max 0 (size - List.length obls)
                      , obls = obls
                      , forbids = r.forbid |> List.map (\( k, d ) -> ( k, d - exactCount )) |> List.filter (\( _, d ) -> d > 0)
                      }
                    ]
                , settledUnnamed = 0
                }

        topInfo =
            regionInfo (List.length input.top) input.topRegion

        bottomInfo =
            regionInfo (List.length input.bottom) input.bottomRegion

        topRegionBlocks =
            topInfo.blocks

        bottomRegionBlocks =
            bottomInfo.blocks

        impossibleRegion =
            List.any
                (\b ->
                    let
                        size =
                            blockSize b
                    in
                    List.sum (List.map (\( _, _, w ) -> w) (placements b size (regionZones b size 0))) <= 0
                )
                (topRegionBlocks ++ bottomRegionBlocks)

        placedCounts =
            List.foldl (\k acc -> bump k 1 acc) Dict.empty placedNames

        blockOf k =
            if List.member k tracked then
                { counts = Dict.singleton k 1, other = 0, hidden = 0, obls = [], forbids = [] }

            else
                { counts = Dict.empty, other = 1, hidden = 0, obls = [], forbids = [] }

        prizedTracked =
            Dict.filter (\k _ -> List.member k tracked) input.prized

        prizedOther =
            List.sum (Dict.values input.prized) - List.sum (Dict.values prizedTracked)

        sureTracked =
            Dict.filter (\k _ -> List.member k tracked) input.sure

        start =
            { hand = input.hand
            , board = input.board
            , discard = input.discard
            , revealed = Dict.empty
            , revealedOther = 0
            , top = List.map blockOf input.top ++ topRegionBlocks
            , bottom = bottomRegionBlocks ++ List.map blockOf input.bottom
            , gone = Dict.empty
            , goneTotal = 0
            , sure = { counts = sureTracked, other = sureTotal - List.sum (Dict.values sureTracked), hidden = 0, obls = [], forbids = [] }
            , prizesTaken = 0
            , prized = { counts = prizedTracked, other = prizedOther, hidden = 0, obls = [], forbids = [] }
            , used = Dict.empty
            , handSize = input.handSize
            }

        startKey =
            stateKey tracked start

        -- Events that are the same (the passes `choose_order` is written out into repeat every action) share one cache slot:
        -- what an event does to a state does not depend on where in the chain it sits, and the states of one pass come back in the next.
        slots =
            input.events
                |> List.indexedMap (\i e -> input.events |> List.indexedMap Tuple.pair |> List.filter (\( _, e2 ) -> e2 == e) |> List.head |> Maybe.map Tuple.first |> Maybe.withDefault i)

        -- Every state a player can be in before each event, and where each event can take it.
        build events slotList memo total edges layer layers transitions =
            case ( events, slotList ) of
                ( event :: rest, slot :: restSlots ) ->
                    let
                        cached =
                            Dict.get slot memo |> Maybe.withDefault Dict.empty

                        ( perState, cachedAfter, layerEdges ) =
                            layer
                                |> Dict.toList
                                |> List.foldl
                                    (\( key, s ) ( acc, known, n ) ->
                                        if edges + n > maxTransitions then
                                            -- Over the limit: the answer will be refused, so do no more work in this layer.
                                            ( acc, known, n )

                                        else
                                            case Dict.get key known of
                                                Just entry ->
                                                    ( { key = key, s = s, t = entry.t, fired = entry.fired } :: acc, known, n + List.length entry.t.outcomes )

                                                Nothing ->
                                                    let
                                                        entry =
                                                            if canFire env event s then
                                                                let
                                                                    outcomes =
                                                                        fireOutcomes env event s
                                                                in
                                                                { t = { canFire = True, optional = event.optional, eager = event.once, outcomes = List.map (\( s2, p ) -> ( stateKey tracked s2, p )) outcomes }, fired = List.map Tuple.first outcomes }

                                                            else
                                                                { t = { canFire = False, optional = False, eager = False, outcomes = [] }, fired = [] }
                                                    in
                                                    ( { key = key, s = s, t = entry.t, fired = entry.fired } :: acc, Dict.insert key entry known, n + List.length entry.t.outcomes )
                                    )
                                    ( [], cached, 0 )

                        perStateInOrder =
                            List.reverse perState

                        nextLayer =
                            perStateInOrder
                                |> List.foldl
                                    (\e acc ->
                                        let
                                            kept =
                                                if not e.t.canFire || e.t.optional then
                                                    Dict.insert e.key e.s acc

                                                else
                                                    acc
                                        in
                                        List.foldl (\( ( k2, _ ), s2 ) inner -> Dict.insert k2 s2 inner) kept (List.map2 Tuple.pair e.t.outcomes e.fired)
                                    )
                                    Dict.empty
                    in
                    if total + Dict.size nextLayer > maxStates || edges + layerEdges > maxTransitions then
                        ( List.reverse (layer :: layers), List.reverse transitions, Just (overflowMessage event (total + Dict.size nextLayer) (edges + layerEdges) (List.length layers + 1)) )

                    else
                        build rest restSlots (Dict.insert slot cachedAfter memo) (total + Dict.size nextLayer) (edges + layerEdges) nextLayer (layer :: layers) (Dict.fromList (List.map (\e -> ( e.key, e.t )) perStateInOrder) :: transitions)

                _ ->
                    ( List.reverse (layer :: layers), List.reverse transitions, Nothing )

        objective =
            List.head input.goals

        valueAtEnd s =
            objective |> Maybe.map (\g -> Tuple.first (goalIn env g s)) |> Maybe.withDefault 0
    in
    if input.pool <= 0 then
        Err "The pool of unseen cards is empty."

    else if impossibleRegion then
        Err "The facts about the top or the bottom of the deck cannot all hold (more copies than places, or a card both required and forbidden in the same place)."

    else if List.length tracked > 6 then
        Err
            ("The chain mentions more than 6 different cards (names): "
                ++ String.join ", " (List.map (\k -> Dict.get k env.labels |> Maybe.withDefault k) tracked)
                ++ ". Reduce the names: cards the chain does not need to tell apart (two disruption Items, two Energy types that only count) merge into one name when EVERY condition, goal, move and `consumes` writes them together as `A|B`, so write them that way everywhere; discard fodder can be `any_discards` instead of named cards; a Pokémon that is already in play and only has to BE there is not counted when it is only tested with zone board; or split the question."
            )

    else if List.any (\c -> isDeckZone c.zone) (List.concatMap .when input.events) then
        Err "Conditions on the top or bottom of the deck are for goals only."

    else
        let
            ( layers, transitions, overflow ) =
                build input.events slots Dict.empty 1 0 (Dict.singleton startKey start) [] []

            lastLayer =
                List.reverse layers |> List.head |> Maybe.withDefault Dict.empty

            -- Backward: how good is each state, and what to do at a choice.
            ( _, policy ) =
                List.foldr
                    (\trans ( below, chosen ) ->
                        let
                            here =
                                trans
                                    |> Dict.map
                                        (\key t ->
                                            let
                                                skip =
                                                    Dict.get key below |> Maybe.withDefault 0

                                                fire =
                                                    t.outcomes |> List.map (\( k, p ) -> p * (Dict.get k below |> Maybe.withDefault 0)) |> List.sum
                                            in
                                            if not t.canFire then
                                                { value = skip, fire = False, can = False, ifPlayed = skip, ifSkipped = skip }

                                            else if t.optional then
                                                { value = max fire skip, fire = fire >= skip - 1.0e-12, can = True, ifPlayed = fire, ifSkipped = skip }

                                            else
                                                { value = fire, fire = True, can = True, ifPlayed = fire, ifSkipped = skip }
                                        )
                        in
                        ( Dict.map (\_ d -> d.value) here, here :: chosen )
                    )
                    ( Dict.map (\_ s -> valueAtEnd s) lastLayer, [] )
                    transitions

            -- Forward with the best choices: how likely each event is, and the end distribution.
            ( endMass, firedMasses, decisionRows ) =
                List.foldl
                    (\( trans, choice ) ( mass, firedSoFar, rows ) ->
                        let
                            moved =
                                mass
                                    |> Dict.toList
                                    |> List.foldl
                                        (\( key, m ) ( next, firedMass, seen ) ->
                                            case ( Dict.get key trans, Dict.get key choice ) of
                                                ( Just t, Just c ) ->
                                                    if t.canFire && c.fire then
                                                        ( List.foldl (\( k2, p ) acc -> Dict.insert k2 (Maybe.withDefault 0 (Dict.get k2 acc) + m * p) acc) next t.outcomes
                                                        , firedMass + m
                                                        , if t.optional then
                                                            ( key, m, c ) :: seen

                                                          else
                                                            seen
                                                        )

                                                    else
                                                        ( Dict.insert key (Maybe.withDefault 0 (Dict.get key next) + m) next
                                                        , firedMass
                                                        , if t.canFire && t.optional then
                                                            ( key, m, c ) :: seen

                                                          else
                                                            seen
                                                        )

                                                _ ->
                                                    ( Dict.insert key (Maybe.withDefault 0 (Dict.get key next) + m) next, firedMass, seen )
                                        )
                                        ( Dict.empty, 0, [] )
                        in
                        case moved of
                            ( next, firedMass, seen ) ->
                                ( next, firedSoFar ++ [ firedMass ], rows ++ [ seen ] )
                    )
                    ( Dict.singleton startKey 1, [], [] )
                    (List.map2 Tuple.pair transitions policy)

            finalStates =
                endMass |> Dict.toList |> List.filterMap (\( key, m ) -> Dict.get key lastLayer |> Maybe.map (\s -> ( s, m )))

            over g =
                finalStates |> List.map (\( s, m ) -> ( m, goalIn env g s ))

            -- What each later optional event would give from the same state, by skipping the ones before it.
            optionsAt layerIndex key =
                let
                    go j acc =
                        case ( List.drop j input.events |> List.head, List.drop j policy |> List.head ) of
                            ( Just event, Just layer ) ->
                                let
                                    here =
                                        Dict.get key layer

                                    acc2 =
                                        case here of
                                            Just d ->
                                                if d.can && event.optional then
                                                    acc ++ [ ( event.label, d.ifPlayed ) ]

                                                else
                                                    acc

                                            Nothing ->
                                                acc
                                in
                                if event.optional then
                                    go (j + 1) acc2

                                else
                                    acc2

                            _ ->
                                acc
                in
                go layerIndex []

            situationsOf layerIndex rows =
                let
                    layerStates =
                        List.drop layerIndex layers |> List.head |> Maybe.withDefault Dict.empty
                in
                rows
                    |> List.filterMap
                        (\( key, m, c ) ->
                            Dict.get key layerStates
                                |> Maybe.map (\s -> { text = describe env s, probability = m, play = c.fire, ifPlayed = c.ifPlayed, ifSkipped = c.ifSkipped, options = optionsAt layerIndex key })
                        )
                    |> List.foldl
                        (\sit acc ->
                            case List.partition (\x -> x.text == sit.text) acc of
                                ( found :: _, others ) ->
                                    others ++ [ { found | probability = found.probability + sit.probability } ]

                                ( [], _ ) ->
                                    acc ++ [ sit ]
                        )
                        []
                    |> List.sortBy (\x -> -x.probability)
                    |> List.take 5000

            decisions =
                List.indexedMap
                    (\i ( event, rows ) -> { event = i + 1, label = event.label, situations = situationsOf i rows })
                    (List.map2 Tuple.pair input.events decisionRows)
                    |> List.filter (\d -> not (List.isEmpty d.situations))
                    |> List.indexedMap (\_ d -> d)

            optionalEvents =
                List.map .optional input.events
        in
        case overflow of
            Just message ->
                Err message

            Nothing ->
                Ok
                    { fired = firedMasses
                    , goals = input.goals |> List.map (\g -> over g |> List.map (\( m, ( prob, _ ) ) -> m * prob) |> List.sum)
                    , expected = input.goals |> List.map (\g -> over g |> List.map (\( m, ( _, exp ) ) -> m * exp) |> List.sum)
                    , states = Dict.size lastLayer
                    , totalStates = List.sum (List.map Dict.size layers)
                    , totalTransitions = List.sum (List.map (\d -> Dict.foldl (\_ t n -> n + List.length t.outcomes) 0 d) transitions)
                    , decisions = List.filter (\d -> List.member True (List.take 1 (List.drop (d.event - 1) optionalEvents))) decisions
                    }
