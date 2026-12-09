module Chain exposing (Action(..), Block, Condition, Decision, End(..), Event, Method(..), Options, Place(..), Region, Result_, Simulate(..), Situation, Zone(..), defaultOptions, maxStates, maxTransitions, run, runWith)

{-| Odds for a CHAIN of events, where what an earlier event does changes what happens next.

Full write-up (mental model, how the answer is computed, budgets, approximations): `mcp/docs/chain-engine.md`.

The chain is a small model of the game state, and an event is a list of plain state changes. A card's text is translated
into those changes by whoever reads it (the model); nothing here knows any card, and nothing here is specific to a game: the
engine offers two kinds of container.

  - PILES: named bags of known cards with no order (`hand`, `board`, `discard`, or any name). Cards are tracked by name.
  - THE STACK: one ordered deck. The cards a player has not seen (see `Odds`) are in it in random order, except for the blocks
    the chain itself puts on its top or bottom: a block is a set of cards in a random order among themselves (a single card is a
    block of one). So "put 3 cards on the bottom" is remembered: the draws that follow take the unknown middle first, and
    reaching the bottom gives those 3 cards. A shuffle forgets all of it. The stack has an optional HIDDEN part (the Prize
    cards): face down, holding cards the chain knows and cards it does not.
  - `revealed`: the cards just looked at and not yet placed.

State changes (`Action`):

  - `Reveal end n`: look at the top (or bottom) n cards of the stack. They are random, as in a draw, or known where the chain put
    them. They wait in `revealed`.
  - `RevealHidden n`: turn over n cards of the hidden part, uniformly at random among all of them (known ones included).
  - `Move`: one card named by one of `names` (in order of preference) from a place to another, `count` times. From the stack it is
    a search: found unless every copy left is hidden (a copy in a known block is found for certain).
  - `Rest place`: everything still revealed goes to the place (a pile, the stack shuffled in, its top or bottom, the hidden part).
  - `Shuffle`: the known blocks of the stack dissolve into it.
  - `ShuffleIntoStack pile`: the whole pile goes into the stack at random places and the stack is shuffled (Judge, Lillie's
    Determination, Unfair Stamp use the hand), so the known blocks dissolve too. Cards drawn afterwards can be any of them again.
  - `RemoveAny pile n`: n unnamed cards leave the pile (assumed to be ones the goal does not care about).
  - `ChangeLimit`, `OfferRevealed`, `CloseOffer`: limits (uses left of a rule) and the offer a pick among revealed cards is made from.

Revealed cards left at the end of an event go back on top.

Then the probability of what the end state looks like, including "is this card among the top or bottom k cards of the deck".
It is exact over the few card names the chain cares about (not a simulation) unless the chain is too big to follow completely: then the
answer is given as bounds, or as an estimate that says so (see `Options`).

Assumption: the Prize cards are a uniformly random part of the unseen pool. After a search found a card that is slightly off.

-}

import Array exposing (Array)
import Bitwise
import Counts exposing (Counts)
import Dict exposing (Dict)


type Place
    = PRevealed
    | PPile String
    | PStack
    | PStackTop
    | PStackBottom
    | PHidden


type End
    = FromTop
    | FromBottom


type Action
    = Reveal End Int
    | Move { names : List String, count : Int, from : Place, to : Place }
    | Rest Place
    | Shuffle
    | ShuffleIntoStack String
    | RevealHidden Int
    | RemoveAny String Int
    | -- `n` more uses of a limit (fewer if negative, never below none).
      ChangeLimit String Int
    | -- Keep what is revealed for the next event instead of putting it back, and note that a pick is pending. The first half
      -- of "look at the top cards, then CHOOSE one of these": the options are events that need `OfferPending` and start with `CloseOffer`.
      OfferRevealed
    | CloseOffer


type Zone
    = InPile String
    | -- What a pile holds now minus what it held when the chain began: the cards the chain put there.
      MovedIn String
    | -- All the cards in a pile, named or not (the names of the condition are ignored).
      SizeOf String
    | -- The sum over the zones.
      Sum (List Zone)
    | -- Uses left of a limit (the names of the condition are ignored).
      LimitLeft String
    | StackTop
    | StackBottom
    | Stacked
    | -- 1 while a `OfferRevealed` waits for its pick, else 0.
      OfferPending
    | -- Copies among the cards just looked at and not placed yet.
      InRevealed


{-| At least `atLeast` (and at most `atMost`) copies, among cards named by any of `names` (name keys), in a zone (see `Zone`): a pile,
what the chain moved into a pile, the size of a pile, a sum of zones, and, for goals, among the top or bottom `depth` cards of the stack.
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
    , actions : List Action
    , -- A choice: the player plays it or not, whichever is better for the first goal given what they know.
      optional : Bool
    , -- Happens at most once (events with the same label share the mark): "Roar once per Pokémon", or one of several orders.
      once : Bool
    , -- Named limits the event counts against. A limit is the number of uses left (it starts at the `max` of the first event that names it,
      -- or the one the chain declares): the event needs one left and uses it up when it fires. `ChangeLimit` adds or takes away uses. The engine knows no
      -- meaning for the names; whoever writes the chain decides ("supporter", 1 for a once-per-turn rule, "metal-maker", 3 for three copies of an ability).
      limits : List { name : String, max : Int }
    }


{-| Cards in a random order among themselves: tracked copies by name key, and `other` cards of no interest.
-}
type alias Block =
    { counts : Counts
    , other : Int
    , -- Cards of the block not told yet: each is a random card of the unseen pool.
      hidden : Int
    , -- A stretch known only in part, positions counted from the block's near end (the deck end it lies at):
      -- `obls`: (name, depth) the card is among the first `depth` cards; `forbids`: (name, depth) none of the first `depth` is that name.
      obls : List ( String, Int )
    , forbids : List ( String, Int )
    }


{-| Cards that are all known, in no order: copies of each tracked name, and `other` cards that are only counted (it may go below zero
after `RemoveAny`, which assumes the cards it removes were uncounted ones: the size of the pile is what counts).
-}
type alias Pile =
    { counts : Counts, other : Int }


type alias State =
    { piles : Dict String Pile
    , revealed : Counts
    , revealedOther : Int
    , top : List Block
    , bottom : List Block
    , -- Copies of each name key (and cards in all) that left the unknown middle of the deck.
      gone : Counts
    , goneTotal : Int
    , -- Cards known to be in the deck at random places (facts given, and cards put back into the deck): never Prize cards.
      sure : Block
    , prizesTaken : Int
    , -- Cards in the Prize zone whose identity the chain knows (put there by an action). The others are `env.prizes - prizesTaken`.
      prized : Block
    , used : Dict String Int
    }


type alias Env =
    { tracked : List String
    , unseen : Counts
    , pool : Int
    , prizes : Int
    , start : Dict String (Dict String Int)
    , labels : Dict String String
    , -- What the states being made are told apart by (see `Mask`).
      mask : Mask
    , -- The mask that tells everything apart (for keys that must not lose anything, like the sampler's memory).
      full : Mask
    }


{-| What the later events and the goals still read. A state is told apart from another only by what can still matter: the copies of a
name in the discard pile or on the board that no later event or goal reads, and the limit counters no later event checks, are left
out of its key, so histories that differ only there are one state. `tag` names the mask (it starts every key made with it, so keys made with
different masks never meet); `usedLive`: the keys of `used` that are read (`Nothing`: all of them).
-}
type alias Mask =
    { tag : String
    , usedLive : Maybe (List String)
    , deadNames : List String
    , -- The names some later event or goal reads, as a bit set over the slots (bit `i` for slot `i`); a name left out is folded into "other" in the key.
      liveAll : Int
    , -- By pile: the names of its cards that are told (a pile not listed tells all), and whether its size is told.
      piles : Dict String PileMask
    , -- The character that stands for each pile in a key.
      pileChars : Dict String Char
    }


type alias PileMask =
    { live : Int, sizeLive : Bool }


allSlots : Int
allSlots =
    63


{-| A mask that tells everything apart (nothing is left out of the key).
-}
fullMask : List String -> List String -> Mask
fullMask _ pileNames =
    { tag = "", usedLive = Nothing, deadNames = [], liveAll = allSlots, piles = Dict.empty, pileChars = indexOfNames pileNames }


indexOfNames : List String -> Dict String Char
indexOfNames names =
    names |> List.indexedMap (\i k -> ( k, code i )) |> Dict.fromList


{-| Keys are strings of characters: every number is one character (`code`), and the layout (which names, which piles) is fixed by the mask
of the layer, so no separators or digits are needed. KNOWN LIMIT: a number in a key lies between -16384 and 38911; `runWith` refuses
bigger pools and piles.
-}
code : Int -> Char
code n =
    Char.fromCode (n + 16384)


maxKeyNumber : Int
maxKeyNumber =
    30000


type alias Result_ =
    { fired : List Float
    , goals : List Float
    , expected : List Float
    , states : Int
    , totalStates : Int
    , totalTransitions : Int
    , -- States and transitions of each layer (one per event), to see where a chain grows.
      layerSizes : List Int
    , layerEdges : List Int
    , decisions : List Decision
    , -- How the numbers were got: followed exactly, or estimated by sampling (then `samples` paths, and the standard error of the first goal).
      method : Method
    , samples : Int
    , standardError : Float
    , -- When the exact run was given up for the estimate: why.
      exactFailure : Maybe String
    , -- For `Bounded`: the chance of each goal is at most this (the same as `goals` when exact), and the probability of the paths left out.
      high : List Float
    , floor : List Float
    , lostMass : Float
    }


type Method
    = Exact
    | Sampled
    | -- Followed exactly except for the least likely states, which were left out: the chance is between `goals` and `high`.
      Bounded
    | -- The same, with the left-out states sampled: `goals` is the best estimate, between `floor` and `high`, with `standardError`.
      Refined


{-| Whether a chain that is too big to follow exactly may be estimated by sampling instead.
-}
type Simulate
    = Auto
    | Never
    | Always
    | -- Like `Auto` but never samples: bounds however wide.
      Bounds


{-| `simulate`: `Never` keeps the exact answer or the "Too many states" refusal. `Auto` follows the most likely states exactly within
`exactTransitions`, leaves the least likely ones out, and answers with bounds; when the bounds are further apart than `maxBoundsWidth`
it samples the left-out states (`Refined`), or the whole chain when most of the probability was left out (`Sampled`). `Bounds` is `Auto`
without any sampling. `Always` only samples. `samples`: paths to play when sampling. `seed`: for the random numbers (the same seed gives the same estimate). `project`: tell states apart only by what later events and goals read (see `Mask`); off, only to check that it changes no answer.
-}
type alias Options =
    { simulate : Simulate, samples : Int, seed : Int, exactTransitions : Int, maxBoundsWidth : Float, project : Bool }


{-| The widest gap between the lower and upper chance (first goal) that is still given as bounds; wider ones are estimated instead.
-}
boundsWidthLimit : Float
boundsWidthLimit =
    0.1


defaultOptions : Options
defaultOptions =
    { simulate = Never, samples = 1500, seed = 20240601, exactTransitions = maxTransitions, maxBoundsWidth = boundsWidthLimit, project = True }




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


emptyPile : Pile
emptyPile =
    { counts = Counts.empty, other = 0 }


pileOf : String -> State -> Pile
pileOf name s =
    Dict.get name s.piles |> Maybe.withDefault emptyPile


setPile : String -> Pile -> State -> State
setPile name pile s =
    { s | piles = Dict.insert name pile s.piles }


pileSize : Pile -> Int
pileSize pile =
    pile.other + Counts.total pile.counts


{-| Cards of a block arrive in a pile: the named ones, and every other card of the block only counted.
-}
addToPile : Block -> Pile -> Pile
addToPile b pile =
    { counts = Counts.add b.counts pile.counts, other = pile.other + b.other + b.hidden + List.length b.obls }


blockSize : Block -> Int
blockSize b =
    b.hidden + List.length b.obls + b.other + Counts.total b.counts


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


onceKey : Event -> String
onceKey event =
    "#" ++ event.label


pendingKey : String
pendingKey =
    "#@pending"


onceMarks : Dict String Int -> String
onceMarks used =
    used |> Dict.toList |> List.filter (\( k, _ ) -> String.startsWith "#" k) |> List.map (\( k, v ) -> k ++ String.fromInt v) |> String.join ","


{-| The counts of the names the mask tells, as (name, count) character pairs consed onto `tail`, and their sum. Names are visited in
order, so the pairs are in the same order for every state of a layer. Zero counts are skipped, so a name never seen and a name emptied
again are the same; names the mask does not tell (dead ones, or cards of no interest) are not there.
-}
countCharsOnto : Int -> Counts -> List Char -> ( List Char, Int )
countCharsOnto live counts tail =
    Counts.indexedFoldr
        (\i c ( chars, shown ) ->
            if c == 0 || Bitwise.and (Bitwise.shiftRightBy i live) 1 == 0 then
                ( chars, shown )

            else
                ( code i :: code c :: chars, shown + c )
        )
        ( tail, 0 )
        counts


{-| The cards of the names the mask leaves out, which are folded into the count of "other".
-}
deadCount : Mask -> Counts -> Int
deadCount mask counts =
    if mask.liveAll == allSlots then
        0

    else
        Counts.total counts - Counts.sumWhere mask.liveAll counts


blockOnto : Mask -> Block -> List Char -> List Char
blockOnto mask b tail =
    let
        located ( n, d ) rest =
            case Counts.slotIndex n of
                Just i ->
                    code i :: code d :: rest

                Nothing ->
                    String.foldr (::) (sepName :: code d :: rest) n
    in
    List.foldr located (sepForbids :: List.foldr located tail b.forbids) b.obls
        |> (\rest -> sepObls :: rest)
        |> (\rest -> sepBlock :: code (b.other + deadCount mask b.counts) :: code b.hidden :: rest)
        |> (\rest -> countCharsOnto mask.liveAll b.counts rest |> Tuple.first)


sepRevealed : Char
sepRevealed =
    Char.fromCode 1


sepPile : Char
sepPile =
    Char.fromCode 2


sepMarks : Char
sepMarks =
    Char.fromCode 3


sepBlock : Char
sepBlock =
    Char.fromCode 4


sepObls : Char
sepObls =
    Char.fromCode 5


sepForbids : Char
sepForbids =
    Char.fromCode 6


sepName : Char
sepName =
    Char.fromCode 7


sepNext : Char
sepNext =
    Char.fromCode 8


{-| What tells one state from another, as a string. Only the characters at the places the mask lists are there, so two states of a layer
have the same key exactly when they are the same for everything a later event or goal can read.
-}
stateKeyAt : Mask -> State -> String
stateKeyAt mask s =
    let
        marks =
            case mask.usedLive of
                Nothing ->
                    onceMarks s.used

                Just live ->
                    onceMarks (Dict.filter (\k _ -> String.startsWith "#@" k || List.member k live) s.used)

        -- A pile with nothing to tell is left out, so that a pile never touched and one emptied again are the same.
        pileOnto name pile tail =
            let
                ( live, sizeLive ) =
                    case Dict.get name mask.piles of
                        Just pm ->
                            ( pm.live, pm.sizeLive )

                        Nothing ->
                            ( allSlots, True )

                ( pilePairs, shown ) =
                    countCharsOnto live pile.counts (if sizeLive then code (pileSize pile) :: tail else tail)
            in
            if shown == 0 && (not sizeLive || pileSize pile == 0) then
                tail

            else
                sepPile
                    :: (case Dict.get name mask.pileChars of
                            Just ch ->
                                ch

                            Nothing ->
                                sepName
                       )
                    :: pilePairs

        blocksOnto bs tail =
            List.foldr (\b rest -> sepBlock :: blockOnto mask b rest) tail bs

        keyChars =
            sepNext
                :: (blocksOnto s.bottom [])
                |> (\rest -> sepNext :: blocksOnto s.top rest)
                |> (\rest -> sepNext :: blockOnto mask s.prized rest)
                |> (\rest -> sepNext :: code s.goneTotal :: code s.prizesTaken :: blockOnto mask s.sure rest)
                |> (\rest -> sepMarks :: String.foldr (::) rest marks)
                |> (\rest -> sepNext :: (countCharsOnto mask.liveAll s.gone rest |> Tuple.first))
                |> (\rest -> sepRevealed :: code (s.revealedOther + deadCount mask s.revealed) :: (countCharsOnto mask.liveAll s.revealed rest |> Tuple.first))
                |> (\rest -> Dict.foldr pileOnto rest s.piles)
    in
    String.fromList (String.toList mask.tag ++ keyChars)


{-| Every pile a chain names, with the three the position has.
-}
pilesUsed : List String -> List Event -> List Condition -> List String
pilesUsed named events goals =
    let
        ofZone z =
            case z of
                InPile n ->
                    [ n ]

                MovedIn n ->
                    [ n ]

                SizeOf n ->
                    [ n ]

                Sum zs ->
                    List.concatMap ofZone zs

                _ ->
                    []

        ofPlace pl =
            case pl of
                PPile n ->
                    [ n ]

                _ ->
                    []

        ofAction a =
            case a of
                Move m ->
                    ofPlace m.from ++ ofPlace m.to

                Rest pl ->
                    ofPlace pl

                ShuffleIntoStack n ->
                    [ n ]

                RemoveAny n _ ->
                    [ n ]

                _ ->
                    []
    in
    (List.concatMap (\e -> List.concatMap (\c -> ofZone c.zone) e.when ++ List.concatMap ofAction e.actions) events
        ++ List.concatMap (\c -> ofZone c.zone) goals
        ++ named
    )
        |> List.sort
        |> List.foldr (\k acc -> if List.member k acc then acc else k :: acc) []


{-| The mask for the states standing before event `i` (the goals only, after the last): what events `i` onward and the goals read.
Conservative: a read that names no card keeps every card.
-}
maskBefore : List String -> List String -> List Event -> List Condition -> Int -> Mask
maskBefore pileNames tracked events goals i =
    let
        later =
            List.drop i events

        conds =
            List.concatMap .when later ++ goals

        actions =
            List.concatMap .actions later

        moves =
            actions
                |> List.filterMap
                    (\a ->
                        case a of
                            Move m ->
                                Just m

                            _ ->
                                Nothing
                    )

        zonePiles z =
            case z of
                InPile n ->
                    [ n ]

                MovedIn n ->
                    [ n ]

                Sum zs ->
                    List.concatMap zonePiles zs

                _ ->
                    []

        limitsRead =
            conds
                |> List.filterMap
                    (\c ->
                        case c.zone of
                            LimitLeft n ->
                                Just (slotKey n)

                            _ ->
                                Nothing
                    )

        limitsChanged =
            actions
                |> List.filterMap
                    (\a ->
                        case a of
                            ChangeLimit n _ ->
                                Just (slotKey n)

                            _ ->
                                Nothing
                    )

        readsOf pile =
            conds |> List.filter (\c -> List.member pile (zonePiles c.zone)) |> List.concatMap .names

        movedFrom pile =
            moves
                |> List.filter (\m -> m.from == PPile pile)
                |> List.concatMap
                    (\m ->
                        if List.isEmpty m.names then
                            tracked

                        else
                            m.names
                    )

        shuffled pile =
            List.any (\a -> a == ShuffleIntoStack pile) actions

        sizeRead pile =
            shuffled pile
                || List.any (\c -> c.zone == SizeOf pile) conds
                || List.any
                    (\a ->
                        case a of
                            RemoveAny n _ ->
                                n == pile

                            _ ->
                                False
                    )
                    actions

        bitsOf pred =
            tracked |> List.indexedMap (\slot k -> if pred k then Bitwise.shiftLeftBy slot 1 else 0) |> List.sum

        dead live =
            List.filter (\k -> not (List.member k live)) tracked

        usedLive =
            limitsRead
                ++ limitsChanged
                ++ List.concatMap (\e -> List.map (\l -> slotKey l.name) e.limits) later
                ++ (later |> List.filter .once |> List.map onceKey)
                |> List.sort
                |> List.foldr (\k acc -> if List.member k acc then acc else k :: acc) []

        deadAll =
            dead (List.concatMap .names conds ++ List.concatMap .names moves)

        pileMask pile =
            let
                live =
                    if shuffled pile then
                        tracked

                    else
                        readsOf pile ++ movedFrom pile
            in
            { live = bitsOf (\k -> not (List.member k deadAll) && List.member k live), sizeLive = sizeRead pile }
    in
    { tag = ""
    , usedLive = Just usedLive
    , deadNames = deadAll
    , liveAll = bitsOf (\k -> not (List.member k deadAll))
    , piles = Dict.fromList (List.map (\pile -> ( pile, pileMask pile )) pileNames)
    , pileChars = indexOfNames pileNames
    }


-- THE DECK


{-| The unknown middle of the deck (with the Prize cards, which are not told apart from it).
-}
middle : Env -> State -> Block
middle env s =
    let
        counts =
            Counts.map2 (\u g -> max 0 (u - g)) env.unseen s.gone
    in
    { counts = counts
    , other = max 0 (env.pool - s.goneTotal - Counts.total counts)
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
            List.map (\k -> ( k, Counts.get k block.counts )) env.tracked

        go remaining left =
            case remaining of
                [] ->
                    if left <= block.other then
                        [ ( Counts.empty, left, choose block.other left ) ]

                    else
                        []

                ( key, have ) :: rest ->
                    List.range 0 (min left have)
                        |> List.concatMap
                            (\c ->
                                go rest (left - c)
                                    |> List.map (\( d, o, w ) -> ( Counts.bump key c d, o, w * choose have c ))
                            )

        total =
            choose (blockSize block) n
    in
    go keys n
        |> List.map
            (\( taken, other, w ) ->
                ( { counts = taken, other = other, hidden = 0, obls = [], forbids = [] }
                , { counts = Counts.subtract block.counts taken, other = block.other - other, hidden = block.hidden, obls = block.obls, forbids = block.forbids }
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
            nth i s.top |> Maybe.withDefault { counts = Counts.empty, other = 0, hidden = 0, obls = [], forbids = [] }

        Mid ->
            middle env s

        InBottom i ->
            nth i s.bottom |> Maybe.withDefault { counts = Counts.empty, other = 0, hidden = 0, obls = [], forbids = [] }


{-| The cards taken from a slot are now revealed; the block keeps what is left.
-}
takeFrom : Slot -> Block -> Block -> State -> State
takeFrom slot taken remainder s =
    let
        revealedNow =
            { s | revealed = Counts.add taken.counts s.revealed, revealedOther = s.revealedOther + taken.other }
    in
    case slot of
        InTop i ->
            { revealedNow | top = replaceAt i remainder s.top }

        Mid ->
            { revealedNow | gone = Counts.add taken.counts s.gone, goneTotal = s.goneTotal + blockSize taken }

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


{-| The chance that a stretch of the deck known only through "none of these cards is in it" holds none of them, given the unseen
pool as it is now: its `hidden` cards are a random part of the pool (the Prize cards and the rest of the deck share it), so
it is `choose (pool cards that are allowed) hidden / choose (pool cards) hidden`. 1 when no stretch is waiting to be told, or
when the facts leave other depths open (then the stretch is only told once the draws reach it).
-}
regionAllowed : Env -> State -> Float
regionAllowed env s =
    case List.filter (\b -> b.hidden > 0 && List.isEmpty b.obls && not (List.isEmpty b.forbids)) (s.top ++ s.bottom) of
        [ b ] ->
            if List.all (\( _, d ) -> d >= b.hidden) b.forbids then
                let
                    pool =
                        env.pool - s.goneTotal

                    forbiddenCopies =
                        b.forbids
                            |> List.map Tuple.first
                            |> List.foldl (\k acc -> if List.member k acc then acc else k :: acc) []
                            |> List.map (\k -> max 0 (Counts.get k env.unseen - Counts.get k s.gone))
                            |> List.sum
                in
                choose (pool - forbiddenCopies) b.hidden / choose pool b.hidden

            else
                1

        _ ->
            1


{-| Draws from the unseen pool while such a stretch waits are not plain draws: the stretch must come out clean, so the draws
before it feel the fact (a Judge that cannot be among the last 4 is likelier to be among the first 8). Bayes: the chance of the
draw times how likely the stretch is to be clean afterwards, over how likely it was before.
-}
regionTilt : Env -> State -> State -> Float
regionTilt env before after =
    let
        was =
            regionAllowed env before
    in
    if was <= 0 then
        1

    else
        regionAllowed env after / was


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
                                                        , revealed = Counts.add fromPool.counts (Counts.add fromSure.counts s.revealed)
                                                        , revealedOther = s.revealedOther + fromSure.other + fromPool.other
                                                        , gone = Counts.add fromPool.counts s.gone
                                                        , goneTotal = s.goneTotal + blockSize fromPool
                                                      }
                                                    , weight * w1 * w2
                                                    )
                                                )
                                    )
                    )
                |> List.map (\( after, w ) -> ( after, w * regionTilt env s after ))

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
                                                        ( { opened | gone = Counts.add fromPool.counts opened.gone, goneTotal = opened.goneTotal + blockSize fromPool }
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
                                { mid | counts = Counts.without (zonesForbid upper) mid.counts }
                        in
                        takeBlock env free count
                            |> List.concatMap
                                (\( fromPool, _, w2 ) ->
                                    resolve rest
                                        (mergeBlock got fromPool)
                                        { st | gone = Counts.add fromPool.counts st.gone, goneTotal = st.goneTotal + blockSize fromPool }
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
                            List.foldl (\( k, _ ) acc -> mergeBlock acc (singleOrOther env k)) (plainBlock Counts.empty 0) o.taken
                    in
                    resolve o.free known s (o.weight / total)
                        |> List.map (\( got, st, p ) -> { got = got, remainder = remainder, state = st, weight = p })
                )


plainBlock : Counts -> Int -> Block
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
        { counts = Counts.bump k 1 Counts.empty, other = 0, hidden = 0, obls = [], forbids = [] }

    else
        { counts = Counts.empty, other = 1, hidden = 0, obls = [], forbids = [] }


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
        PPile name ->
            setPile name (addToPile b (pileOf name s)) s

        PRevealed ->
            { s | revealed = Counts.add b.counts s.revealed, revealedOther = s.revealedOther + b.other }

        PStackTop ->
            if blockSize b > 0 then
                { s | top = b :: s.top }

            else
                s

        PStackBottom ->
            if blockSize b > 0 then
                { s | bottom = s.bottom ++ [ b ] }

            else
                s

        PStack ->
            { s | sure = mergeBlock b s.sure }

        PHidden ->
            { s | prized = mergeBlock b s.prized }


{-| One copy of a card leaves a place that holds it, if it does.
-}
takeToken : Place -> String -> State -> Maybe State
takeToken from k s =
    let
        less dict =
            if Counts.get k dict > 0 then
                Just (Counts.bump k -1 dict)

            else
                Nothing
    in
    case from of
        PPile name ->
            let
                pile =
                    pileOf name s
            in
            less pile.counts |> Maybe.map (\d -> setPile name { pile | counts = d } s)

        PRevealed ->
            less s.revealed |> Maybe.map (\d -> { s | revealed = d })

        PHidden ->
            less s.prized.counts |> Maybe.map (\d -> { s | prized = { counts = d, other = s.prized.other, hidden = 0, obls = [], forbids = [] } })

        _ ->
            Nothing


oblCounts : Block -> Counts
oblCounts b =
    List.foldl (\( n, _ ) acc -> Counts.bump n 1 acc) Counts.empty b.obls


mergeBlock : Block -> Block -> Block
mergeBlock a b =
    { counts = Counts.add (oblCounts b) (Counts.add (oblCounts a) (Counts.add a.counts b.counts)) |> (\d -> d), other = a.other + b.other, hidden = 0, obls = [], forbids = [] }


single : String -> Block
single k =
    { counts = Counts.bump k 1 Counts.empty, other = 0, hidden = 0, obls = [], forbids = [] }


{-| A chosen card from the deck: a known block gives it for certain, the unknown middle unless every copy is a Prize card.

A card taken out of a stretch known through facts (`obls`) leaves the depths of the other facts as they were. That is exact only if the
deck is shuffled afterwards, which drops those facts. Every search effect seen so far shuffles, but that is an assumption: a search
without a shuffle would make the remaining depths slightly off.

-}
search : Env -> List String -> Place -> ( State, Float ) -> List ( State, Float )
search env names to ( s, p ) =
    let
        contains block k =
            Counts.get k block.counts > 0 || List.any (\( n, _ ) -> n == k) block.obls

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
                    if Counts.get k block.counts > 0 then
                        { block | counts = Counts.bump k -1 block.counts }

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
            case names |> List.filter (\k -> Counts.get k s.sure.counts > 0) |> List.head of
                Just k ->
                    [ ( place to (single k) { s | sure = { counts = Counts.bump k -1 s.sure.counts, other = s.sure.other, hidden = 0, obls = [], forbids = [] } }, p ) ]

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
            names |> List.filter (\k -> Counts.get k mid.counts > 0)

        copies =
            present |> List.map (\k -> Counts.get k mid.counts) |> List.sum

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
            [ ( place to (single k) { s | gone = Counts.bump k 1 s.gone, goneTotal = s.goneTotal + 1 }, p * (1 - allPrized) )
            , ( s, p * allPrized )
            ]
                |> List.filter (\( _, q ) -> q > 0)


{-| Move one card from a place to another; if no card is there, nothing happens.
-}
moveOne : Env -> List String -> Place -> Place -> ( State, Float ) -> List ( State, Float )
moveOne env names from to ( s, p ) =
    case from of
        PStack ->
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
                        ( place to { counts = s.revealed, other = s.revealedOther, hidden = 0, obls = [], forbids = [] } { s | revealed = Counts.empty, revealedOther = 0 }, p )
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

        ShuffleIntoStack pileName ->
            branches
                |> List.map
                    (\( s, p ) ->
                        let
                            pile =
                                pileOf pileName s

                            returned =
                                { counts = pile.counts, other = max 0 pile.other, hidden = 0, obls = [], forbids = [] }
                        in
                        ( { s
                            | piles = Dict.insert pileName emptyPile s.piles
                            , top = []
                            , bottom = []
                            , sure = List.foldl mergeBlock (mergeBlock returned s.sure) (s.top ++ s.bottom)
                          }
                        , p
                        )
                    )

        RevealHidden n ->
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
                                                                        , revealed = Counts.add fromPool.counts (Counts.add fromKnown.counts s.revealed)
                                                                        , revealedOther = s.revealedOther + fromKnown.other + fromPool.other
                                                                        , gone = Counts.add fromPool.counts s.gone
                                                                        , goneTotal = s.goneTotal + blockSize fromPool
                                                                        , prizesTaken = s.prizesTaken + (m - j)
                                                                      }
                                                                    , p * weight * w1 * w2
                                                                    )
                                                                )
                                                    )
                                    )
                    )

        ChangeLimit name n ->
            branches |> List.map (\( s, p ) -> ( { s | used = Dict.insert (slotKey name) (max 0 (get (slotKey name) s.used + n)) s.used }, p ))

        RemoveAny pileName n ->
            branches
                |> List.map
                    (\( s, p ) ->
                        let
                            pile =
                                pileOf pileName s

                            named =
                                Counts.total pile.counts
                        in
                        ( setPile pileName { pile | other = max 0 (pileSize pile - n) - named } s, p )
                    )

        OfferRevealed ->
            branches |> List.map (\( s, p ) -> ( { s | used = Dict.insert pendingKey 1 s.used }, p ))

        CloseOffer ->
            branches |> List.map (\( s, p ) -> ( { s | used = Dict.remove pendingKey s.used }, p ))



-- CONDITIONS


zoneCount : Env -> Zone -> String -> State -> Int
zoneCount env zone k s =
    case zone of
        InPile name ->
            -- A name that is not tracked (only a `when` reads it, from a pile no event writes to) is what the pile held at the start.
            if Counts.isSlot k then
                Counts.get k (pileOf name s).counts

            else
                startCount env name k

        MovedIn name ->
            Counts.get k (pileOf name s).counts - startCount env name k

        Sum zones ->
            List.sum (List.map (\z -> zoneCount env z k s) zones)

        OfferPending ->
            get pendingKey s.used

        InRevealed ->
            Counts.get k s.revealed

        Stacked ->
            List.sum (List.map (\b -> Counts.get k b.counts) (s.top ++ s.bottom))

        _ ->
            0


startCount : Env -> String -> String -> Int
startCount env name k =
    Dict.get name env.start |> Maybe.andThen (Dict.get k) |> Maybe.withDefault 0


inRange : Condition -> Int -> Bool
inRange c n =
    n >= c.atLeast && (c.atMost |> Maybe.map (\m -> n <= m) |> Maybe.withDefault True)


isDeckZone : Zone -> Bool
isDeckZone zone =
    zone == StackTop || zone == StackBottom


amount : Env -> Condition -> State -> Int
amount env c s =
    case c.zone of
        SizeOf name ->
            pileSize (pileOf name s)

        LimitLeft name ->
            get (slotKey name) s.used

        OfferPending ->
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
                if c.zone == StackTop then
                    FromTop

                else
                    FromBottom
        in
        reveal env end c.depth { s | revealed = Counts.empty, revealedOther = 0 }
            |> List.foldl
                (\( looked, w ) ( prob, exp ) ->
                    let
                        n =
                            c.names |> List.map (\k -> Counts.get k looked.revealed) |> List.sum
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


isSizeZone : Zone -> Bool
isSizeZone zone =
    case zone of
        SizeOf _ ->
            True

        LimitLeft _ ->
            True

        _ ->
            False


canFire : Env -> Event -> State -> Bool
canFire env event s =
    List.all (holds env s) event.when
        && (not event.once || get (onceKey event) s.used == 0)
        && List.all (\limit -> get (slotKey limit.name) s.used >= 1) event.limits


slotKey : String -> String
slotKey slot =
    "#slot:" ++ slot


spend : Event -> State -> State
spend event s =
    List.foldl (\limit acc -> { acc | used = bump (slotKey limit.name) -1 acc.used })
        (if event.once then
            { s | used = bump (onceKey event) 1 s.used }

         else
            s
        )
        event.limits


{-| Cards looked at and not placed go back on top.
-}
finish : List ( State, Float ) -> List ( State, Float )
finish branches =
    branches
        |> List.map
            (\( s, p ) ->
                if (Counts.isEmpty s.revealed && s.revealedOther == 0) || get pendingKey s.used > 0 then
                    ( s, p )

                else
                    ( place PStackTop { counts = s.revealed, other = s.revealedOther, hidden = 0, obls = [], forbids = [] } { s | revealed = Counts.empty, revealedOther = 0 }, p )
            )


mergeStates : Env -> List ( State, Float ) -> List ( String, State, Float )
mergeStates env pairs =
    pairs
        |> List.foldl
            (\( s, p ) acc ->
                let
                    key =
                        stateKeyAt env.mask s
                in
                case Dict.get key acc of
                    Just ( s0, p0 ) ->
                        Dict.insert key ( s0, p0 + p ) acc

                    Nothing ->
                        Dict.insert key ( s, p ) acc
            )
            Dict.empty
        |> Dict.toList
        |> List.map (\( key, ( s, p ) ) -> ( key, s, p ))


{-| What playing the event does to a state: where it can end up (with the state's key, worked out once), with what probability.
-}
fireOutcomes : Env -> Event -> State -> List ( String, State, Float )
fireOutcomes env event s =
    [ ( spend event s, 1 ) ]
        |> (\begun -> List.foldl (runAction env) begun event.actions)
        |> finish
        |> mergeStates env


-- SAMPLING (for chains too big to follow exactly)
--
-- The same events and the same card rules, but one path at a time: an event's outcome is drawn at random in proportion to its
-- probability. Nothing peeks at the deck: a path is a sequence of states a player can really be in, and the decision at an
-- optional event is made from the state alone (by playing out both options many times and taking the better average), so the
-- strategy it follows is one a player could follow, and its chance is a fair floor for the best chance.


nextSeed : Int -> Int
nextSeed seed =
    modBy 2147483647 (seed * 48271)


uniform : Int -> Float
uniform seed =
    toFloat seed / 2147483647


{-| Pick one of the ways an action can go, by probability.
-}
pickOutcome : Float -> List ( State, Float ) -> Maybe State
pickOutcome u outcomes =
    let
        total =
            List.sum (List.map Tuple.second outcomes)

        go target rest =
            case rest of
                [] ->
                    Nothing

                ( s, p ) :: more ->
                    if target < p || List.isEmpty more then
                        Just s

                    else
                        go (target - p) more
    in
    go (u * total) outcomes


{-| Play one event on one path: after every action one of its outcomes is drawn (the cross product of all the actions' outcomes is never built).
-}
step : Env -> Event -> State -> Int -> ( State, Int )
step env event s seed =
    let
        one action ( state, sd ) =
            let
                sd2 =
                    nextSeed sd
            in
            ( runAction env action [ ( state, 1 ) ] |> pickOutcome (uniform sd2) |> Maybe.withDefault state, sd2 )

        -- A reveal of n cards is n reveals of one (the same chance, and a handful of outcomes each instead of every possible hand at once).
        singly action =
            case action of
                Reveal end n ->
                    List.repeat (max 1 n) (Reveal end 1)

                other ->
                    [ other ]

        ( done, seedAfter ) =
            List.foldl one ( spend event s, seed ) (List.concatMap singly event.actions)
    in
    ( finish [ ( done, 1 ) ] |> List.head |> Maybe.map Tuple.first |> Maybe.withDefault done, seedAfter )


{-| Play the rest of the events with the simple rule "play every event that can be played", and score the end state.
-}
rollout : Env -> (State -> Float) -> List Event -> State -> Int -> ( Float, Int )
rollout env value events s seed =
    case events of
        [] ->
            ( value s, seed )

        event :: rest ->
            if canFire env event s then
                let
                    ( s2, seed2 ) =
                        step env event s seed
                in
                rollout env value rest s2 seed2

            else
                rollout env value rest s seed


averageRollouts : Env -> (State -> Float) -> List Event -> State -> Int -> Int -> ( Float, Int )
averageRollouts env value events s count seed =
    let
        go n total sd =
            if n <= 0 then
                ( total / toFloat count, sd )

            else
                let
                    ( v, sd2 ) =
                        rollout env value events s sd
                in
                go (n - 1) (total + v) sd2
    in
    go count 0 seed


type alias Walk =
    { state : State, seed : Int, memo : Dict ( Int, String ) Bool, fired : List Bool }


{-| One path through all events. At an optional event that can be played: play it if that is not worse on average (from this state).
-}
walk : Env -> (State -> Float) -> Maybe (Int -> State -> Maybe Bool) -> Int -> List ( Int, Event ) -> Walk -> Walk
walk env value known rollouts pairs w =
    case pairs of
        [] ->
            { w | fired = List.reverse w.fired }

        ( i, event ) :: rest ->
            let
                skipIt =
                    walk env value known rollouts rest { w | fired = False :: w.fired }

                playIt memo seed =
                    let
                        ( s2, seed2 ) =
                            step env event w.state seed
                    in
                    walk env value known rollouts rest { w | state = s2, seed = seed2, memo = memo, fired = True :: w.fired }
            in
            if not (canFire env event w.state) then
                skipIt

            else if not event.optional then
                playIt w.memo w.seed

            else if value w.state >= 1 - 1.0e-12 then
                -- Already certain: playing cannot add anything.
                skipIt

            else
                let
                    key =
                        ( i, stateKeyAt env.full w.state )
                in
                case Dict.get key w.memo of
                    Just True ->
                        playIt w.memo w.seed

                    Just False ->
                        skipIt

                    Nothing ->
                        case known |> Maybe.andThen (\decided -> decided i w.state) of
                            Just True ->
                                playIt (Dict.insert key True w.memo) w.seed

                            Just False ->
                                walk env value known rollouts rest { w | memo = Dict.insert key False w.memo, fired = False :: w.fired }

                            Nothing ->
                              if rollouts <= 0 then
                                -- No rollouts allowed here: play it.
                                playIt (Dict.insert key True w.memo) w.seed

                              else
                                let
                                    later =
                                        List.map Tuple.second rest

                                    ( afterPlay, seed1 ) =
                                        step env event w.state w.seed

                                    ( playValue, seed2 ) =
                                        averageRollouts env value later afterPlay rollouts seed1

                                    ( skipValue, seed3 ) =
                                        averageRollouts env value later w.state rollouts seed2
                                in
                                if playValue >= skipValue then
                                    playIt (Dict.insert key True w.memo) seed3

                                else
                                    walk env value known rollouts rest { w | seed = seed3, memo = Dict.insert key False w.memo, fired = False :: w.fired }


{-| A bounded result with the left-out states sampled: each path starts at one of them (chosen in proportion to its probability under
the chosen play), plays the rest of the events (the exact run's best play where it has one, otherwise "play it"), and is scored.
The answer is the followed (exact) part plus the left-out probability times the average score, so its error is only as big as the
left-out share, and it stays between the bounds.
-}
sampleTail :
    Env
    -> Options
    -> Input
    -> (Int -> State -> Maybe Bool)
    -> List { layer : Int, state : State, mass : Float }
    -> Result_
    -> Result_
sampleTail env options input decided dropped base =
    let
        events =
            List.indexedMap Tuple.pair input.events

        first =
            List.head input.goals

        value s =
            first |> Maybe.map (\g -> Tuple.first (goalIn env g s)) |> Maybe.withDefault 0

        entries =
            Array.fromList dropped

        cumulative =
            dropped
                |> List.foldl (\e ( running, acc ) -> ( running + e.mass, (running + e.mass) :: acc )) ( 0, [] )
                |> (\( total_, acc ) -> ( total_, Array.fromList (List.reverse acc) ))

        lostTotal =
            Tuple.first cumulative

        sums =
            Tuple.second cumulative

        -- The first entry whose running total passes the target.
        locate target low high =
            if low >= high then
                low

            else
                let
                    mid =
                        (low + high) // 2
                in
                if (Array.get mid sums |> Maybe.withDefault 0) > target then
                    locate target low mid

                else
                    locate target (mid + 1) high

        tailRollouts =
            8

        n =
            max 1 options.samples

        zeros =
            List.map (\_ -> 0) input.goals

        run1 _ acc =
            let
                sd1 =
                    nextSeed acc.seed

                entry =
                    Array.get (min (Array.length entries - 1) (locate (uniform sd1 * lostTotal) 0 (Array.length entries))) entries

                done =
                    case entry of
                        Just e ->
                            walk env value (Just decided) tailRollouts (List.drop e.layer events) { state = e.state, seed = sd1, memo = acc.memo, fired = [] }

                        Nothing ->
                            { state = acc.lastState, seed = sd1, memo = acc.memo, fired = [] }

                scored =
                    List.map (\g -> goalIn env g done.state) input.goals

                firstProb =
                    List.head scored |> Maybe.map Tuple.first |> Maybe.withDefault 0
            in
            { seed = nextSeed done.seed
            , memo = done.memo
            , lastState = done.state
            , goals = List.map2 (\a ( p, _ ) -> a + p) acc.goals scored
            , expected = List.map2 (\a ( _, e ) -> a + e) acc.expected scored
            , sum = acc.sum + firstProb
            , squares = acc.squares + firstProb * firstProb
            }
    in
    case dropped of
        [] ->
            base

        firstEntry :: _ ->
            let
                total =
                    List.foldl run1 { seed = options.seed, memo = Dict.empty, lastState = firstEntry.state, goals = zeros, expected = zeros, sum = 0, squares = 0 } (List.range 1 n)

                nf =
                    toFloat n

                mean =
                    total.sum / nf

                variance =
                    max 0 (total.squares / nf - mean * mean) * nf / max 1 (nf - 1)

                clip lo hi x =
                    max lo (min hi x)
            in
            { base
                | goals = List.map3 (\low hi g -> clip low hi (low + lostTotal * g / nf)) base.goals base.high total.goals
                , expected = List.map2 (\low e -> low + lostTotal * e / nf) base.expected total.expected
                , method = Refined
                , samples = n
                , standardError = lostTotal * sqrt (variance / nf)
            }


{-| The chain estimated by `options.samples` paths. Goals and the standard error are of the first goal's chance.
-}
sample : Env -> Options -> Input -> State -> Maybe (Int -> State -> Maybe Bool) -> Maybe String -> Result_
sample env options input start known failure =
    let
        events =
            List.indexedMap Tuple.pair input.events

        first =
            List.head input.goals

        value s =
            first |> Maybe.map (\g -> Tuple.first (goalIn env g s)) |> Maybe.withDefault 0

        rollouts =
            8

        n =
            max 1 options.samples

        zeros =
            List.map (\_ -> 0) input.goals

        run1 _ acc =
            let
                done =
                    walk env value known rollouts events { state = start, seed = acc.seed, memo = acc.memo, fired = [] }

                scored =
                    List.map (\g -> goalIn env g done.state) input.goals

                firstProb =
                    List.head scored |> Maybe.map Tuple.first |> Maybe.withDefault 0
            in
            { seed = nextSeed done.seed
            , memo = done.memo
            , goals = List.map2 (\a ( p, _ ) -> a + p) acc.goals scored
            , expected = List.map2 (\a ( _, e ) -> a + e) acc.expected scored
            , fired = List.map2 (\a f -> if f then a + 1 else a) acc.fired (done.fired ++ List.repeat (List.length input.events - List.length done.fired) False)
            , sum = acc.sum + firstProb
            , squares = acc.squares + firstProb * firstProb
            }

        total =
            List.foldl run1
                { seed = options.seed, memo = Dict.empty, goals = zeros, expected = zeros, fired = List.map (\_ -> 0) input.events, sum = 0, squares = 0 }
                (List.range 1 n)

        nf =
            toFloat n

        mean =
            total.sum / nf

        variance =
            max 0 (total.squares / nf - mean * mean) * nf / max 1 (nf - 1)
    in
    { fired = List.map (\c -> c / nf) total.fired
    , goals = List.map (\g -> g / nf) total.goals
    , expected = List.map (\e -> e / nf) total.expected
    , states = 0
    , totalStates = 0
    , totalTransitions = 0
    , layerSizes = []
    , layerEdges = []
    , decisions = []
    , method = Sampled
    , samples = n
    , standardError = sqrt (variance / nf)
    , exactFailure = failure
    , high = List.map (\_ -> 1) input.goals
    , floor = List.map (\_ -> 0) input.goals
    , lostMass = 0
    }


{-| What a player in this state can see, as a sentence.
-}
describe : Env -> State -> String
describe env s =
    let
        label k =
            Dict.get k env.labels |> Maybe.withDefault k

        counts =
            countsWithout []

        -- What no later event or goal reads is left out of the picture (the state stands for every history that differs only there).
        countsWithout dead dict =
            env.tracked
                |> List.filter (\k -> Counts.get k dict > 0 && not (List.member k dead) && not (List.member k env.mask.deadNames))
                |> List.map (\k -> label k ++ " ×" ++ String.fromInt (Counts.get k dict))
                |> String.join ", "

        shownCounts name dict =
            let
                told k =
                    case ( Dict.get name env.mask.piles, Counts.slotIndex k ) of
                        ( Just pm, Just i ) ->
                            Bitwise.and (Bitwise.shiftRightBy i pm.live) 1 == 1

                        _ ->
                            True
            in
            env.tracked
                |> List.filter (\k -> Counts.get k dict > 0 && told k)
                |> List.map (\k -> label k ++ " ×" ++ String.fromInt (Counts.get k dict))
                |> String.join ", "

        pileNames =
            List.filter (\n -> Dict.member n s.piles) [ "hand", "board", "discard" ]
                ++ (Dict.keys s.piles |> List.filter (\n -> not (List.member n [ "hand", "board", "discard" ])))

        pileParts =
            pileNames
                |> List.map
                    (\name ->
                        let
                            pile =
                                pileOf name s
                        in
                        if Dict.member name env.start then
                            part ("put on the " ++ name ++ ":") (shownCounts name (Counts.map2 (\a b -> max 0 (a - b)) pile.counts (Counts.fromDict (Dict.get name env.start |> Maybe.withDefault Dict.empty))))

                        else
                            part ("in " ++ name ++ ":") (shownCounts name pile.counts)
                    )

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
    ]
        ++ pileParts
        ++ [ part "already played:" (s.used |> Dict.toList |> List.filter (\( k, v ) -> String.startsWith "#" k && not (String.startsWith "#@" k) && v > 0 && (env.mask.usedLive |> Maybe.map (List.member k) |> Maybe.withDefault True)) |> List.map (\( k, _ ) -> String.dropLeft 1 k) |> String.join ", ")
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
        ++ "). Do not retry the same request. Split it: one call per question (the order; the playbook after a reveal; `cases` for the unknowns such as Prize configurations), put what is certain into in_play / hand / facts instead of events, replace a `choose` between equal options with one `A|B` move, merge actions that are always used together, and drop actions that cannot change the goal. (For `events` / `alternatives`, `simulate: \"auto\"` (the default) answers with bounds or an estimate instead of refusing; a `choose_order` is always exact.)"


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
    , -- The piles at the start, by name: the copies of each card (the cards the chain does not name need not be listed) and how many cards in all.
      piles : Dict String { counts : Dict String Int, size : Int }
    , -- Uses left of each named limit at the start.
      limits : Dict String Int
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
                (List.map .names (List.filter (\c -> not (isSizeZone c.zone)) (List.concatMap .when input.events ++ input.goals))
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
            { e | when = List.map rnCondition e.when, actions = List.map rnAction e.actions }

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
            , piles = Dict.map (\_ pile -> { pile | counts = rnDict pile.counts }) input.piles
            , labels = labels
            , events = List.map rnEvent input.events
            , goals = List.map rnCondition input.goals
            , topRegion = rnRegion input.topRegion
            , bottomRegion = rnRegion input.bottomRegion
          }
        , List.map (List.map labelOf) groups
        )


run : Input -> Result String Result_
run =
    runWith defaultOptions


runWith : Options -> Input -> Result String Result_
runWith options input =
    let
        ( merged, groups ) =
            mergeEquivalentNames input

        biggest =
            List.maximum (input.pool :: input.prizes :: List.map .size (Dict.values input.piles)) |> Maybe.withDefault 0
    in
    if biggest > maxKeyNumber then
        Err ("A pool or pile of more than " ++ String.fromInt maxKeyNumber ++ " cards is not supported.")

    else
        runChecked options merged groups


runChecked : Options -> Input -> List (List String) -> Result String Result_
runChecked options merged groups =
    slotted merged
        |> Result.andThen (runPlain options)
        |> Result.mapError
            (\message ->
                if List.isEmpty groups then
                    message

                else
                    message ++ " (Names that are always used together were already merged into one: " ++ String.join "; " (List.map (String.join " + ") groups) ++ ".)"
            )


{-| The card names the chain tells apart, in order of first mention: every name a goal, a condition or a move reads, except a card a
`when` only reads from a pile no event writes to (see `isConstantRead`), which is read as it was at the start.
-}
trackedNames : Input -> List String
trackedNames input =
    let
        groupNames g =
            List.map Tuple.first g.has ++ List.map Tuple.first g.forbid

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
                    if isSizeZone c.zone then
                        []

                    else
                        c.names
                )
                (List.filter (\c -> not (isConstantRead c)) (List.concatMap .when input.events) ++ input.goals)
                ++ List.concatMap (\e -> List.concatMap names e.actions) input.events
                ++ List.concatMap groupNames [ input.topRegion, input.bottomRegion ]

        -- A pile the chain never puts revealed cards into, shuffles into the stack or takes unnamed cards from only changes through
        -- named moves: a card that only a `when` reads from it is constant there, so it is read as it was at the start.
        unstablePiles =
            input.events
                |> List.concatMap .actions
                |> List.filterMap
                    (\action ->
                        case action of
                            Rest (PPile name) ->
                                Just name

                            ShuffleIntoStack name ->
                                Just name

                            RemoveAny name _ ->
                                Just name

                            _ ->
                                Nothing
                    )

        isConstantRead c =
            case c.zone of
                InPile name ->
                    not (List.member name unstablePiles)

                _ ->
                    False

        constantNames =
            List.concatMap .when input.events
                |> List.filter isConstantRead
                |> List.concatMap .names

        result =
            otherNames
                |> List.foldl
                    (\k acc ->
                        if List.member k acc then
                            acc

                        else
                            acc ++ [ k ]
                    )
                    []

    in
    result


{-| Rename the tracked names to slot names (see `Counts`), so that the engine reads a count by position. Everything that names a card is
renamed: the facts, the piles, the events, the goals, the regions and the labels (which keep the real names for the answer).
More than `Counts.maxSlots` names is the one refusal that the representation needs.
-}
slotted : Input -> Result String Input
slotted input =
    let
        tracked =
            trackedNames input

        mapping =
            tracked |> List.indexedMap (\i k -> ( k, Counts.slotName i )) |> Dict.fromList

        rn k =
            Dict.get k mapping |> Maybe.withDefault k

        rnDict d =
            Dict.foldl (\k v acc -> Dict.update (rn k) (\old -> Just (Maybe.withDefault 0 old + v)) acc) Dict.empty d

        rnCondition c =
            { c | names = List.map rn c.names }

        rnRegion region =
            { has = List.map (\( n, d ) -> ( rn n, d )) region.has, forbid = List.map (\( n, d ) -> ( rn n, d )) region.forbid }

        rnAction a =
            case a of
                Move m ->
                    Move { m | names = List.map rn m.names }

                other ->
                    other

        rnEvent e =
            { e | when = List.map rnCondition e.when, actions = List.map rnAction e.actions }

        labelOf k =
            Dict.get k input.labels |> Maybe.withDefault k
    in
    if List.length tracked > Counts.maxSlots then
        Err
            ("The chain mentions more than "
                ++ String.fromInt Counts.maxSlots
                ++ " different cards (names): "
                ++ String.join ", " (List.map labelOf tracked)
                ++ ". Reduce the names: cards the chain does not need to tell apart (two disruption Items, two Energy types that only count) merge into one name when EVERY condition, goal and move writes them together as `A|B`, so write them that way everywhere; discard fodder can be `remove_any` instead of named cards; a Pokémon that is already in play and only has to BE there is not counted when it is only tested in a pile no event writes to; or split the question."
            )

    else
        Ok
            { input
                | unseen = rnDict input.unseen
                , sure = rnDict input.sure
                , prized = rnDict input.prized
                , piles = Dict.map (\_ pile -> { pile | counts = rnDict pile.counts }) input.piles
                , labels = Dict.foldl (\k v acc -> Dict.insert (rn k) v acc) Dict.empty (List.foldl (\k acc -> Dict.insert k (labelOf k) acc) input.labels tracked)
                , top = List.map rn input.top
                , bottom = List.map rn input.bottom
                , topRegion = rnRegion input.topRegion
                , bottomRegion = rnRegion input.bottomRegion
                , events = List.map rnEvent input.events
                , goals = List.map rnCondition input.goals
            }


runPlain : Options -> Input -> Result String Result_
runPlain options input =
    let
        tracked =
            trackedNames input

        pileNames =
            pilesUsed (Dict.keys input.piles) input.events input.goals

        env =
            { tracked = tracked, unseen = Counts.fromDict (Dict.map (\k c -> max 0 (c - get k input.sure - get k placedCounts - get k groupCounts)) input.unseen), pool = input.pool - sureTotal - List.length placedNames - groupKnown - topInfo.settledUnnamed - bottomInfo.settledUnnamed, prizes = input.prizes, start = Dict.map (\_ pile -> pile.counts) input.piles, labels = input.labels, mask = fullMask tracked pileNames, full = fullMask tracked pileNames }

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
                    [ { counts = List.foldl (\k acc -> Counts.bump k 1 acc) Counts.empty hasNames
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
                    [ { counts = Counts.empty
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
                { counts = Counts.bump k 1 Counts.empty, other = 0, hidden = 0, obls = [], forbids = [] }

            else
                { counts = Counts.empty, other = 1, hidden = 0, obls = [], forbids = [] }

        prizedTracked =
            Dict.filter (\k _ -> List.member k tracked) input.prized

        prizedOther =
            List.sum (Dict.values input.prized) - List.sum (Dict.values prizedTracked)

        sureTracked =
            Dict.filter (\k _ -> List.member k tracked) input.sure

        start =
            { -- A hand card the chain never names is not tracked: it is one of the `handSize` cards that are only counted (so a hand reset returns it to the deck as an unnamed card).
              piles = startPiles
            , revealed = Counts.empty
            , revealedOther = 0
            , top = List.map blockOf input.top ++ topRegionBlocks
            , bottom = bottomRegionBlocks ++ List.map blockOf input.bottom
            , gone = Counts.empty
            , goneTotal = 0
            , sure = { counts = Counts.fromDict sureTracked, other = sureTotal - List.sum (Dict.values sureTracked), hidden = 0, obls = [], forbids = [] }
            , prizesTaken = 0
            , prized = { counts = Counts.fromDict prizedTracked, other = prizedOther, hidden = 0, obls = [], forbids = [] }
            , used = Dict.foldl (\n m acc -> Dict.insert (slotKey n) m acc) Dict.empty limitsAtStart
            }

        -- The chain's own list first; a name only the events mention starts at the first maximum given for it.
        limitsAtStart =
            List.foldl (\l acc -> if Dict.member l.name acc then acc else Dict.insert l.name l.max acc) input.limits (List.concatMap .limits input.events)

        startPiles =
            input.piles
                |> Dict.map
                    (\_ pile ->
                        let
                            named =
                                Counts.fromDict pile.counts
                        in
                        { counts = named, other = pile.size - Counts.total named }
                    )

        startKey =
            stateKeyAt (maskAt 0) start

        -- One mask for each layer (the states before event `i`; the last for the states after the final event), told apart by a number.
        masks =
            let
                raw =
                    if options.project then
                        List.map (maskBefore pileNames tracked input.events input.goals) (List.range 0 (List.length input.events))

                    else
                        List.map (\_ -> fullMask tracked pileNames) (List.range 0 (List.length input.events))

                distinct =
                    List.foldl (\m acc -> if List.member m acc then acc else acc ++ [ m ]) [] raw

                indexOf m =
                    distinct |> List.indexedMap Tuple.pair |> List.filter (\( _, d ) -> d == m) |> List.head |> Maybe.map Tuple.first |> Maybe.withDefault 0
            in
            raw
                |> List.map
                    (\m ->
                        { m
                            | tag =
                                if options.project then
                                    String.fromInt (indexOf m) ++ ":"

                                else
                                    ""
                        }
                    )

        maskAt i =
            List.drop i masks |> List.head |> Maybe.withDefault (fullMask tracked pileNames)

        -- Events that are the same (the passes `choose_order` is written out into repeat every action) share one cache slot:
        -- what an event does to a state does not depend on where in the chain it sits, and the states of one pass come back in the next.
        slots =
            input.events
                |> List.indexedMap (\i e -> input.events |> List.indexedMap Tuple.pair |> List.filter (\( j, e2 ) -> e2 == e && (maskAt (j + 1)).tag == (maskAt (i + 1)).tag) |> List.head |> Maybe.map Tuple.first |> Maybe.withDefault i)

        -- Every state gets a number the first time it is met (its key is a long text: compared and kept once, here), and
        -- the layers, the transitions and the passes over them only use the number. `states` holds one copy of each state.
        intern key s pool =
            case Dict.get key pool.ids of
                Just id ->
                    ( id, pool )

                Nothing ->
                    ( pool.next, { ids = Dict.insert key pool.next pool.ids, states = Dict.insert pool.next s pool.states, next = pool.next + 1 } )

        -- With `Auto` the run never refuses for size: the states that carry the least probability are left out instead, and the answer
        -- is given as bounds (what was left out can only add what the goal could still reach, between nothing and everything).
        pruneOn =
            options.simulate == Auto || options.simulate == Bounds

        weightOf weights id =
            Dict.get id weights |> Maybe.withDefault 0

        limitTransitions =
            case options.simulate of
                Never ->
                    maxTransitions

                Auto ->
                    min maxTransitions options.exactTransitions

                Bounds ->
                    min maxTransitions options.exactTransitions

                Always ->
                    0

        -- The exact run was given up (too big, or sampling was asked for): estimate by sampling.
        fallback known message =
            case options.simulate of
                Never ->
                    Err message

                _ ->
                    Ok (sample env options input start known (if options.simulate == Auto then Just message else Nothing))

        -- A bounded answer whose bounds are too far apart is no use: estimate by sampling instead.
        finished refine r =
            case ( r.method, List.head r.high, List.head r.goals ) of
                ( Bounded, Just hi, Just lo ) ->
                    if hi - lo > options.maxBoundsWidth && options.simulate == Auto then
                        if r.lostMass > 0.5 then
                            -- Most of the probability was left out: the followed part says little, sample the whole chain.
                            fallback Nothing ("Too many states to follow exactly; with the least likely ones left out the first goal's chance is only known to lie between " ++ String.fromFloat lo ++ " and " ++ String.fromFloat hi ++ ".")

                        else
                            Ok (refine r)

                    else
                        Ok r

                _ ->
                    Ok r

        -- Every state a player can be in before each event, and where each event can take it.
        build events slotList memo pool total edges layer weights lost layerSizes transitions =
            case ( events, slotList ) of
                ( event :: rest, slot :: restSlots ) ->
                    let
                        layerIndex =
                            List.length input.events - List.length events

                        nextMask =
                            maskAt (layerIndex + 1)

                        maskChanges =
                            (maskAt layerIndex).tag /= nextMask.tag

                        envNext =
                            { env | mask = nextMask }

                        cached =
                            Dict.get slot memo |> Maybe.withDefault Dict.empty

                        -- Most likely states first: when the layer's share of the budget runs out, the rest are left out.
                        layerBudget =
                            if pruneOn then
                                min (limitTransitions - edges) (max 2000 ((limitTransitions - edges) * 2 // max 1 (List.length events)))

                            else
                                limitTransitions - edges

                        folded =
                            layer
                                |> Dict.toList
                                |> (if pruneOn then
                                        List.sortBy (\( id, _ ) -> negate (weightOf weights id))

                                    else
                                        identity
                                   )
                                |> List.foldl
                                    (\( id, s ) { acc, known, n, pl } ->
                                        if n > layerBudget then
                                            -- Over the limit: the answer will be refused, so do no more work in this layer.
                                            { acc = acc, known = known, n = n, pl = pl }

                                        else
                                            case Dict.get id known of
                                                Just t ->
                                                    { acc = ( id, t ) :: acc, known = known, n = n + List.length t.outcomes, pl = pl }

                                                Nothing ->
                                                    let
                                                        ( t0, pl2 ) =
                                                            if canFire env event s then
                                                                fireOutcomes envNext event s
                                                                    |> List.foldr
                                                                        (\( key, s2, p ) ( outs, pl1 ) ->
                                                                            let
                                                                                ( id2, pl1b ) =
                                                                                    intern key s2 pl1
                                                                            in
                                                                            ( ( id2, p ) :: outs, pl1b )
                                                                        )
                                                                        ( [], pl )
                                                                    |> (\( outs, pl1 ) -> ( { canFire = True, optional = event.optional, eager = event.once, outcomes = outs, skip = 0 }, pl1 ))

                                                            else
                                                                ( { canFire = False, optional = False, eager = False, outcomes = [], skip = 0 }, pl )

                                                        -- Where the state stands in the next layer if the event is not played: the same state, with that layer's key.
                                                        ( skipId, pl3 ) =
                                                            if (not t0.canFire || t0.optional) && maskChanges then
                                                                intern (stateKeyAt nextMask s) s pl2

                                                            else
                                                                ( id, pl2 )

                                                        t =
                                                            { t0 | skip = skipId }
                                                    in
                                                    { acc = ( id, t ) :: acc, known = Dict.insert id t known, n = n + List.length t.outcomes, pl = pl3 }
                                    )
                                    { acc = [], known = cached, n = 0, pl = pool }

                        perState =
                            folded.acc

                        cachedAfter =
                            folded.known

                        layerEdges =
                            folded.n

                        poolAfter =
                            folded.pl

                        perStateInOrder =
                            List.reverse perState

                        expandedIds =
                            Dict.fromList perStateInOrder

                        lostHere =
                            if pruneOn then
                                Dict.foldl
                                    (\id _ acc ->
                                        if Dict.member id expandedIds then
                                            acc

                                        else
                                            acc + weightOf weights id
                                    )
                                    0
                                    layer

                            else
                                0

                        nextWeights =
                            if pruneOn then
                                perStateInOrder
                                    |> List.foldl
                                        (\( id, t ) acc ->
                                            let
                                                w =
                                                    weightOf weights id

                                                add k x d =
                                                    Dict.insert k (weightOf d k + x) d

                                                kept =
                                                    if not t.canFire || t.optional then
                                                        add t.skip w acc

                                                    else
                                                        acc
                                            in
                                            List.foldl (\( id2, p ) inner -> add id2 (w * p) inner) kept t.outcomes
                                        )
                                        Dict.empty

                            else
                                Dict.empty

                        nextLayer =
                            perStateInOrder
                                |> List.foldl
                                    (\( id, t ) acc ->
                                        let
                                            kept =
                                                if not t.canFire || t.optional then
                                                    case Dict.get id layer of
                                                        Just s ->
                                                            Dict.insert t.skip s acc

                                                        Nothing ->
                                                            acc

                                                else
                                                    acc
                                        in
                                        List.foldl
                                            (\( id2, _ ) inner ->
                                                case Dict.get id2 poolAfter.states of
                                                    Just s2 ->
                                                        Dict.insert id2 s2 inner

                                                    Nothing ->
                                                        inner
                                            )
                                            kept
                                            t.outcomes
                                    )
                                    Dict.empty
                    in
                    if total + Dict.size nextLayer > maxStates || (not pruneOn && edges + layerEdges > limitTransitions) then
                        { sizes = List.reverse (Dict.size layer :: layerSizes), last = layer, pool = poolAfter, lost = lost, transitions = List.reverse transitions, overflow = Just (overflowMessage event (total + Dict.size nextLayer) (edges + layerEdges) (List.length layerSizes + 1)) }

                    else
                        build rest restSlots (Dict.insert slot cachedAfter memo) poolAfter (total + Dict.size nextLayer) (edges + layerEdges) nextLayer nextWeights (lost + lostHere) (Dict.size layer :: layerSizes) (Dict.fromList perStateInOrder :: transitions)

                _ ->
                    { sizes = List.reverse (Dict.size layer :: layerSizes), last = layer, pool = pool, lost = lost, transitions = List.reverse transitions, overflow = Nothing }

        objective =
            List.head input.goals

        valueAtEnd s =
            objective |> Maybe.map (\g -> Tuple.first (goalIn env g s)) |> Maybe.withDefault 0
    in
    if input.pool <= 0 then
        Err "The pool of unseen cards is empty."

    else if impossibleRegion then
        Err "The facts about the top or the bottom of the deck cannot all hold (more copies than places, or a card both required and forbidden in the same place)."

    else if List.length tracked > Counts.maxSlots then
        Err
            ("The chain mentions more than " ++ String.fromInt Counts.maxSlots ++ " different cards (names): "
                ++ String.join ", " (List.map (\k -> Dict.get k env.labels |> Maybe.withDefault k) tracked)
                ++ ". Reduce the names: cards the chain does not need to tell apart (two disruption Items, two Energy types that only count) merge into one name when EVERY condition, goal and move writes them together as `A|B`, so write them that way everywhere; discard fodder can be `remove_any` instead of named cards; a Pokémon that is already in play and only has to BE there is not counted when it is only tested in a pile no event writes to; or split the question."
            )

    else if List.any (\c -> isDeckZone c.zone) (List.concatMap .when input.events) then
        Err "Conditions on the top or bottom of the deck are for goals only."

    else
        let
            ( startId, pool0 ) =
                intern startKey start { ids = Dict.empty, states = Dict.empty, next = 0 }

            built =
                build input.events slots Dict.empty pool0 1 0 (Dict.singleton startId start) (Dict.singleton startId 1) 0 [] []
        in
        case built.overflow of
            Just message ->
                fallback Nothing message

            Nothing ->
                let
                    layerSizes =
                        built.sizes

                    lastLayer =
                        built.last

                    pool =
                        built.pool

                    transitions =
                        built.transitions

                    -- Backward: how good is each state, and what to do at a choice.
                    ( lowValues, policy ) =
                        List.foldr
                            (\trans ( below, chosen ) ->
                                let
                                    here =
                                        trans
                                            |> Dict.map
                                                (\key t ->
                                                    let
                                                        skip =
                                                            Dict.get t.skip below |> Maybe.withDefault 0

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
                    forward =
                        List.foldl
                            (\( layerIndex, ( trans, choice ) ) acc ->
                                let
                                    moved =
                                        acc.mass
                                            |> Dict.toList
                                            |> List.foldl
                                                (\( key, m ) step_ ->
                                                    case ( Dict.get key trans, Dict.get key choice ) of
                                                        ( Just t, Just c ) ->
                                                            if t.canFire && c.fire then
                                                                { step_
                                                                    | next = List.foldl (\( k2, p ) inner -> Dict.insert k2 (Maybe.withDefault 0 (Dict.get k2 inner) + m * p) inner) step_.next t.outcomes
                                                                    , fired = step_.fired + m
                                                                    , seen =
                                                                        if t.optional then
                                                                            ( key, m, c ) :: step_.seen

                                                                        else
                                                                            step_.seen
                                                                }

                                                            else
                                                                { step_
                                                                    | next = Dict.insert t.skip (Maybe.withDefault 0 (Dict.get t.skip step_.next) + m) step_.next
                                                                    , seen =
                                                                        if t.canFire && t.optional then
                                                                            ( key, m, c ) :: step_.seen

                                                                        else
                                                                            step_.seen
                                                                }

                                                        _ ->
                                                            -- A state left out of the run: its probability is not followed (it is the `lostMass`); kept to sample it.
                                                            { step_ | dropped = ( layerIndex, key, m ) :: step_.dropped }
                                                )
                                                { next = Dict.empty, fired = 0, seen = [], dropped = [] }
                                in
                                { mass = moved.next, fired = acc.fired ++ [ moved.fired ], rows = acc.rows ++ [ moved.seen ], dropped = moved.dropped ++ acc.dropped }
                            )
                            { mass = Dict.singleton startId 1, fired = [], rows = [], dropped = [] }
                            (List.indexedMap Tuple.pair (List.map2 Tuple.pair transitions policy))

                    endMass =
                        forward.mass

                    firedMasses =
                        forward.fired

                    decisionRows =
                        forward.rows

                    finalStates =
                        endMass |> Dict.toList |> List.filterMap (\( key, m ) -> Dict.get key lastLayer |> Maybe.map (\s -> ( s, m )))

                    over g =
                        finalStates |> List.map (\( s, m ) -> ( m, goalIn env g s ))

                    -- What each later optional event would give from the same state, by skipping the ones before it.
                    optionsAt layerIndex key =
                        let
                            go j acc key_ =
                                case ( List.drop j input.events |> List.head, List.drop j policy |> List.head ) of
                                    ( Just event, Just layer ) ->
                                        let
                                            here =
                                                Dict.get key_ layer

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
                                            -- Skipping the event: the state is the same one, as the next layer knows it.
                                            let
                                                skipped =
                                                    List.drop j transitions |> List.head |> Maybe.andThen (Dict.get key_) |> Maybe.map .skip |> Maybe.withDefault key_
                                            in
                                            go (j + 1) acc2 skipped

                                        else
                                            acc2

                                    _ ->
                                        acc
                        in
                        go layerIndex [] key

                    situationsOf layerIndex rows =
                        let
                            layerStates =
                                pool.states
                        in
                        rows
                            |> List.filterMap
                                (\( key, m, c ) ->
                                    Dict.get key layerStates
                                        |> Maybe.map (\s -> { text = describe { env | mask = maskAt layerIndex } s, probability = m, play = c.fire, ifPlayed = c.ifPlayed, ifSkipped = c.ifSkipped, options = optionsAt layerIndex key })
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

                    -- What the followed states already know: the best play in a state of layer `i` (the event it stands before), by its key.
                    decidedBefore i st =
                        Dict.get (stateKeyAt (maskAt i) st) pool.ids
                            |> Maybe.andThen (\id -> List.drop i policy |> List.head |> Maybe.andThen (Dict.get id))
                            |> Maybe.andThen (\d -> if d.can then Just d.fire else Nothing)

                    -- The states left out, each with its layer and probability (under the chosen play), sampled to tighten the bounds.
                    refineWith r =
                        sampleTail env options input decidedBefore
                            (forward.dropped
                                |> List.filterMap
                                    (\( layerIndex, id, m ) ->
                                        Dict.get id pool.states |> Maybe.map (\st -> { layer = layerIndex, state = st, mass = m })
                                    )
                            )
                            r

                    lows =
                        input.goals |> List.map (\g -> over g |> List.map (\( m, ( prob, _ ) ) -> m * prob) |> List.sum)

                    -- What the best play could reach if every state left out were a sure win (a second pass over the same layers).
                    highFirst =
                        if built.lost <= 0 then
                            0

                        else
                            List.foldr
                                (\trans below ->
                                    trans
                                        |> Dict.map
                                            (\key t ->
                                                let
                                                    skip =
                                                        Dict.get t.skip below |> Maybe.withDefault 1

                                                    fire =
                                                        t.outcomes |> List.map (\( k, p ) -> p * (Dict.get k below |> Maybe.withDefault 1)) |> List.sum
                                                in
                                                if not t.canFire then
                                                    skip

                                                else if t.optional then
                                                    max fire skip

                                                else
                                                    fire
                                            )
                                )
                                (Dict.map (\_ s -> valueAtEnd s) lastLayer)
                                transitions
                                |> Dict.get startId
                                |> Maybe.withDefault 1

                    lostMass =
                        if built.lost <= 0 then
                            0

                        else
                            max 0 (1 - List.sum (Dict.values endMass))
                in
                finished refineWith
                    { fired = firedMasses
                    , goals = lows
                    , expected = input.goals |> List.map (\g -> over g |> List.map (\( m, ( _, exp ) ) -> m * exp) |> List.sum)
                    , states = Dict.size lastLayer
                    , totalStates = List.sum layerSizes
                    , totalTransitions = List.sum (List.map (\d -> Dict.foldl (\_ t n -> n + List.length t.outcomes) 0 d) transitions)
                    , layerSizes = layerSizes
                    , layerEdges = List.map (\d -> Dict.foldl (\_ t n -> n + List.length t.outcomes) 0 d) transitions
                    , decisions = List.filter (\d -> List.member True (List.take 1 (List.drop (d.event - 1) optionalEvents))) decisions
                    , method = if lostMass > 1.0e-9 then Bounded else Exact
                    , samples = 0
                    , standardError = 0
                    , exactFailure = Nothing
                    , high =
                        List.indexedMap
                            (\i low ->
                                if i == 0 then
                                    max low highFirst

                                else
                                    min 1 (low + lostMass)
                            )
                            lows
                    , floor = lows
                    , lostMass = lostMass
                    }

