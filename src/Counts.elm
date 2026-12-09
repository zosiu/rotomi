module Counts exposing
    ( Counts
    , add
    , bump
    , empty
    , filterSlots
    , fromDict
    , get
    , indexedFoldr
    , isEmpty
    , isSlot
    , map2
    , maxSlots
    , slotIndex
    , slotName
    , slotNames
    , subtract
    , sumWhere
    , total
    , without
    )

{-| Copies of each tracked card name, as a vector of fixed width.

The chain engine tracks at most `maxSlots` card names (a limit it checks before it runs). Before running, the engine renames
the tracked names to slot names (`slotName 0`, `slotName 1`, ...), so a count is read and written by position: no tree to walk,
no string compare, and a copy is one small record. A name that is not a slot name has no place here: it reads as 0 and writing
to it does nothing.

Counts are never negative in the engine's own use; this module does not check.

-}

import Bitwise
import Dict exposing (Dict)


{-| KNOWN LIMIT: eight names. Changing it means adding a field here and a case in each function below.
-}
maxSlots : Int
maxSlots =
    8


type alias Counts =
    { s0 : Int, s1 : Int, s2 : Int, s3 : Int, s4 : Int, s5 : Int, s6 : Int, s7 : Int }


empty : Counts
empty =
    { s0 = 0, s1 = 0, s2 = 0, s3 = 0, s4 = 0, s5 = 0, s6 = 0, s7 = 0 }


{-| The name that stands for slot `i`: a character no card name has.
-}
slotName : Int -> String
slotName i =
    case i of
        0 ->
            "\u{0100}"

        1 ->
            "\u{0101}"

        2 ->
            "\u{0102}"

        3 ->
            "\u{0103}"

        4 ->
            "\u{0104}"

        5 ->
            "\u{0105}"

        6 ->
            "\u{0106}"

        _ ->
            "\u{0107}"


slotNames : List String
slotNames =
    List.map slotName (List.range 0 (maxSlots - 1))


slotIndex : String -> Maybe Int
slotIndex name =
    case name of
        "\u{0100}" ->
            Just 0

        "\u{0101}" ->
            Just 1

        "\u{0102}" ->
            Just 2

        "\u{0103}" ->
            Just 3

        "\u{0104}" ->
            Just 4

        "\u{0105}" ->
            Just 5

        "\u{0106}" ->
            Just 6

        "\u{0107}" ->
            Just 7

        _ ->
            Nothing


isSlot : String -> Bool
isSlot name =
    slotIndex name /= Nothing


get : String -> Counts -> Int
get name c =
    case name of
        "\u{0100}" ->
            c.s0

        "\u{0101}" ->
            c.s1

        "\u{0102}" ->
            c.s2

        "\u{0103}" ->
            c.s3

        "\u{0104}" ->
            c.s4

        "\u{0105}" ->
            c.s5

        "\u{0106}" ->
            c.s6

        "\u{0107}" ->
            c.s7

        _ ->
            0


{-| Add `by` (negative to take) to the copies of a name.
-}
bump : String -> Int -> Counts -> Counts
bump name by c =
    case name of
        "\u{0100}" ->
            { s0 = c.s0 + by, s1 = c.s1, s2 = c.s2, s3 = c.s3, s4 = c.s4, s5 = c.s5, s6 = c.s6, s7 = c.s7 }

        "\u{0101}" ->
            { s0 = c.s0, s1 = c.s1 + by, s2 = c.s2, s3 = c.s3, s4 = c.s4, s5 = c.s5, s6 = c.s6, s7 = c.s7 }

        "\u{0102}" ->
            { s0 = c.s0, s1 = c.s1, s2 = c.s2 + by, s3 = c.s3, s4 = c.s4, s5 = c.s5, s6 = c.s6, s7 = c.s7 }

        "\u{0103}" ->
            { s0 = c.s0, s1 = c.s1, s2 = c.s2, s3 = c.s3 + by, s4 = c.s4, s5 = c.s5, s6 = c.s6, s7 = c.s7 }

        "\u{0104}" ->
            { s0 = c.s0, s1 = c.s1, s2 = c.s2, s3 = c.s3, s4 = c.s4 + by, s5 = c.s5, s6 = c.s6, s7 = c.s7 }

        "\u{0105}" ->
            { s0 = c.s0, s1 = c.s1, s2 = c.s2, s3 = c.s3, s4 = c.s4, s5 = c.s5 + by, s6 = c.s6, s7 = c.s7 }

        "\u{0106}" ->
            { s0 = c.s0, s1 = c.s1, s2 = c.s2, s3 = c.s3, s4 = c.s4, s5 = c.s5, s6 = c.s6 + by, s7 = c.s7 }

        "\u{0107}" ->
            { s0 = c.s0, s1 = c.s1, s2 = c.s2, s3 = c.s3, s4 = c.s4, s5 = c.s5, s6 = c.s6, s7 = c.s7 + by }

        _ ->
            c


add : Counts -> Counts -> Counts
add a b =
    { s0 = a.s0 + b.s0, s1 = a.s1 + b.s1, s2 = a.s2 + b.s2, s3 = a.s3 + b.s3, s4 = a.s4 + b.s4, s5 = a.s5 + b.s5, s6 = a.s6 + b.s6, s7 = a.s7 + b.s7 }


subtract : Counts -> Counts -> Counts
subtract a b =
    { s0 = a.s0 - b.s0, s1 = a.s1 - b.s1, s2 = a.s2 - b.s2, s3 = a.s3 - b.s3, s4 = a.s4 - b.s4, s5 = a.s5 - b.s5, s6 = a.s6 - b.s6, s7 = a.s7 - b.s7 }


map2 : (Int -> Int -> Int) -> Counts -> Counts -> Counts
map2 f a b =
    { s0 = f a.s0 b.s0, s1 = f a.s1 b.s1, s2 = f a.s2 b.s2, s3 = f a.s3 b.s3, s4 = f a.s4 b.s4, s5 = f a.s5 b.s5, s6 = f a.s6 b.s6, s7 = f a.s7 b.s7 }


isEmpty : Counts -> Bool
isEmpty c =
    c.s0 == 0 && c.s1 == 0 && c.s2 == 0 && c.s3 == 0 && c.s4 == 0 && c.s5 == 0 && c.s6 == 0 && c.s7 == 0


total : Counts -> Int
total c =
    c.s0 + c.s1 + c.s2 + c.s3 + c.s4 + c.s5 + c.s6 + c.s7


{-| The sum over the slots whose bit is set in `mask` (bit `i` for slot `i`).
-}
sumWhere : Int -> Counts -> Int
sumWhere mask c =
    bit mask 0 c.s0 + bit mask 1 c.s1 + bit mask 2 c.s2 + bit mask 3 c.s3 + bit mask 4 c.s4 + bit mask 5 c.s5 + bit mask 6 c.s6 + bit mask 7 c.s7


bit : Int -> Int -> Int -> Int
bit mask i n =
    if Bitwise.and (Bitwise.shiftRightBy i mask) 1 == 1 then
        n

    else
        0


{-| Keep the slots whose bit is set in `mask`, the others become 0.
-}
filterSlots : Int -> Counts -> Counts
filterSlots mask c =
    { s0 = bit mask 0 c.s0, s1 = bit mask 1 c.s1, s2 = bit mask 2 c.s2, s3 = bit mask 3 c.s3, s4 = bit mask 4 c.s4, s5 = bit mask 5 c.s5, s6 = bit mask 6 c.s6, s7 = bit mask 7 c.s7 }


{-| Fold over the slots from the last to the first with (index, count).
-}
indexedFoldr : (Int -> Int -> a -> a) -> a -> Counts -> a
indexedFoldr f acc c =
    f 0 c.s0 (f 1 c.s1 (f 2 c.s2 (f 3 c.s3 (f 4 c.s4 (f 5 c.s5 (f 6 c.s6 (f 7 c.s7 acc)))))))


{-| The copies of the names that are slot names; any other name is dropped.
-}
fromDict : Dict String Int -> Counts
fromDict dict =
    Dict.foldl (\k n acc -> bump k n acc) empty dict


{-| The same, with the copies of the listed names taken out.
-}
without : List String -> Counts -> Counts
without names c =
    List.foldl (\k acc -> bump k (negate (get k acc)) acc) c names
