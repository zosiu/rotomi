module CountsTest exposing (suite)

import Counts
import Dict
import Expect
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Counts"
        [ test "reads and writes by slot name; other names read 0 and write nothing" <|
            \_ ->
                let
                    c =
                        Counts.empty |> Counts.bump (Counts.slotName 2) 3 |> Counts.bump "stamp" 5 |> Counts.bump (Counts.slotName 0) 1
                in
                Expect.equal [ 1, 0, 3, 0 ] [ Counts.get (Counts.slotName 0) c, Counts.get (Counts.slotName 1) c, Counts.get (Counts.slotName 2) c, Counts.get "stamp" c ]
        , test "total, sumWhere, filterSlots and without agree" <|
            \_ ->
                let
                    c =
                        Counts.fromDict (Dict.fromList [ ( Counts.slotName 0, 2 ), ( Counts.slotName 1, 3 ), ( Counts.slotName 5, 4 ), ( "other", 9 ) ])
                in
                Expect.equal [ 9, 5, 6, 5 ]
                    [ Counts.total c
                    , Counts.sumWhere 3 c
                    , Counts.total (Counts.filterSlots 33 c)
                    , Counts.total (Counts.without [ Counts.slotName 5 ] c)
                    ]
        , test "add and subtract are inverse; map2 works slotwise; isEmpty" <|
            \_ ->
                let
                    a =
                        Counts.bump (Counts.slotName 1) 4 Counts.empty

                    b =
                        Counts.bump (Counts.slotName 1) 1 (Counts.bump (Counts.slotName 3) 2 Counts.empty)
                in
                Expect.equal ( True, True, 3 )
                    ( Counts.subtract (Counts.add a b) b == a
                    , Counts.isEmpty (Counts.subtract a a)
                    , Counts.get (Counts.slotName 1) (Counts.map2 (\x y -> x - y) a b)
                    )
        , test "indexedFoldr visits the slots in order" <|
            \_ ->
                Counts.indexedFoldr (\i n acc -> ( i, n ) :: acc) [] (Counts.bump (Counts.slotName 4) 7 Counts.empty)
                    |> List.map Tuple.first
                    |> Expect.equal [ 0, 1, 2, 3, 4, 5, 6, 7 ]
        ]
