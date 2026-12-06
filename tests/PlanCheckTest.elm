module PlanCheckTest exposing (suite)

import Dict exposing (Dict)
import Expect
import LegalActions exposing (Facts, Played, Turn)
import PlanCheck
import Position exposing (Card, Position)
import Test exposing (Test, describe, test)


card : String -> Card
card name =
    { id = name, name = name }


facts : Dict String Facts
facts =
    let
        trainer name subtype =
            ( name, { name = name, category = "trainer", subtypes = [ subtype ], evolvesFrom = Nothing, retreatCost = [], attacks = [], abilities = [], rule = Nothing } )

        energy name =
            ( name, { name = name, category = "energy", subtypes = [ "Basic Energy" ], evolvesFrom = Nothing, retreatCost = [], attacks = [], abilities = [], rule = Nothing } )
    in
    Dict.fromList
        [ ( "Charmander", { name = "Charmander", category = "pokemon", subtypes = [ "Basic Stage" ], evolvesFrom = Nothing, retreatCost = [ "Colorless" ], attacks = [ { name = "Ember", cost = [ "Fire" ], damage = "30" } ], abilities = [], rule = Nothing } )
        , trainer "Boss's Orders" "Supporter"
        , trainer "Iono" "Supporter"
        , trainer "Ultra Ball" "Item"
        , energy "Basic Fire Energy"
        ]


position : Position
position =
    let
        side name active hand =
            { player = name
            , active = active
            , bench = []
            , hand = hand
            , deck = 30
            , discardCount = 0
            , discard = []
            , prizesLeft = 6
            , prizesTaken = []
            , buried = 0
            }
    in
    { red =
        side "me"
            (Just { instance = 1, card = card "Charmander", evolvedFrom = [], attached = [ card "Basic Fire Energy" ], damage = 0, conditions = [] })
            { known = List.map card [ "Boss's Orders", "Iono", "Ultra Ball", "Basic Fire Energy", "Basic Fire Energy" ], unknown = 0 }
    , blue = side "them" Nothing { known = [], unknown = 5 }
    , stadium = Nothing
    }


turn : Turn
turn =
    { player = "me", number = 5, firstPlayer = "me", energyAttached = False, supporterPlayed = False, stadiumPlayed = False, retreated = False, attacked = False, evolved = [], inPlayAtStart = [ 1 ] }


move : String -> String -> Played
move kind name =
    { kind = kind, card = Just name, target = Nothing }


wrap : Played -> PlanCheck.Move
wrap move_ =
    { move = move_, gains = [], discards = [] }


oks : List Played -> List Bool
oks plan =
    PlanCheck.check facts turn position (List.map wrap plan) |> List.map .ok


suite : Test
suite =
    describe "PlanCheck"
        [ test "a legal line passes, each move using up what it uses" <|
            \_ ->
                Expect.equal [ True, True, True, True ]
                    (oks
                        [ { kind = "attach", card = Just "Basic Fire Energy", target = Just "Charmander" }
                        , move "item" "Ultra Ball"
                        , move "supporter" "Boss's Orders"
                        , move "attack" "Ember"
                        ]
                    )
        , test "two Supporters in one turn: the second is refused and says why, the rest is not checked" <|
            \_ ->
                let
                    steps =
                        PlanCheck.check facts turn position (List.map wrap [ move "supporter" "Boss's Orders", move "supporter" "Iono", move "item" "Ultra Ball" ])
                in
                Expect.equal ( [ True, False, False ], Just "a Supporter was already played this turn (one per turn)" )
                    ( List.map .ok steps, steps |> List.drop 1 |> List.head |> Maybe.andThen .problem )
        , test "two Energy attachments in one turn" <|
            \_ ->
                let
                    attach =
                        { kind = "attach", card = Just "Basic Fire Energy", target = Just "Charmander" }
                in
                Expect.equal [ True, False ] (oks [ attach, attach ])
        , test "nothing can follow an attack" <|
            \_ ->
                Expect.equal [ True, False ] (oks [ move "attack" "Ember", move "item" "Ultra Ball" ])
        , test "a Supporter already played this turn stays played" <|
            \_ ->
                Expect.equal [ False ]
                    (PlanCheck.check facts { turn | supporterPlayed = True } position [ wrap (move "supporter" "Iono") ] |> List.map .ok)
        , test "declared hand changes are applied: a fetched card can be played, a discarded one cannot" <|
            \_ ->
                let
                    attach =
                        wrap { kind = "attach", card = Just "Basic Fire Energy", target = Just "Charmander" }

                    ultra gains discards =
                        { move = move "item" "Ultra Ball", gains = gains, discards = discards }

                    both =
                        [ "Basic Fire Energy", "Basic Fire Energy" ]

                    ok plan =
                        PlanCheck.check facts turn position plan |> List.map .ok
                in
                Expect.equal ( [ True, False ], [ True, True ] )
                    ( ok [ ultra [] both, attach ]
                    , ok [ ultra [ "Basic Fire Energy" ] both, attach ]
                    )
        , test "what is still allowed is spelled out" <|
            \_ ->
                Expect.equal True (List.member "1 Supporter" (PlanCheck.remaining turn) && not (List.member "1 Supporter" (PlanCheck.remaining { turn | supporterPlayed = True })))
        ]
