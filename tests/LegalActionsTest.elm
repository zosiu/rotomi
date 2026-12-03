module LegalActionsTest exposing (suite)

import Dict exposing (Dict)
import Expect
import LegalActions exposing (Certainty(..), Facts, Turn)
import Position exposing (Card, Pokemon, Position)
import Test exposing (Test, describe, test)


card : String -> Card
card name =
    { id = name, name = name }


pokemonFacts : String -> Maybe String -> List String -> List { name : String, cost : List String, damage : String } -> Facts
pokemonFacts name evolvesFrom retreat attacks =
    { name = name, category = "pokemon", subtypes = [ if evolvesFrom == Nothing then "Basic Stage" else "Stage 1" ], evolvesFrom = evolvesFrom, retreatCost = retreat, attacks = attacks, abilities = [], rule = Nothing }


other : String -> String -> List String -> Facts
other name category subtypes =
    { name = name, category = category, subtypes = subtypes, evolvesFrom = Nothing, retreatCost = [], attacks = [], abilities = [], rule = Nothing }


facts : Dict String Facts
facts =
    Dict.fromList
        [ ( "Charmander", pokemonFacts "Charmander" Nothing [ "Colorless" ] [ { name = "Ember", cost = [ "Fire", "Colorless" ], damage = "30" } ] )
        , ( "Charmeleon", pokemonFacts "Charmeleon" (Just "Charmander") [ "Colorless", "Colorless" ] [] )
        , ( "Pidgey", pokemonFacts "Pidgey" Nothing [] [] )
        , ( "Basic Fire Energy", other "Basic Fire Energy" "energy" [ "Basic Energy" ] )
        , ( "Basic Water Energy", other "Basic Water Energy" "energy" [ "Basic Energy" ] )
        , ( "Double Turbo Energy", other "Double Turbo Energy" "energy" [ "Special Energy" ] )
        , ( "Ultra Ball", other "Ultra Ball" "trainer" [ "Item" ] )
        , ( "Boss's Orders", other "Boss's Orders" "trainer" [ "Supporter" ] )
        , ( "Hero's Cape", other "Hero's Cape" "trainer" [ "Tool" ] )
        , ( "Area Zero", other "Area Zero" "trainer" [ "Stadium" ] )
        ]


pokemon : Int -> String -> List String -> Pokemon
pokemon instance name attached =
    { instance = instance, card = card name, evolvedFrom = [], attached = List.map card attached, damage = 0, conditions = [] }


position : { active : Pokemon, bench : List Pokemon, hand : List String } -> Position
position spec =
    { red =
        { player = "me"
        , active = Just spec.active
        , bench = spec.bench
        , hand = { known = List.map card spec.hand, unknown = 0 }
        , deck = 30
        , discardCount = 0
        , discard = []
        , prizesLeft = 6
        , prizesTaken = []
        , buried = 0
        }
    , blue =
        { player = "them"
        , active = Just (pokemon 50 "Pidgey" [])
        , bench = []
        , hand = { known = [], unknown = 5 }
        , deck = 30
        , discardCount = 0
        , discard = []
        , prizesLeft = 6
        , prizesTaken = []
        , buried = 0
        }
    , stadium = Nothing
    }


turn : Turn
turn =
    { player = "me"
    , number = 5
    , firstPlayer = "me"
    , energyAttached = False
    , supporterPlayed = False
    , stadiumPlayed = False
    , retreated = False
    , attacked = False
    , evolved = []
    , inPlayAtStart = [ 1, 2 ]
    }


basic : Position
basic =
    position
        { active = pokemon 1 "Charmander" [ "Basic Fire Energy", "Basic Water Energy" ]
        , bench = [ pokemon 2 "Pidgey" [] ]
        , hand = [ "Basic Fire Energy", "Ultra Ball", "Boss's Orders", "Hero's Cape", "Area Zero", "Charmeleon", "Pidgey" ]
        }


kinds : Turn -> Position -> List String
kinds t p =
    (LegalActions.legalActions facts t p).options |> List.map .kind


cardsOf : String -> Turn -> Position -> List String
cardsOf kind t p =
    (LegalActions.legalActions facts t p).options |> List.filter (\o -> o.kind == kind) |> List.filterMap .card


suite : Test
suite =
    describe "LegalActions"
        [ test "a normal turn offers everything the rules allow" <|
            \_ ->
                Expect.equal
                    [ "attach", "bench", "evolve", "retreat", "attack", "item", "supporter", "tool", "stadium", "pass" ]
                    (kinds turn basic)
        , test "the first player's first turn has no Supporter, no attack and no evolving" <|
            \_ ->
                let
                    first =
                        { turn | number = 1 }
                in
                Expect.equal [ "attach", "bench", "retreat", "item", "tool", "stadium", "pass" ] (kinds first basic)
        , test "a Supporter whose text allows the first turn is offered then, as check-card-text" <|
            \_ ->
                let
                    withProton =
                        Dict.insert "Proton" (let f = other "Proton" "trainer" [ "Supporter" ] in { f | rule = Just "You may play this card during your first turn." }) facts

                    p =
                        position { active = pokemon 1 "Charmander" [], bench = [], hand = [ "Proton", "Boss's Orders" ] }
                in
                Expect.equal [ ( "Proton", CheckCardText ) ]
                    ((LegalActions.legalActions withProton { turn | number = 1 } p).options |> List.filter (\o -> o.kind == "supporter") |> List.filterMap (\o -> Maybe.map (\c -> ( c, o.certainty )) o.card))
        , test "the second player's first turn still has Supporter and attack, but no evolving" <|
            \_ ->
                let
                    ks =
                        kinds { turn | number = 2 } basic
                in
                Expect.equal ( True, True, False ) ( List.member "supporter" ks, List.member "attack" ks, List.member "evolve" ks )
        , test "an Energy is attached once per turn, a Supporter and a Stadium once per turn" <|
            \_ ->
                let
                    used =
                        { turn | energyAttached = True, supporterPlayed = True, stadiumPlayed = True }
                in
                Expect.equal [ "bench", "evolve", "retreat", "attack", "item", "tool", "pass" ] (kinds used basic)
        , test "a Pokémon that came into play or evolved this turn is only a check-card-text evolve target" <|
            \_ ->
                let
                    certainties t =
                        (LegalActions.legalActions facts t basic).options |> List.filter (\o -> o.kind == "evolve") |> List.map .certainty
                in
                Expect.equal
                    ( [ Certain ], [ CheckCardText ], [ CheckCardText ] )
                    ( certainties turn
                    , certainties { turn | inPlayAtStart = [ 2 ] }
                    , certainties { turn | evolved = [ 1 ] }
                    )
        , test "only the Pokémon the card evolves from is a target" <|
            \_ ->
                let
                    targets =
                        (LegalActions.legalActions facts turn basic).options
                            |> List.filter (\o -> o.kind == "evolve")
                            |> List.concatMap .targets
                            |> List.map .name
                in
                Expect.equal [ "Charmander" ] targets
        , test "the Bench holds five: no more Basics when it is full" <|
            \_ ->
                let
                    full =
                        { basic | red = (\r -> { r | bench = List.map (\i -> pokemon (10 + i) "Pidgey" []) (List.range 1 5) }) basic.red }
                in
                Expect.equal [] (cardsOf "bench" turn full)
        , test "an attack needs its Energy, Colorless paid by any Energy" <|
            \_ ->
                let
                    withEnergy attached =
                        position { active = pokemon 1 "Charmander" attached, bench = [], hand = [] }

                    certainty attached =
                        (LegalActions.legalActions facts turn (withEnergy attached)).options |> List.filter (\o -> o.kind == "attack") |> List.map .certainty
                in
                -- Without the Fire Energy it is only possible if a card effect changes the cost.
                Expect.equal
                    ( [ Certain ], [ Certain ], [ CheckCardText ] )
                    ( certainty [ "Basic Fire Energy", "Basic Water Energy" ]
                    , certainty [ "Basic Fire Energy", "Basic Fire Energy" ]
                    , certainty [ "Basic Water Energy", "Basic Water Energy" ]
                    )
        , test "an attack that costs Dark is paid by Darkness Energy (the API names them differently)" <|
            \_ ->
                let
                    dark =
                        Dict.insert "Basic Darkness Energy" (other "Basic Darkness Energy" "energy" [ "Basic Energy" ])
                            (Dict.insert "Sneasel" (pokemonFacts "Sneasel" Nothing [] [ { name = "Scratch", cost = [ "Dark", "Colorless" ], damage = "30" } ]) facts)

                    p =
                        position { active = pokemon 1 "Sneasel" [ "Basic Darkness Energy", "Basic Darkness Energy" ], bench = [], hand = [] }
                in
                Expect.equal [ "Scratch" ] ((LegalActions.legalActions dark turn p).options |> List.filter (\o -> o.kind == "attack") |> List.filterMap .card)
        , test "a Special Energy that might provide more makes the attack check-card-text" <|
            \_ ->
                let
                    p =
                        position { active = pokemon 1 "Charmander" [ "Double Turbo Energy" ], bench = [], hand = [] }
                in
                Expect.equal [ ( "attack", CheckCardText ) ]
                    ((LegalActions.legalActions facts turn p).options |> List.filter (\o -> o.kind == "attack") |> List.map (\o -> ( o.kind, o.certainty )))
        , test "an Asleep or Paralyzed Active neither attacks nor retreats" <|
            \_ ->
                let
                    asleep =
                        position { active = (\a -> { a | conditions = [ "Asleep" ] }) (pokemon 1 "Charmander" [ "Basic Fire Energy", "Basic Water Energy" ]), bench = [ pokemon 2 "Pidgey" [] ], hand = [] }
                in
                Expect.equal [ "pass" ] (kinds turn asleep)
        , test "retreat needs the Energy for its cost, otherwise it is only possible by a card effect" <|
            \_ ->
                let
                    bare =
                        position { active = pokemon 1 "Charmander" [], bench = [ pokemon 2 "Pidgey" [] ], hand = [] }
                in
                Expect.equal [ ( "retreat", CheckCardText ) ]
                    ((LegalActions.legalActions facts turn bare).options |> List.filter (\o -> o.kind == "retreat") |> List.map (\o -> ( o.kind, o.certainty )))
        , test "a Stadium of the same name as the one in play is not offered" <|
            \_ ->
                let
                    inPlay =
                        { basic | stadium = Just { player = "them", card = card "Area Zero", otherHalves = [] } }
                in
                Expect.equal [] (cardsOf "stadium" turn inPlay)
        , test "a Tool goes only on a Pokémon without one" <|
            \_ ->
                let
                    caped =
                        position { active = pokemon 1 "Charmander" [ "Hero's Cape" ], bench = [ pokemon 2 "Pidgey" [] ], hand = [ "Hero's Cape" ] }

                    targets =
                        (LegalActions.legalActions facts turn caped).options |> List.filter (\o -> o.kind == "tool") |> List.concatMap .targets |> List.map .name
                in
                Expect.equal [ "Pidgey" ] targets
        , test "the opponent's hidden hand is said to be hidden, and board options remain" <|
            \_ ->
                let
                    result =
                        LegalActions.legalActions facts { turn | player = "them" } basic
                in
                Expect.equal ( True, [ "pass" ] ) ( List.any (String.contains "the log does not show") result.notes, List.map .kind result.options )
        , test "the summary lists kinds with their cards, marks check-card-text with ? and leaves pass out" <|
            \_ ->
                let
                    p =
                        position { active = pokemon 1 "Charmander" [ "Basic Water Energy" ], bench = [], hand = [ "Ultra Ball", "Boss's Orders" ] }
                in
                Expect.equal "attack Ember?; item Ultra Ball; supporter Boss's Orders" (LegalActions.summary (LegalActions.legalActions facts turn p).options)
        , test "a played move is found among the options by kind, card and Pokémon" <|
            \_ ->
                let
                    options =
                        (LegalActions.legalActions facts turn basic).options
                in
                Expect.equal
                    ( True, False, True )
                    ( LegalActions.isListed options { kind = "attach", card = Just "Basic Fire Energy", target = Just "Pidgey" }
                    , LegalActions.isListed options { kind = "attach", card = Just "Basic Water Energy", target = Just "Pidgey" }
                    , LegalActions.isListed options { kind = "pass", card = Nothing, target = Nothing }
                    )
        ]
