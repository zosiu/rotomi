module RuleAudit exposing
    ( Card
    , Finding
    , Input
    , Move
    , Options
    , Report
    , Source(..)
    , Status(..)
    , Need(..)
    , allRuleNames
    , allTargetNames
    , isTarget
    , needName
    , audit
    , classify
    , effectsJson
    , positionsJson
    , isUnclassified
    , structural
    , structuralFor
    , render
    )

{-| Which cards might need a `CardKnowledge` entry.

The replay log says what happened, but not where a card came from when an effect
takes it from the discard pile, the deck or another Pokémon. Those effects are
exactly what `CardKnowledge.Rule` describes. This module reads card texts (from
the Standard card list, see scripts/rules-audit.js), works out which Rule a text
would need from the phrases it uses, and compares that with the entries we have.
It only reports: it never edits the table.

-}

import CardKnowledge exposing (Appearance(..), Rule(..), Target(..))
import Action
import Enrich
import Replay
import Json.Encode as Encode
import Set


type alias Move =
    { name : String
    , text : String
    }


type alias Card =
    { name : String
    , set : String
    , number : String
    , kind : String -- "Pokémon" | "Trainer" | "Energy"
    , subtype : String
    , abilities : List Move
    , attacks : List Move
    , text : String
    }


type alias Options =
    { category : Maybe String -- a rule name, e.g. "AttachesFromDiscard"
    , only : Maybe String -- "unverified" | "stale" | "unclassified" | "plain"
    , offset : Int
    , limit : Int -- 0 = no limit
    }


type alias Input =
    { cards : List Card
    , decisions : List String -- keys the user has already triaged
    , fixtures : List String -- replay texts, to see which cards a passing replay already contains
    , options : Options
    }


{-| What an effect might need in `CardKnowledge`: a `Rule` (where cards come from or go: the replay is
WRONG without it) or a `Target` (which Pokémon is hit: a convenience, the replay only asks more questions
without it). -}
type Need
    = NeedsRule Rule
    | NeedsTarget Target


isTarget : Need -> Bool
isTarget need =
    case need of
        NeedsTarget _ ->
            True

        NeedsRule _ ->
            False


{-| Where the effect text sits on the card. -}
type Source
    = TrainerText
    | EnergyText
    | PokemonAbility String
    | PokemonAttack String


{-| An effect with an entry is trusted: once a rule is added it counts as verified,
whatever the text suggests. So the only thing left to report is a missing entry. -}
type Status
    = Candidate


type alias Finding =
    { card : Card
    , source : Source
    , key : String
    , rule : Need
    , text : String
    , status : Status
    , seenIn : Int
    }


type alias Report =
    { findings : List Finding
    , unclassified : List ( Card, Source, String )
    , plainCards : List Card -- every effect on the card is plain: nothing moves a card somewhere the log hides
    , cardsToReview : Int
    , stale : List { name : String, appearsAs : Appearance }
    , scanned : Int
    , covered : Int
    , triaged : Int
    }



-- CLASSIFYING A TEXT


normalize : String -> String
normalize text =
    text
        |> String.toLower
        |> String.replace "\u{2019}" "'"
        |> String.replace "\u{00A0}" " "


allOf : List String -> String -> Bool
allOf phrases text =
    List.all (\p -> String.contains p text) phrases


anyOf : List String -> String -> Bool
anyOf phrases text =
    List.any (\p -> String.contains p text) phrases


{-| The effect puts damage counters on the opponent's Pokémon of that side ("Place 2 damage counters on your opponent's
Active Pokémon", "Put 6 damage counters on your opponent's Benched Pokémon", "...on 1 of / each of your opponent's ...").
Not a text that only mentions counters there: "does 20 damage for each damage counter on your opponent's Active Pokémon",
"if your opponent's Active Pokémon already has any damage counters on it". -}
placesCountersOn : String -> String -> Bool
placesCountersOn side text =
    anyOf [ "place ", "put " ] text
        && not (String.contains "for each damage counter" text)
        && anyOf
            (List.concatMap
                (\counters -> List.map (\on -> counters ++ " " ++ on ++ " opponent's " ++ side) [ "on your", "on 1 of your", "on each of your", "on one of your" ])
                [ "damage counters", "damage counter" ]
            )
            text


{-| The rules an effect text would need. Empty when nothing in it hides where a
card comes from. -}
classify : String -> List Need
classify raw =
    let
        text =
            normalize raw

        -- "discard pile" is not a discard effect
        withoutPile =
            String.replace "discard pile" "pile" text

        -- "when this Pokémon moves from your Bench to the Active Spot" is a trigger, not the Energy being moved
        movingEnergy =
            text |> String.replace "moves from" "goes from" |> String.replace "moves to" "goes to"

        -- what comes after the first "move ": the Energy has to be what is moved ("move an Energy from ..."), not just
        -- something mentioned before it ("if this Pokémon has any Energy attached, you may move up to 3 damage counters")
        afterMove =
            movingEnergy |> String.split "move " |> List.drop 1 |> String.join "move "

        rows =
            [ ( NeedsRule AttachesFromDiscard
              , -- "...from your opponent's discard pile to their Pokémon" (Grafaiai): the log credits the attach to the opponent
                allOf [ "attach", "from your discard pile" ] text || allOf [ "attach", "from your opponent's discard pile" ] text
              )
            , ( NeedsRule AttachesFromBoard
              , String.contains "energy" afterMove
                    && anyOf [ "to 1 of your", "to one of your", "to another of your", "to your active", "to this pok\u{00E9}mon" ] text
              )
            , ( NeedsTarget FromActive
              , allOf [ "energy", "from this pok\u{00E9}mon" ] afterMove
                    && anyOf [ "to 1 of your", "to one of your", "to another of your" ] text
              )
            , -- the attached cards themselves go to the hand ("Put this Pokémon and all attached cards into your hand",
              -- "put an Energy attached to this Pokémon into your hand", an Energy card putting itself there), not "attached" as a condition of a search
              -- (Alcremie: "any Basic Energy attached to this Pokémon, ... put them into your hand")
              ( NeedsRule ReturnsFromBoardToHand
              , String.contains "into your hand" text
                    && not (String.contains "instead of the discard pile" text)
                    && anyOf [ "all attached cards into your hand", "cards attached to it into your hand", "attached to this pok\u{00E9}mon into your hand", "attached to that pok\u{00E9}mon into your hand", "put this card into your hand" ] text
              )
            , ( NeedsRule ShufflesFromDiscard
              , allOf [ "from your discard pile", "into your deck" ] text
                    || -- "20 damage for each Basic Energy card in your discard pile. Then, shuffle those cards into your deck."
                       allOf [ "in your discard pile", "shuffle those", "into your deck" ] text
              )
            , -- "You must play 2 Transformation Tome cards at once": the log shows one played card
              ( NeedsRule PlaysTwoCopies
              , allOf [ "you must play 2", "at once" ] text
              )
            , -- "Put up to 3 Basic Pokémon from your discard pile onto your Bench": the log words it as a draw
              ( NeedsRule PlaysFromDiscard
              , String.contains "from your discard pile" text && anyOf [ "onto your bench", "into play" ] text
              )
            , -- put on the top or bottom of the deck, taken from the discard pile (the log says only "put on top of
              -- their deck"); "into your deck" without a shuffle is a different wording of ShufflesFromDiscard
              ( NeedsRule PutsOnDeckFromDiscard
              , allOf [ "from your discard pile", "your deck" ] text
                    && not (anyOf [ "shuffle", "into your deck" ] text)
              )
            , ( NeedsRule DiscardsFromDeck
              , -- "discard them" alone is no deck discard (Tool Scrapper: "...Tool cards attached to Pokémon in play and discard them"):
                -- the text has to talk about a deck
                (anyOf [ "discard the top", "discard the other", "discard them" ] withoutPile && String.contains "deck" withoutPile)
                    || allOf [ "top", "of your deck", "discard" ] withoutPile
                    && not (String.contains "from your hand" withoutPile)
              )
            , ( NeedsTarget CountersOnBench, placesCountersOn "benched" text )
            , ( NeedsTarget CountersOnActive, placesCountersOn "active" text )
            , ( NeedsRule ShufflesOpponentBench
              , -- Benched Pokémon with what is attached, not cards of the opponent's hand or revealed deck cards
                allOf [ "shuffle", "benched", "into your opponent's deck" ] text
              )
            , ( NeedsRule DiscardsFromOpponentHand
              , -- not a Trainer card discarded instead of being used (Seismitoad), and not a line that also has a
                -- discard of the player's own hand (the rule credits every discard line to the opponent)
                allOf [ "your opponent discards", "from their hand" ] text
                    && not (mixedHandDiscards text)
                    && not (String.contains "instead of using it" text)
              )
            ]
    in
    rows |> List.filter Tuple.second |> List.map Tuple.first


{-| Effects the engine understands from the log's own lines, with no entry needed.
The reason says which part of Enrich does it, so the claim can be checked.

  - "Put ... from your discard pile into your hand" (Lana's Aid, Night Stretcher, Max Rod):
    the log says "moved N cards to their hand" with the cards listed, and
    `Enrich.movedToHandMoves` reads that as coming from the discard pile.

-}
structural : String -> Maybe String
structural raw =
    let
        text =
            normalize raw
    in
    if allOf [ "from your discard pile", "into your hand" ] text && not (String.contains "attach" text) then
        Just "discard pile to hand: the log's \"moved N cards to their hand\" is read as coming from the discard pile (Enrich.movedToHandMoves)"

    else if String.contains "each player shuffles their hand" text then
        Just "both players shuffle their hands and draw (Iono, Judge, Unfair Stamp): the log credits some lines to the wrong player, and Enrich.correctGroupPlayers / isBothHandsShuffleGroup reassign them (replay-checked with Iono, Judge, Unfair Stamp, Team Rocket's Archer)"

    else if allOf [ "in your hand and put them into your deck", "search your deck for up to that many" ] text then
        Just "put cards from your hand into your deck, then search for as many: the log's \"shuffled N cards into their deck\" is read as hand to deck and the \"drew N cards\" after it as deck to hand (Enrich, shuffled cards and drawn cards; replay-checked with Perrin)"

    else if allOf [ "discard a card from your hand", "your opponent discards a card from their hand" ] text then
        Just "both players discard from their hands (Hacking, Hand Trimmer): the log credits each discard line to the player who discards it, so no rule is needed (read from a log; no fixture is kept for it yet)"

    else if allOf [ "knocked out", "attached", "into your hand instead of the discard pile" ] text then
        Just "attached cards kept instead of discarded when the Pok\u{00E9}mon is Knocked Out (Huntail): the \"moved N cards to their hand\" line right after the knock out names them, and Enrich.unlistedKnockOutCards reads that next group (replay-checked with Huntail's Diver's Catch)"

    else if allOf [ "switch it with", "any attached cards, damage counters" ] text then
        Just "swap in place (Ditto, Palafin, Transformation Tome): the log's two \"moved X to the Active Spot / Bench\" and \"moved Y to their deck / the discard pile\" lines are paired into one Transformed action, which keeps the slot and what is attached (Enrich.pairSwaps)"

    else if String.contains "shuffle your hand into your deck" text then
        Just "shuffling your own hand into your deck: the log's \"shuffled N cards into their deck\" is read as hand to deck by default (Enrich, shuffled cards; replay-checked with Lillie's Determination)"

    else
        Nothing


{-| `structural`, plus what only holds for where the text sits on the card.

  - An Ability that says "shuffle this Pokémon (it) and all attached cards into your
    deck" (Abra's Teleporter, Dudunsparce's Run Away Draw): the log shows the Pokémon
    shuffled into the deck under the Ability, and `Enrich.isPokemonAbilityGroup` takes
    it from the Active Spot or Bench. Checked by a replay for Abra (an Ability only:
    the same wording on an ATTACK is not covered, so it is not claimed).

-}
structuralFor : Source -> String -> Maybe String
structuralFor source raw =
    if searchesAndEvolves raw then
        Just "Search that evolves a Pok\u{00E9}mon: the log's \"shuffled their deck\" marks the evolution card as coming from the deck (Enrich.movesForGroup, deckShufflePlayers; replay-checked with Technical Machine: Evolution)"

    else
        structuralForSource source raw


damagesBenched : String -> Bool
damagesBenched raw =
    anyOf [ "damage to 1 of your opponent's benched", "damage to one of your opponent's benched" ] (normalize raw)


{-| The text moves cards in a sentence other than the bench damage ("You may shuffle 3 Energy attached to this
Pokémon into your deck. If you do, this attack also does 120 damage to 1 of your opponent's Benched Pokémon."): the
bench damage being handled says nothing about those. -}
movesCardsBesidesBenchDamage : String -> Bool
movesCardsBesidesBenchDamage raw =
    let
        rest =
            raw
                |> String.split ". "
                |> List.filter (not << damagesBenched)
                |> String.join ". "
    in
    isUnclassified rest || not (List.isEmpty (classify rest))


{-| "Search your deck for a card that evolves from ..." / "... to evolve it": the evolving is what the search does, not
just a trigger ("when you play this Pokémon from your hand to evolve 1 of your Pokémon, you may search ..."). -}
searchesAndEvolves : String -> Bool
searchesAndEvolves raw =
    let
        text =
            normalize raw
    in
    String.contains "search your deck" text && anyOf [ "evolves from", "to evolve it" ] text


structuralForSource : Source -> String -> Maybe String
structuralForSource source raw =
    case ( source, structural raw ) of
        ( _, Just reason ) ->
            Just reason

        ( TrainerText, Nothing ) ->
            -- Search your deck ... attach (Crispin): the search ends with the log's "shuffled their deck",
            -- and an attach inside a group that shuffles the deck is read as coming from the deck.
            if searchesAndAttaches raw then
                Just "Trainer that searches the deck and attaches: the log's \"shuffled their deck\" marks the attach as coming from the deck (Enrich.movesForGroup, deckShufflePlayers; replay-checked with Crispin)"

            else
                Nothing

        ( PokemonAttack _, Nothing ) ->
            -- Same rule, whatever the source of the group (Joltik's Jolting Charge, match_016).
            if damagesBenched raw && not (movesCardsBesidesBenchDamage raw) then
                Just "Attack that also damages a Benched Pok\u{00E9}mon: the separate \"took N damage\" line on the opponent's side right after the attack joins it (Enrich.absorb; replay-checked with Shadow Bullet)"

            else if searchesAndAttaches raw then
                Just "Attack that searches the deck and attaches: the log's \"shuffled their deck\" marks the attach as coming from the deck (Enrich.movesForGroup, deckShufflePlayers; replay-checked with Joltik's Jolting Charge)"

            else if shufflesItselfAway raw then
                Just "Pok\u{00E9}mon shuffling itself and all attached cards into the deck with an attack: the log lists them as \"shuffled N cards into their deck\" and Enrich takes them off the board (Enrich.attachedShuffle; replay-checked with Drifloon's Float Up)"

            else
                Nothing

        ( PokemonAbility _, Nothing ) ->
            let
                text =
                    normalize raw
            in
            if anyOf [ "shuffle it and all attached cards into your deck", "shuffle this pok\u{00E9}mon and all attached cards into your deck" ] text then
                Just "Pok\u{00E9}mon shuffling itself away with an Ability: read from the log's \"shuffled X into their deck\" (Enrich.isPokemonAbilityGroup; replay-checked for Abra)"

            else if searchesAndAttaches raw then
                Just "Ability that searches the deck and attaches: the log's \"shuffled their deck\" marks the attach as coming from the deck (Enrich.movesForGroup, deckShufflePlayers; same rule as the Trainer and attack cases)"

            else
                Nothing

        _ ->
            Nothing


{-| "Shuffle this Pokémon and all attached cards into your deck" with nothing else that moves cards (Drifloon, Primarina,
Lokix, Gholdengo, Poliwrath): the log names every card shuffled. A search after it (Eldegoss) is a different effect. -}
shufflesItselfAway : String -> Bool
shufflesItselfAway raw =
    let
        text =
            normalize raw
    in
    anyOf [ "shuffle this pok\u{00E9}mon and all attached cards into your deck", "shuffle it and all attached cards into your deck" ] text
        && not (String.contains "search your deck" text)


{-| "Search your deck ... attach", or "look at the top N cards ... attach ... shuffle the other cards (back or to the bottom)" (not from
the discard pile): the engine reads the attach as coming from the deck because the same group ends with the log's
"shuffled their deck" (or "shuffled their cards" when the rest goes to the bottom: Ruler's Roar, Metal Maker). The
"look at the top" form (Grumpig, Kommo-o, Lapras ex, Waitress) is the same mechanism but no fixture has it yet. Without the shuffle ("look at the top 7 ... you may attach" and nothing else) it is not claimed. -}
searchesAndAttaches : String -> Bool
searchesAndAttaches raw =
    let
        text =
            normalize raw
    in
    (String.contains "search your deck" text
        || (String.contains "look at the top" text && String.contains "shuffle the other cards" text)
    )
        && String.contains "attach" (String.replace "attached" "" text)
        && not (String.contains "from your discard pile" text)


{-| The rules the text suggests for this effect. Search-and-attach effects need none: see `structuralFor`. -}
suggestedFor : Source -> String -> List Need
suggestedFor source raw =
    case source of
        PokemonAttack _ ->
            -- the log credits an attack's hand discards to the player who discards (Tighten Up, seen in replays), so
            -- no rule is needed; a Trainer's lines can be credited to the player who played it (Xerosic's Machinations)
            List.filter ((/=) (NeedsRule DiscardsFromOpponentHand)) (classify raw)

        _ ->
            classify raw


{-| The text moves cards somewhere the log may not name, yet no rule matches and the
engine has no built-in reading for it. -}
isUnclassified : String -> Bool
isUnclassified raw =
    let
        text =
            normalize raw

        -- "Look at the top 7 cards ... Shuffle the other cards back into your deck": the cards never left the deck, so
        -- "into your deck" here says nothing about where cards come from
        backIntoDeckIgnored =
            text
                |> String.replace "the other cards back into your deck" ""
                |> String.replace "the rest back into your deck" ""
    in
    List.isEmpty (classify raw)
        && structural raw
        == Nothing
        && (String.contains "discard a card from your hand" text && String.contains "your opponent discards" text
            || (String.contains "attach" (String.replace "attaches" "" (String.replace "attached" "" text))
                && not (String.contains "from your hand" text)
            )
                || anyOf [ "from your discard pile", "into your deck" ] backIntoDeckIgnored
           )


{-| Hand discards by both players: `DiscardsFromOpponentHand` would get the lines' owners wrong, and no single rule
fits (it needs a combo read line by line). -}
mixedHandDiscards : String -> Bool
mixedHandDiscards raw =
    let
        text =
            normalize raw
    in
    anyOf [ "each player discards", "discard a card from your hand", "discard 2 cards from your hand" ] text


needName : Need -> String
needName need =
    case need of
        NeedsTarget target ->
            targetName target

        NeedsRule rule ->
            ruleName rule


targetName : Target -> String
targetName target =
    case target of
        NewestCopy ->
            "NewestCopy"

        OnePokemon ->
            "OnePokemon"

        FromActive ->
            "FromActive"

        CountersOnActive ->
            "CountersOnActive"

        CountersOnBench ->
            "CountersOnBench"


ruleName : Rule -> String
ruleName rule =
    case rule of
        ShufflesFromDiscard ->
            "ShufflesFromDiscard"

        AttachesFromDiscard ->
            "AttachesFromDiscard"

        ReturnsFromBoardToHand ->
            "ReturnsFromBoardToHand"

        AttachesFromBoard ->
            "AttachesFromBoard"

        DiscardsFromDeck ->
            "DiscardsFromDeck"

        ShufflesOpponentBench ->
            "ShufflesOpponentBench"

        DiscardsFromOpponentHand ->
            "DiscardsFromOpponentHand"

        DiscardsFromHand ->
            "DiscardsFromHand"

        PlaysFromDiscard ->
            "PlaysFromDiscard"

        PlaysTwoCopies ->
            "PlaysTwoCopies"

        DiscardsFromBoard ->
            "DiscardsFromBoard"

        PutsOnDeckFromDiscard ->
            "PutsOnDeckFromDiscard"

        Combo parts ->
            "Combo [" ++ String.join ", " (List.map ruleName parts) ++ "]"



-- COMPARING WITH THE TABLE


sourcesOf : Card -> List ( Source, String )
sourcesOf card =
    List.map (\m -> ( PokemonAbility m.name, m.text )) card.abilities
        ++ List.map (\m -> ( PokemonAttack m.name, m.text )) card.attacks
        ++ (if String.isEmpty (String.trim card.text) then
                []

            else if card.kind == "Energy" then
                [ ( EnergyText, card.text ) ]

            else
                [ ( TrainerText, card.text ) ]
           )


moveOf : Source -> Maybe String
moveOf source =
    case source of
        PokemonAbility name ->
            Just name

        PokemonAttack name ->
            Just name

        _ ->
            Nothing


keyOf : Card -> Source -> String
keyOf card source =
    case moveOf source of
        Just move ->
            card.name ++ "|" ++ move

        Nothing ->
            card.name


{-| The combos the card already has, each as its parts' names (the parts also appear in `existingFor`). -}
combosFor : Card -> Source -> List (List String)
combosFor card source =
    CardKnowledge.entries
        |> List.filter (\e -> appearsFor card source e.appearsAs)
        |> List.filterMap
            (\e ->
                case e.rule of
                    CardKnowledge.Combo parts ->
                        Just (List.map ruleName (List.concatMap CardKnowledge.expand parts))

                    _ ->
                        Nothing
            )


{-| What the card already has in `CardKnowledge`, rules and targets alike. -}
existingFor : Card -> Source -> List Need
existingFor card source =
    (CardKnowledge.entries |> List.filter (\e -> appearsFor card source e.appearsAs) |> List.concatMap (.rule >> CardKnowledge.expand >> List.map NeedsRule))
        ++ (CardKnowledge.targetEntries |> List.filter (\e -> appearsFor card source e.appearsAs) |> List.map (.target >> NeedsTarget))


appearsFor : Card -> Source -> CardKnowledge.Appearance -> Bool
appearsFor card source appearsAs =
    case ( appearsAs, source ) of
        ( PlayedTrainer name, TrainerText ) ->
            name == card.name

        ( Activated name, EnergyText ) ->
            name == card.name

        -- A Pokémon Tool is logged as "(id) Name was activated" too.
        ( Activated name, TrainerText ) ->
            name == card.name

        ( UsedMove used, _ ) ->
            Just used.move == moveOf source && used.pokemon == card.name

        _ ->
            False


{-| Any entry at all: a rule or a target. -}
hasEntry : Card -> Source -> Bool
hasEntry card source =
    not (List.isEmpty (existingFor card source))


{-| What is still missing for an effect. An existing entry is trusted whatever the text suggests, but only for
its own kind: a target entry does not cover a missing rule, nor the other way round. -}
remainingNeeds : Card -> Source -> String -> List Need
remainingNeeds card source text =
    remainingNeedsOf card source text


remainingNeedsOf : Card -> Source -> String -> List Need
remainingNeedsOf card source text =
    let
        existing =
            existingFor card source

        hasTarget =
            List.any isTarget existing

        hasRule =
            List.any (isTarget >> not) existing
    in
    suggestedFor source text
        |> List.filter
            (\need ->
                if isTarget need then
                    not hasTarget

                else
                    not hasRule
            )


needle : Card -> Source -> String
needle card source =
    case moveOf source of
        Just move ->
            "used " ++ move

        Nothing ->
            card.name


audit : Input -> Report
audit input =
    let
        triagedKeys =
            Set.fromList input.decisions

        analysed =
            input.cards
                |> List.concatMap
                    (\card ->
                        sourcesOf card
                            |> List.map (\( source, text ) -> { card = card, source = source, text = text, key = keyOf card source })
                    )

        pending =
            analysed |> List.filter (\a -> not (Set.member a.key triagedKeys))

        findingsFor { card, source, text, key } =
            remainingNeeds card source text
                |> List.map
                    (\need ->
                        { card = card
                        , source = source
                        , key = key
                        , rule = need
                        , text = text
                        , status = Candidate
                        , seenIn = List.length (List.filter (String.contains (needle card source)) input.fixtures)
                        }
                    )

        covered =
            pending
                |> List.filter (\{ card, source, text } -> (not (List.isEmpty (suggestedFor source text)) || structuralFor source text /= Nothing) && hasEntry card source)
                |> List.length

        allFindings =
            pending |> List.concatMap findingsFor

        unclassified =
            pending
                |> List.filter (\a -> isUnclassified a.text && structuralFor a.source a.text == Nothing && not (hasEntry a.card a.source))
                |> List.map (\a -> ( a.card, a.source, a.text ))

        inStandard =
            input.cards |> List.map .name |> Set.fromList

        -- A card is plain when none of its effects is a finding, covered by an entry, or unclassified.
        needsLook a =
            not (List.isEmpty (suggestedFor a.source a.text)) || isUnclassified a.text || structuralFor a.source a.text /= Nothing || hasEntry a.card a.source

        namesToLook =
            analysed |> List.filter needsLook |> List.map (\a -> a.card.name ++ "|" ++ a.card.set ++ "|" ++ a.card.number) |> Set.fromList

        isPlain card =
            not (Set.member (card.name ++ "|" ++ card.set ++ "|" ++ card.number) namesToLook)

        plain =
            input.cards |> List.filter isPlain

        stale =
            (List.map (\e -> { name = e.name, appearsAs = e.appearsAs }) CardKnowledge.targetEntries
                ++ List.map (\e -> { name = e.name, appearsAs = e.appearsAs }) CardKnowledge.entries
            )
                |> List.filter
                    (\entry ->
                        case entry.appearsAs of
                            PlayedTrainer name ->
                                not (Set.member name inStandard)

                            Activated name ->
                                not (Set.member name inStandard)

                            UsedMove used ->
                                not (Set.member used.pokemon inStandard)

                            UsedMoveByAny _ ->
                                False

                    )

        categoryOk finding =
            case input.options.category of
                Nothing ->
                    True

                Just wanted ->
                    String.toLower wanted == String.toLower (needName finding.rule)

        onlyOk finding =
            case input.options.only of
                Just "unverified" ->
                    finding.status == Candidate && finding.seenIn == 0

                Just "stale" ->
                    False

                Just "unclassified" ->
                    False

                Just "plain" ->
                    False

                _ ->
                    True

        ruleOrder finding =
            needName finding.rule

        sorted =
            allFindings
                |> List.filter (\f -> categoryOk f && onlyOk f)
                |> List.sortBy (\f -> ( ruleOrder f, min 1 f.seenIn, f.card.name ++ "|" ++ f.key ))

        windowed =
            sorted
                |> List.drop input.options.offset
                |> (if input.options.limit > 0 then
                        List.take input.options.limit

                    else
                        identity
                   )

        showOnly =
            input.options.only
    in
    { findings = windowed
    , unclassified =
        if showOnly == Nothing || showOnly == Just "unclassified" then
            unclassified

        else
            []
    , plainCards =
        if showOnly == Just "plain" then
            plain

        else
            []
    , cardsToReview = List.length input.cards - List.length plain
    , stale =
        if showOnly == Nothing || showOnly == Just "stale" then
            stale

        else
            []
    , scanned = List.length input.cards
    , covered = covered
    , triaged = List.length analysed - List.length pending
    }



-- THE REPORT


sourceLabel : Source -> String
sourceLabel source =
    case source of
        TrainerText ->
            "Trainer"

        EnergyText ->
            "Energy"

        PokemonAbility name ->
            "Ability " ++ name

        PokemonAttack name ->
            "Attack " ++ name


stubOf : Finding -> String
stubOf f =
    let
        quote s =
            "\"" ++ String.replace "\"" "\\\"" s ++ "\""

        appearsAs =
            case f.source of
                TrainerText ->
                    if String.contains "Tool" f.card.subtype then
                        "Activated " ++ quote f.card.name

                    else
                        "PlayedTrainer " ++ quote f.card.name

                EnergyText ->
                    "Activated " ++ quote f.card.name

                PokemonAbility move ->
                    "UsedMove { pokemon = " ++ quote f.card.name ++ ", move = " ++ quote move ++ " }"

                PokemonAttack move ->
                    "UsedMove { pokemon = " ++ quote f.card.name ++ ", move = " ++ quote move ++ " }"
    in
    String.join "\n"
        [ "    , { name = " ++ quote f.card.name
        , "      , appearsAs = " ++ appearsAs
        , "      , " ++ (if isTarget f.rule then "target" else "rule") ++ " = " ++ needName f.rule
        , "      , note = " ++ quote (String.trim f.text)
        , "      }"
        ]


renderFinding : Finding -> String
renderFinding f =
    let
        seen =
            if f.seenIn == 0 then
                "unverified (in no fixture)"

            else
                "in " ++ String.fromInt f.seenIn ++ " fixture(s), which pass"

    in
    String.join "\n"
        [ "  " ++ f.card.name ++ " (" ++ f.card.set ++ " " ++ f.card.number ++ ", " ++ f.card.subtype ++ ") - " ++ sourceLabel f.source ++ " - " ++ seen
        , "      " ++ String.trim f.text
        , String.join "\n" (List.map (\l -> "      " ++ l) (String.lines (stubOf f)))
        ]


render : Report -> String
render report =
    let
        byRule =
            report.findings
                |> List.foldl
                    (\f acc ->
                        case acc of
                            ( name, items ) :: rest ->
                                if name == needName f.rule then
                                    ( name, items ++ [ f ] ) :: rest

                                else
                                    ( needName f.rule, [ f ] ) :: acc

                            [] ->
                                [ ( needName f.rule, [ f ] ) ]
                    )
                    []
                |> List.reverse

        -- Rules first (the replay is wrong without them), targets last (a convenience).
        findingSections =
            (byRule |> List.filter (\( _, items ) -> not (List.any (\f -> isTarget f.rule) items)))
                ++ (byRule |> List.filter (\( _, items ) -> List.any (\f -> isTarget f.rule) items))
                |> List.map
                    (\( name, items ) ->
                        "== "
                            ++ name
                            ++ (if List.any (\f -> isTarget f.rule) items then " [target: nice to have, the replay only asks more questions without it] (" else " (")
                            ++ String.fromInt (List.length items)
                            ++ ")\n"
                            ++ String.join "\n" (List.map renderFinding items)
                    )

        unclassifiedSection =
            if List.isEmpty report.unclassified then
                []

            else
                [ "== Unclassified: moves cards, no rule matched ("
                    ++ String.fromInt (List.length report.unclassified)
                    ++ ")\n"
                    ++ String.join "\n"
                        (List.map
                            (\( card, source, text ) ->
                                "  " ++ card.name ++ " (" ++ card.set ++ " " ++ card.number ++ ") - " ++ sourceLabel source ++ ": " ++ String.trim text
                            )
                            report.unclassified
                        )
                ]

        staleSection =
            if List.isEmpty report.stale then
                []

            else
                [ "== Stale entries: card not in the Standard list ("
                    ++ String.fromInt (List.length report.stale)
                    ++ ")\n"
                    ++ String.join "\n" (List.map (\e -> "  " ++ e.name) report.stale)
                ]

        plainSection =
            if List.isEmpty report.plainCards then
                []

            else
                [ "== Plain cards: no effect moves a card somewhere the log hides ("
                    ++ String.fromInt (List.length report.plainCards)
                    ++ ")\n"
                    ++ String.join "\n" (List.map (\c -> "  " ++ c.name ++ " (" ++ c.set ++ " " ++ c.number ++ ")") report.plainCards)
                ]

        summary =
            "Scanned "
                ++ String.fromInt report.scanned
                ++ " cards: "
                ++ String.fromInt (List.length report.findings)
                ++ " finding(s) shown, "
                ++ String.fromInt report.covered
                ++ " effect(s) already covered, "
                ++ String.fromInt report.triaged
                ++ " triaged (decisions file). "
                ++ String.fromInt (report.scanned - report.cardsToReview)
                ++ " cards are plain (nothing to add, list them with --only plain), "
                ++ String.fromInt report.cardsToReview
                ++ " have an effect to look at."
    in
    String.join "\n\n" (findingSections ++ unclassifiedSection ++ plainSection ++ staleSection ++ [ summary ]) ++ "\n"



-- EVERY EFFECT, FOR THE INTERACTIVE PAGE


allRuleNames : List String
allRuleNames =
    List.map ruleName
        [ ShufflesFromDiscard
        , AttachesFromDiscard
        , ReturnsFromBoardToHand
        , AttachesFromBoard
        , DiscardsFromDeck
        , ShufflesOpponentBench
        , DiscardsFromOpponentHand
        , DiscardsFromHand
        , DiscardsFromBoard
        , PutsOnDeckFromDiscard
        , PlaysFromDiscard
        , PlaysTwoCopies
        ]


{-| Targets are a separate kind: a convenience, listed apart from the rules that keep a replay correct. -}
allTargetNames : List String
allTargetNames =
    List.map targetName [ NewestCopy, OnePokemon, FromActive, CountersOnActive, CountersOnBench ]


{-| `remaining` is what the card still lacks (`remainingNeeds`), `existing` what it has. Rules come first: a
missing rule is "candidate", a missing target alone is the lower-priority "target". -}
statusOf : List Need -> List Need -> Bool -> Bool -> String -> String
statusOf remaining existing isStructural unclassified text =
    if List.any (isTarget >> not) remaining then
        "candidate"

    else if not (List.isEmpty remaining) then
        "target"

    else if not (List.isEmpty existing) then
        -- an entry is trusted, whatever the text suggests
        "covered"

    else if isStructural then
        "structural"

    else if unclassified then
        "unclassified"

    else if String.trim text == "" then
        -- no effect text at all (a textless attack, a vanilla card): known plain
        "plain"

    else
        -- has text, no phrase matched: the audit cannot say it is fine
        "unchecked"


groupText : Action.ActionGroup -> String
groupText group =
    (group.raw
        :: List.concatMap
            (\d -> ("- " ++ d.raw) :: List.map (\b -> "   \u{2022} " ++ b.raw) d.bullets)
            group.details
    )
        |> String.join "\n"


{-| Where each action group of a replay sits, as the viewer addresses it (`section`, `group`), with
the group's own log text. scripts/rules-audit.js looks through these for the lines where a card is
played or used, and links each one to its place in the viewer. -}
positionsJson : String -> Encode.Value
positionsJson content =
    let
        linesOf section =
            case section of
                Replay.SetupSection lines ->
                    lines

                Replay.TurnSection _ lines ->
                    lines

                Replay.CheckupSection lines ->
                    lines

                Replay.ResultSection _ ->
                    []
    in
    (Replay.parse content).sections
        |> List.indexedMap
            (\si section ->
                Enrich.groupSection (linesOf section)
                    |> List.indexedMap
                        (\gi group ->
                            Encode.object
                                [ ( "section", Encode.int si )
                                , ( "group", Encode.int gi )
                                , ( "raw", Encode.string group.raw )
                                , ( "text", Encode.string (groupText group) )
                                ]
                        )
            )
        |> List.concat
        |> Encode.list identity


{-| Every effect of every card with where it stands, as JSON for scripts/rules-audit.js
to put into the interactive page. Filters are not applied: the page does that. -}
effectsJson : Input -> Encode.Value
effectsJson input =
    let
        sourceKind source =
            case source of
                TrainerText ->
                    "trainer"

                EnergyText ->
                    "energy"

                PokemonAbility _ ->
                    "ability"

                PokemonAttack _ ->
                    "attack"

        effectJson card ( source, text ) =
            let
                suggested =
                    suggestedFor source text

                existing =
                    existingFor card source
            in
            Encode.object
                [ ( "key", Encode.string (keyOf card source) )
                , ( "name", Encode.string card.name )
                , ( "set", Encode.string card.set )
                , ( "number", Encode.string card.number )
                , ( "kind", Encode.string card.kind )
                , ( "subtype", Encode.string card.subtype )
                , ( "source", Encode.string (sourceKind source) )
                , ( "move", Encode.string (moveOf source |> Maybe.withDefault "") )
                , ( "text", Encode.string (String.trim text) )
                , ( "suggested", Encode.list (needName >> Encode.string) suggested )
                , ( "existing", Encode.list (needName >> Encode.string) existing )
                , ( "combos", Encode.list (Encode.list Encode.string) (combosFor card source) )
                , ( "status", Encode.string (statusOf (remainingNeeds card source text) existing (structuralFor source text /= Nothing) (isUnclassified text) text) )
                , ( "structural", Encode.string (structuralFor source text |> Maybe.withDefault "") )
                , ( "seenIn", Encode.int (List.length (List.filter (String.contains (needle card source)) input.fixtures)) )
                ]

        cardEffects card =
            case sourcesOf card of
                [] ->
                    [ Encode.object
                        [ ( "key", Encode.string card.name )
                        , ( "name", Encode.string card.name )
                        , ( "set", Encode.string card.set )
                        , ( "number", Encode.string card.number )
                        , ( "kind", Encode.string card.kind )
                        , ( "subtype", Encode.string card.subtype )
                        , ( "source", Encode.string "none" )
                        , ( "move", Encode.string "" )
                        , ( "text", Encode.string "" )
                        , ( "suggested", Encode.list Encode.string [] )
                        , ( "existing", Encode.list Encode.string [] )
                        , ( "combos", Encode.list (Encode.list Encode.string) [] )
                        , ( "status", Encode.string "plain" )
                        , ( "structural", Encode.string "" )
                        , ( "seenIn", Encode.int 0 )
                        ]
                    ]

                sources ->
                    List.map (effectJson card) sources
    in
    Encode.object
        [ ( "rules", Encode.list Encode.string allRuleNames )
        , ( "targets", Encode.list Encode.string allTargetNames )
        , ( "effects", Encode.list identity (List.concatMap cardEffects input.cards) )
        , ( "staleEntries", Encode.list (.name >> Encode.string) (audit { input | options = { category = Nothing, only = Just "stale", offset = 0, limit = 0 } }).stale )
        ]
