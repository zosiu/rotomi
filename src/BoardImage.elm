module BoardImage exposing
    ( Board
    , Card
    , Pokemon
    , Side
    , Stadium
    , cards
    , energyTypes
    , height
    , render
    , width
    )

{-| A picture of a board position: both players' Active and Benched Pokémon with
their attached cards and damage, hands, prizes, deck, discard pile and the Stadium,
as SVG text.

It is a plain function from position data to a `String`, so the same picture serves
the MCP server (rasterised to PNG there) and the web page (put into the page with the
`innerHTML` property, or offered as a download). It knows nothing of the viewer's
types: whoever has the position fills in a `Board`.

Card pictures are passed in as addresses (`images`, by card id); a card without one is
drawn as a tile with its name.

-}

import Dict exposing (Dict)


-- DATA


type alias Card =
    { id : String
    , name : String
    }


type alias Pokemon =
    { card : Card
    , evolvedFrom : List Card
    , attached : List Card
    , damage : Int
    , conditions : List String
    }


type alias Side =
    { player : String
    , active : Maybe Pokemon
    , bench : List Pokemon
    , handKnown : List Card
    , handHidden : Int
    , deck : Int
    , discardCount : Int
    , prizes : Int
    }


{-| `cards`: one card, or the two halves of a Legendary Stadium in the order they are read. -}
type alias Stadium =
    { player : String
    , cards : List Card
    }


{-| `opponent` is drawn at the top, `recorder` at the bottom. -}
type alias Board =
    { title : String
    , subtitle : String
    , opponent : Side
    , recorder : Side
    , stadium : Maybe Stadium
    }


{-| The Energy types that have an icon: the picture takes it from `images` under `"icon:" ++ type`. -}
energyTypes : List String
energyTypes =
    Dict.keys energyColors


{-| Every card the picture shows, once each: to look up their pictures. -}
cards : Board -> List Card
cards board =
    let
        ofPokemon p =
            p.card :: p.evolvedFrom ++ p.attached

        ofSide s =
            List.concatMap ofPokemon (List.filterMap identity [ s.active ] ++ s.bench)
                ++ s.handKnown
    in
    (ofSide board.opponent ++ ofSide board.recorder ++ (board.stadium |> Maybe.map .cards |> Maybe.withDefault []))
        |> List.foldl
            (\card ( seen, acc ) ->
                if Dict.member card.id seen then
                    ( seen, acc )

                else
                    ( Dict.insert card.id () seen, card :: acc )
            )
            ( Dict.empty, [] )
        |> Tuple.second
        |> List.reverse


width : Int
width =
    1280


height : Int
height =
    1100


sideHeight : Float
sideHeight =
    440


-- A TINY SVG TREE


type Node
    = El String (List ( String, String )) (List Node)
    | Txt String


toString : Node -> String
toString node =
    case node of
        Txt content ->
            escape content

        El tag attrs children ->
            "<"
                ++ tag
                ++ String.concat (List.map (\( k, v ) -> " " ++ k ++ "=\"" ++ escape v ++ "\"") attrs)
                ++ (if List.isEmpty children then
                        "/>"

                    else
                        ">" ++ String.concat (List.map toString children) ++ "</" ++ tag ++ ">"
                   )


escape : String -> String
escape s =
    s
        |> String.replace "&" "&amp;"
        |> String.replace "<" "&lt;"
        |> String.replace ">" "&gt;"
        |> String.replace "\"" "&quot;"


num : Float -> String
num =
    String.fromFloat


rect : Float -> Float -> Float -> Float -> List ( String, String ) -> Node
rect x y w h extra =
    El "rect" ([ ( "x", num x ), ( "y", num y ), ( "width", num w ), ( "height", num h ) ] ++ extra) []


circle : Float -> Float -> Float -> List ( String, String ) -> Node
circle cx cy r extra =
    El "circle" ([ ( "cx", num cx ), ( "cy", num cy ), ( "r", num r ) ] ++ extra) []


type alias TextStyle =
    { size : Float
    , fill : String
    , bold : Bool
    , anchor : String
    }


plain : TextStyle
plain =
    { size = 14, fill = colors.text, bold = False, anchor = "start" }


label : Float -> Float -> TextStyle -> String -> Node
label x y style content =
    El "text"
        [ ( "x", num x )
        , ( "y", num y )
        , ( "font-size", num style.size )
        , ( "font-weight"
          , if style.bold then
                "bold"

            else
                "normal"
          )
        , ( "fill", style.fill )
        , ( "text-anchor", style.anchor )
        ]
        [ Txt content ]


colors :
    { table : String
    , tableEdge : String
    , panel : String
    , text : String
    , dim : String
    , red : String
    , blue : String
    , redDark : String
    , blueDark : String
    , cardFill : String
    , cardEdge : String
    , back : String
    , backEdge : String
    , damage : String
    , dark : String
    }
colors =
    { table = "#1d2b36"
    , tableEdge = "#2c4050"
    , panel = "#243746"
    , text = "#eef3f6"
    , dim = "#9fb3c0"
    , red = "#e5484d"
    , blue = "#4a90e2"
    , redDark = "#8a2f33"
    , blueDark = "#2a5a9a"
    , cardFill = "#33495a"
    , cardEdge = "#8fa6b5"
    , back = "#2a4d8f"
    , backEdge = "#9bb7e8"
    , damage = "#d64545"
    , dark = "#0e1519"
    }


energyColors : Dict String String
energyColors =
    Dict.fromList
        [ ( "grass", "#4caf50" )
        , ( "fire", "#f2542d" )
        , ( "water", "#2f9bf0" )
        , ( "lightning", "#f6d12e" )
        , ( "psychic", "#a95bd0" )
        , ( "fighting", "#b5693c" )
        , ( "darkness", "#3b4a57" )
        , ( "metal", "#9aa8b3" )
        , ( "dragon", "#c9a227" )
        , ( "fairy", "#f08cb8" )
        , ( "colorless", "#d5dde2" )
        ]



-- TEXT HELPERS


truncate : Int -> String -> String
truncate chars s =
    if String.length s > chars then
        String.left (chars - 1) s ++ "…"

    else
        s


{-| Lines of at most `chars` characters, broken on spaces; the last line is cut when there are more than `maxLines`. -}
wrap : Int -> Int -> String -> List String
wrap chars maxLines s =
    let
        step word ( done, line ) =
            if line /= "" && String.length line + 1 + String.length word > chars then
                ( line :: done, word )

            else if line == "" then
                ( done, word )

            else
                ( done, line ++ " " ++ word )

        ( doneReversed, last ) =
            List.foldl step ( [], "" ) (String.words s)

        lines =
            List.reverse
                (if last == "" then
                    doneReversed

                 else
                    last :: doneReversed
                )
    in
    if List.length lines > maxLines then
        List.take (maxLines - 1) lines
            ++ [ truncate chars (String.join " " (List.drop (maxLines - 1) lines)) ]

    else
        lines


withoutIds : String -> String
withoutIds line =
    -- "(sv1_173) Energy Switch" reads better as "Energy Switch".
    let
        isId inside =
            String.contains "_" inside && not (String.contains " " inside)

        dropId piece =
            case String.split ")" piece of
                inside :: after ->
                    if isId inside && not (List.isEmpty after) then
                        String.trimLeft (String.join ")" after)

                    else
                        "(" ++ piece

                [] ->
                    "(" ++ piece
    in
    case String.split "(" line of
        first :: rest ->
            first ++ String.concat (List.map dropId rest)

        [] ->
            line


-- CARDS


type alias Context =
    { images : Dict String String
    }


{-| One card face: its picture, or the name on a tile when there is none. -}
cardFace : Context -> Float -> Float -> Float -> Float -> Card -> String -> List Node
cardFace ctx x y w h card fill =
    let
        radius =
            toFloat (round (w * 0.06))

        edge =
            rect x y w h [ ( "rx", num radius ), ( "fill", "none" ), ( "stroke", colors.cardEdge ), ( "stroke-width", "1.5" ) ]
    in
    case Dict.get card.id ctx.images of
        Just url ->
            let
                clipId =
                    "clip-" ++ num x ++ "-" ++ num y
            in
            [ El "clipPath" [ ( "id", clipId ) ] [ rect x y w h [ ( "rx", num radius ) ] ]
            , El "image"
                [ ( "href", url )
                , ( "x", num x )
                , ( "y", num y )
                , ( "width", num w )
                , ( "height", num h )
                , ( "preserveAspectRatio", "xMidYMid slice" )
                , ( "clip-path", "url(#" ++ clipId ++ ")" )
                ]
                []
            , edge
            ]

        Nothing ->
            let
                size =
                    if w >= 110 then
                        14

                    else
                        11
            in
            rect x y w h [ ( "rx", num radius ), ( "fill", fill ) ]
                :: List.indexedMap
                    (\i line -> label (x + w / 2) (y + 26 + toFloat i * (size + 3)) { plain | size = size, bold = True, anchor = "middle" } line)
                    (wrap (floor (w / (size * 0.55))) 4 card.name)
                ++ [ edge ]


cardBack : Float -> Float -> Float -> Float -> List Node
cardBack x y w h =
    let
        cx =
            x + w / 2

        cy =
            y + h / 2

        ball =
            min w h * 0.2
    in
    [ rect x y w h [ ( "rx", num (w * 0.08) ), ( "fill", colors.back ), ( "stroke", colors.backEdge ), ( "stroke-width", "1.5" ) ]
    , circle cx cy ball [ ( "fill", "none" ), ( "stroke", colors.backEdge ), ( "stroke-width", "2" ) ]
    , El "line" [ ( "x1", num (cx - ball) ), ( "y1", num cy ), ( "x2", num (cx + ball) ), ( "y2", num cy ), ( "stroke", colors.backEdge ), ( "stroke-width", "2" ) ] []
    ]


emptySlot : Float -> Float -> Float -> Float -> String -> List Node
emptySlot x y w h caption =
    [ rect x y w h [ ( "rx", "8" ), ( "fill", "none" ), ( "stroke", colors.tableEdge ), ( "stroke-width", "1.5" ), ( "stroke-dasharray", "6 5" ) ]
    , label (x + w / 2) (y + h / 2 + 4) { plain | size = 12, fill = colors.dim, anchor = "middle" } caption
    ]


{-| The type of a basic Energy ("Basic Fire Energy" is "fire"); nothing for any other card. -}
energyType : String -> Maybe String
energyType name =
    let
        lower =
            String.toLower name

        base =
            if String.startsWith "basic " lower then
                String.dropLeft 6 lower

            else
                lower
    in
    if String.endsWith " energy" base && Dict.member (String.dropRight 7 base) energyColors then
        Just (String.dropRight 7 base)

    else
        Nothing


{-| The initials of a card's name, for a card without a picture. -}
initials : String -> String
initials name =
    name
        |> String.words
        |> List.filterMap (String.uncons >> Maybe.map (Tuple.first >> String.fromChar))
        |> String.concat
        |> String.left 3
        |> String.toUpper


{-| A round token on a card, like the viewer's: a coloured disc with a white rim. -}
token : Float -> Float -> Float -> String -> List Node -> List Node
token cx cy r fill inside =
    circle cx cy r [ ( "fill", fill ), ( "stroke", "#ffffff" ), ( "stroke-opacity", "0.85" ), ( "stroke-width", "1.5" ) ]
        :: inside


{-| White text with a dark outline, readable on any picture. -}
outlined : Float -> Float -> Float -> String -> Node
outlined x y size content =
    El "text"
        [ ( "x", num x )
        , ( "y", num y )
        , ( "font-size", num size )
        , ( "font-weight", "bold" )
        , ( "fill", "#ffffff" )
        , ( "stroke", "#000000" )
        , ( "stroke-width", "3" )
        , ( "stroke-opacity", "0.8" )
        , ( "paint-order", "stroke" )
        , ( "text-anchor", "middle" )
        ]
        [ Txt content ]


{-| A picture cropped to a shape's middle: `clip` is the shape (a circle or a rectangle). -}
cropped : String -> Node -> String -> Float -> Float -> Float -> Float -> Node
cropped clipId clip url x y w h =
    El "g"
        []
        [ El "clipPath" [ ( "id", clipId ) ] [ clip ]
        , El "image"
            [ ( "href", url )
            , ( "x", num x )
            , ( "y", num y )
            , ( "width", num w )
            , ( "height", num h )
            , ( "preserveAspectRatio", "xMidYMid slice" )
            , ( "clip-path", "url(#" ++ clipId ++ ")" )
            ]
            []
        ]


{-| An Energy as a disc: its type's icon (or colour) for a basic Energy, the card's picture or initials for any other, with the number of copies in the middle. -}
energyDisc : Context -> Float -> Float -> Float -> ( Card, Int ) -> List Node
energyDisc ctx cx cy r ( card, count ) =
    let
        kind =
            energyType card.name

        fill =
            kind |> Maybe.andThen (\t -> Dict.get t energyColors) |> Maybe.withDefault "#e2e8f0"

        clipId =
            "disc-" ++ num cx ++ "-" ++ num cy

        face =
            case kind of
                Just t ->
                    case Dict.get ("icon:" ++ t) ctx.images of
                        Just icon ->
                            [ cropped clipId (circle cx cy r []) icon (cx - r) (cy - r) (2 * r) (2 * r) ]

                        Nothing ->
                            []

                Nothing ->
                    case Dict.get card.id ctx.images of
                        Just url ->
                            [ cropped clipId (circle cx cy r []) url (cx - r * 1.5) (cy - r + (2 * r - 2 * r * 1.5 * 1.397) * 0.3) (r * 3) (r * 3 * 1.397) ]

                        Nothing ->
                            [ label cx (cy + 3.5) { plain | size = 9, fill = "#4a5568", bold = True, anchor = "middle" } (initials card.name) ]
    in
    token cx cy r fill face
        ++ (if count > 1 then
                [ outlined cx (cy + 6.5) 19 (String.fromInt count) ]

            else
                []
           )


{-| A Tool or other attached card as a small picture, or its initials. -}
toolTile : Context -> Float -> Float -> Card -> List Node
toolTile ctx x y card =
    let
        w =
            40

        h =
            28

        shape =
            rect x y w h [ ( "rx", "3" ) ]

        rim =
            rect x y w h [ ( "rx", "3" ), ( "fill", "none" ), ( "stroke", "#ffffff" ), ( "stroke-opacity", "0.85" ), ( "stroke-width", "1.5" ) ]
    in
    case Dict.get card.id ctx.images of
        Just url ->
            [ cropped ("tool-" ++ num x ++ "-" ++ num y) shape url (x + (w - w * 1.5) / 2) (y + (h - w * 1.5 * 1.397) * 0.2) (w * 1.5) (w * 1.5 * 1.397), rim ]

        Nothing ->
            [ rect x y w h [ ( "rx", "3" ), ( "fill", "#e2e8f0" ), ( "stroke", "#ffffff" ), ( "stroke-opacity", "0.85" ), ( "stroke-width", "1.5" ) ]
            , label (x + w / 2) (y + h / 2 + 4) { plain | size = 11, fill = "#4a5568", bold = True, anchor = "middle" } (initials card.name)
            ]


{-| A special condition as a round token: the same colours as the viewer. -}
conditionToken : Float -> Float -> String -> List Node
conditionToken cx cy condition =
    let
        glyph fill inside =
            token cx cy 15 fill inside

        white =
            [ ( "fill", "#ffffff" ) ]
    in
    case condition of
        "Asleep" ->
            glyph "#3182ce" [ outlined cx (cy + 5) 14 "zZ" ]

        "Confused" ->
            glyph "#805ad5" [ outlined cx (cy + 6) 18 "?" ]

        "Paralyzed" ->
            glyph "#ecc94b"
                [ El "polygon" ([ ( "points", String.join " " (List.map (\( dx, dy ) -> num (cx + dx) ++ "," ++ num (cy + dy)) [ ( 2, -9 ), ( -5, 1 ), ( -0.5, 1 ), ( -2, 9 ), ( 5, -2 ), ( 0.5, -2 ) ]) ) ] ++ white) [] ]

        "Burned" ->
            glyph "#a82222"
                [ El "path" ([ ( "d", "M" ++ num cx ++ "," ++ num (cy - 9) ++ " C" ++ num (cx + 4) ++ "," ++ num (cy - 3) ++ " " ++ num (cx + 7) ++ "," ++ num cy ++ " " ++ num (cx + 7) ++ "," ++ num (cy + 3) ++ " A7,7 0 0 1 " ++ num (cx - 7) ++ "," ++ num (cy + 3) ++ " C" ++ num (cx - 7) ++ "," ++ num cy ++ " " ++ num (cx - 3) ++ "," ++ num (cy - 2) ++ " " ++ num cx ++ "," ++ num (cy - 9) ++ " Z" ) ] ++ [ ( "fill", "#ffd8a8" ) ]) [] ]

        "Poisoned" ->
            glyph "#2f855a"
                [ circle cx (cy - 2) 7 white
                , rect (cx - 4) (cy + 3) 8 5 (( "rx", "1" ) :: white)
                , circle (cx - 2.8) (cy - 2) 1.8 [ ( "fill", "#2f855a" ) ]
                , circle (cx + 2.8) (cy - 2) 1.8 [ ( "fill", "#2f855a" ) ]
                ]

        other ->
            glyph "#4a5568" [ label cx (cy + 4) { plain | size = 11, bold = True, anchor = "middle" } (String.left 1 other) ]


{-| A Pokémon in play, drawn like the viewer's board: the card, its Energy as discs
over the bottom-left corner, Tools as small pictures down the left edge, the damage
counter and the special conditions down the right edge, then the name. -}
pokemon : Context -> Float -> Float -> Float -> Float -> Pokemon -> List Node
pokemon ctx x y w h p =
    let
        isEnergy card =
            String.contains "energy" (String.toLower card.name)

        energies =
            p.attached
                |> List.filter isEnergy
                |> List.sortBy (\c -> ( if energyType c.name /= Nothing then 0 else 1, c.name ))
                |> groupCardsBy .name

        tools =
            List.filter (not << isEnergy) p.attached

        r =
            13

        gap =
            min (2 * r + 2) ((w + 4) / toFloat (max 1 (List.length energies)))

        energyDiscs =
            List.concat (List.indexedMap (\i group -> energyDisc ctx (x + toFloat i * gap) (y + h) r group) energies)

        toolTiles =
            List.concat (List.indexedMap (\i card -> toolTile ctx (x - 10) (y + h * 0.25 + toFloat i * 32) card) tools)

        counterY =
            y + h * 0.25 + 16

        damage =
            if p.damage > 0 then
                token (x + w - 18) counterY 18 "#d69e2e" [ outlined (x + w - 18) (counterY + 6.5) 19 (String.fromInt p.damage) ]

            else
                []

        conditions =
            List.concat (List.indexedMap (\i c -> conditionToken (x + w - 18 - toFloat i * 32) (counterY + 36) c) p.conditions)

        from =
            if List.isEmpty p.evolvedFrom then
                []

            else
                [ label x (y + h + 44) { plain | size = 10, fill = colors.dim } (truncate (floor (w / 5.6)) ("← " ++ String.join ", " (List.map .name p.evolvedFrom))) ]
    in
    cardFace ctx x y w h p.card "#3a5a4a"
        ++ toolTiles
        ++ damage
        ++ conditions
        ++ energyDiscs
        ++ (label x (y + h + 30) { plain | size = 12, bold = True } (truncate (floor (w / 6.4)) p.card.name) :: from)



-- ONE SIDE OF THE TABLE


{-| A count in the corner of a card. -}
countBadge : Float -> Float -> String -> List Node
countBadge cx cy content =
    [ circle cx cy 14 [ ( "fill", colors.dark ), ( "stroke", colors.cardEdge ), ( "stroke-width", "1.5" ) ]
    , label cx (cy + 5) { plain | size = 14, bold = True, anchor = "middle" } content
    ]


{-| One player's Prize cards, deck and discard pile: a card each, in the player's colour, named and with its size in the corner. -}
piles : Float -> Float -> String -> Side -> List Node
piles x y fill side =
    let
        w =
            84

        h =
            46

        pile i caption count =
            let
                px =
                    x + toFloat i * (w + 10)
            in
            [ rect px y w h [ ( "rx", "6" ), ( "fill", fill ), ( "stroke", colors.cardEdge ), ( "stroke-width", "1.5" ) ]
            , label (px + w / 2) (y + h / 2 + 5) { plain | size = 13, bold = True, anchor = "middle" } caption
            ]
                ++ countBadge (px + w - 4) (y + 4) (String.fromInt count)
    in
    pile 0 "Prizes" side.prizes
        ++ pile 1 "Deck" side.deck
        ++ pile 2 "Discard" side.discardCount


{-| Known cards face up, one card for all copies of it with a count; the hidden
ones as one card back with their count. -}
hand : Context -> Float -> Float -> Side -> List Node
hand ctx x y side =
    let
        w =
            78

        h =
            109

        known =
            List.length side.handKnown

        groups =
            groupCards side.handKnown

        slots =
            List.length groups
                + (if side.handHidden > 0 then
                    1

                   else
                    0
                  )

        step =
            if slots > 1 then
                min (w + 10) ((1000 - w) / toFloat (slots - 1))

            else
                w + 10

        badge cx cy n =
            if n > 1 then
                countBadge cx cy ("×" ++ String.fromInt n)

            else
                []

        group i ( card, n ) =
            let
                gx =
                    x + toFloat i * step
            in
            cardFace ctx gx y w h card "#5a4a3a" ++ badge (gx + w - 6) (y + 6) n

        hiddenX =
            x + toFloat (List.length groups) * step

        title =
            "Hand "
                ++ String.fromInt (known + side.handHidden)
                ++ (if side.handHidden > 0 && known > 0 then
                        " (" ++ String.fromInt known ++ " known)"

                    else if side.handHidden > 0 then
                        " (hidden)"

                    else
                        ""
                   )
    in
    label x (y - 6) { plain | size = 13, bold = True } title
        :: List.concat (List.indexedMap group groups)
        ++ (if side.handHidden > 0 then
                cardBack hiddenX y w h ++ badge (hiddenX + w - 6) (y + 6) side.handHidden

            else
                []
           )


{-| Cards with the number of copies, in the order they first appear. -}
groupCards : List Card -> List ( Card, Int )
groupCards =
    groupCardsBy .id


groupCardsBy : (Card -> String) -> List Card -> List ( Card, Int )
groupCardsBy key cardList =
    List.foldl
        (\card acc ->
            if List.any (\( c, _ ) -> key c == key card) acc then
                List.map
                    (\( c, n ) ->
                        if key c == key card then
                            ( c, n + 1 )

                        else
                            ( c, n )
                    )
                    acc

            else
                acc ++ [ ( card, 1 ) ]
        )
        []
        cardList


{-| One player's half of the table. `handFirst`: the hand above the Pokémon (the opponent's side). -}
sideView : Context -> Float -> String -> Bool -> Side -> List Node
sideView ctx y color handFirst s =
    let
        handY =
            if handFirst then
                y + 28

            else
                y + 292

        rowY =
            if handFirst then
                y + 164

            else
                y + 18

        benchStep =
            min 136 (990 / toFloat (max 1 (List.length s.bench)))

        benchSlot i benched =
            pokemon ctx (206 + toFloat i * benchStep) rowY (benchStep - 10) 176 benched
    in
    [ rect gutter (y - 6) (toFloat width - gutter - 12) sideHeight [ ( "rx", "14" ), ( "fill", colors.panel ), ( "fill-opacity", "0.55" ) ]
    , rect gutter (y - 6) 6 sideHeight [ ( "rx", "3" ), ( "fill", color ) ]
    , -- The player's name runs up the left edge, like the viewer's RED / BLUE.
      El "text"
        [ ( "transform", "rotate(-90 " ++ num (gutter - 12) ++ " " ++ num (y - 6 + sideHeight / 2) ++ ")" )
        , ( "x", num (gutter - 12) )
        , ( "y", num (y - 6 + sideHeight / 2 + 6) )
        , ( "font-size", "18" )
        , ( "font-weight", "bold" )
        , ( "fill", color )
        , ( "text-anchor", "middle" )
        ]
        [ Txt (truncate 28 s.player) ]
    , El "g"
        [ ( "transform", "translate(" ++ num inset ++ ",0)" ) ]
        (hand ctx 32 handY s
            ++ [ label 32 (rowY - 6) { plain | size = 12, fill = colors.dim } "Active" ]
            ++ (case s.active of
                    Just active ->
                        pokemon ctx 32 rowY 150 210 active

                    Nothing ->
                        emptySlot 32 rowY 150 210 "No Active"
               )
            ++ [ label 206 (rowY - 6) { plain | size = 12, fill = colors.dim } "Bench" ]
            ++ List.concat (List.indexedMap benchSlot s.bench)
        )
    ]


{-| Where a side's panel starts: the room to its left is for the player's name. -}
gutter : Float
gutter =
    40


{-| How far a side's contents are moved right, clear of the coloured bar. -}
inset : Float
inset =
    36



-- THE WHOLE PICTURE


{-| The SVG text for a board. `images`: a picture address (or data: URI) by card id. -}
render : Dict String String -> Board -> String
render images board =
    let
        ctx =
            { images = images }

        topY =
            76

        midY =
            topY + sideHeight

        stadium =
            label 68 (midY + 14) { plain | size = 12, fill = colors.dim } "Stadium"
                :: (case board.stadium of
                        Just st ->
                            let
                                textX =
                                    68 + toFloat (List.length st.cards) * 78 + 6
                            in
                            List.concat (List.indexedMap (\i card -> cardFace ctx (68 + toFloat i * 78) (midY + 20) 70 98 card "#5a4a3a") st.cards)
                                ++ [ label textX (midY + 52) { plain | size = 16, bold = True } (st.cards |> List.head |> Maybe.map .name |> Maybe.withDefault "")
                                   , label textX (midY + 74) { plain | size = 12, fill = colors.dim } ("played by " ++ st.player)
                                   ]

                        Nothing ->
                            [ label 68 (midY + 50) { plain | size = 13, fill = colors.dim } "none in play" ]
                   )

        -- Three piles are 84 + 10 + 84 + 10 + 84 wide, two rows 46 + 10 + 46 high: centred in the band between the two sides (midY - 6 to midY + 128).
        pileGroup y fill side =
            piles ((toFloat width - 272) / 2) y fill side
    in
    El "svg"
        [ ( "xmlns", "http://www.w3.org/2000/svg" )
        , ( "viewBox", "0 0 " ++ String.fromInt width ++ " " ++ String.fromInt height )
        , ( "width", String.fromInt width )
        , ( "height", String.fromInt height )
        , ( "font-family", "Helvetica, Arial, sans-serif" )
        ]
        ([ rect 0 0 (toFloat width) (toFloat height) [ ( "fill", colors.table ) ]
         , label 24 32 { plain | size = 20, bold = True } board.title
         , label 24 56 { plain | size = 15, fill = colors.dim } (truncate 150 (withoutIds board.subtitle))
         ]
            -- The same colours as the viewer: the opponent is red, the recorder blue.
            ++ sideView ctx topY colors.red True board.opponent
            ++ stadium
            ++ pileGroup (midY + 10) colors.redDark board.opponent
            ++ pileGroup (midY + 66) colors.blueDark board.recorder
            ++ sideView ctx (midY + 134) colors.blue False board.recorder
        )
        |> toString
