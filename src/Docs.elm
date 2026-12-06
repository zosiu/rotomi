module Docs exposing (Rules, rules, sections)

{-| The rules document the MCP server ships, split by its `##` headings so a
question can fetch one section. The server reads the file; this module reads the text.
-}


type alias Section =
    { title : String, body : String }


type alias Rules =
    { text : String
    , titles : List String
    , -- Whether a section was asked for and none matched.
      found : Bool
    }


{-| The `##` sections; the text before the first heading is the introduction. -}
sections : String -> List Section
sections markdown =
    let
        step line ( done, current ) =
            case String.dropLeft 3 line |> headingOf line of
                Just title ->
                    ( current :: done, { title = title, lines = [ line ] } )

                Nothing ->
                    ( done, { current | lines = line :: current.lines } )

        ( finished, last ) =
            String.lines markdown
                |> List.foldl step ( [], { title = "Introduction", lines = [] } )
    in
    (last :: finished)
        |> List.reverse
        |> List.map (\part -> { title = part.title, body = String.trim (String.join "\n" (List.reverse part.lines)) })
        |> List.filter (\part -> part.body /= "")


headingOf : String -> String -> Maybe String
headingOf line rest =
    if String.startsWith "## " line then
        Just (String.trim rest)

    else
        Nothing


{-| All rules when no section is given; otherwise the sections whose title contains the text (any case). -}
rules : String -> Maybe String -> Rules
rules markdown section =
    let
        all =
            sections markdown

        titles =
            List.map .title all
    in
    case section of
        Nothing ->
            { text = markdown, titles = titles, found = True }

        Just wanted ->
            let
                hits =
                    List.filter (\s -> String.contains (String.toLower wanted) (String.toLower s.title)) all
            in
            { text = String.join "\n\n" (List.map .body hits), titles = titles, found = not (List.isEmpty hits) }
