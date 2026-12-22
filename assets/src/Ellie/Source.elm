module Ellie.Source exposing (path, withModule)

{-| What a program's `module` line says: which file elm wants it in.
-}


{-| `module Page.Home` is `src/Page/Home.elm`. Without a name elm accepts, it's
`src/Main.elm`, and elm says what's wrong.
-}
path : String -> String
path source =
    let
        name =
            case moduleName source of
                Just written ->
                    if isModuleName written then
                        written

                    else
                        "Main"

                Nothing ->
                    "Main"
    in
    "src/" ++ String.replace "." "/" name ++ ".elm"


{-| Elm 0.19.0 ran programs without a `module` line; later versions refuse them.
Those get the line 0.19.0 went by. A blank program stays blank.
-}
withModule : String -> String
withModule source =
    if moduleName source == Nothing && not (String.isEmpty (skipComments source)) then
        "module Main exposing (..)\n\n" ++ source

    else
        source


moduleName : String -> Maybe String
moduleName source =
    case String.words (String.left 200 (skipComments source)) of
        "module" :: name :: _ ->
            Just name

        "port" :: "module" :: name :: _ ->
            Just name

        "effect" :: "module" :: name :: _ ->
            Just name

        _ ->
            Nothing


isModuleName : String -> Bool
isModuleName name =
    List.all
        (\part ->
            case String.uncons part of
                Just ( first, rest ) ->
                    Char.isUpper first && String.all (\char -> Char.isAlphaNum char || char == '_') rest

                Nothing ->
                    False
        )
        (String.split "." name)


{-| The source from its first code on. It goes character by character so that it
never reads past the comments: the editor asks on every keystroke.
-}
skipComments : String -> String
skipComments source =
    let
        trimmed =
            String.trimLeft source
    in
    case String.left 2 trimmed of
        "--" ->
            skipComments (skipLine trimmed)

        "{-" ->
            skipComments (skipBlock 1 (String.dropLeft 2 trimmed))

        _ ->
            trimmed


skipLine : String -> String
skipLine source =
    case String.uncons source of
        Just ( '\n', rest ) ->
            rest

        Just ( _, rest ) ->
            skipLine rest

        Nothing ->
            ""


{-| Block comments nest; `depth` is how many are open.
-}
skipBlock : Int -> String -> String
skipBlock depth source =
    if depth == 0 || String.isEmpty source then
        source

    else
        case String.left 2 source of
            "-}" ->
                skipBlock (depth - 1) (String.dropLeft 2 source)

            "{-" ->
                skipBlock (depth + 1) (String.dropLeft 2 source)

            _ ->
                skipBlock depth (String.dropLeft 1 source)
