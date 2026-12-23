module Ellie.Ui.CodeEditor exposing
    ( Config
    , Jump
    , Mode(..)
    , Symbol
    , view
    , viewSymbol
    )

import Ellie.Report as Report
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events
import Json.Decode as Decode
import Json.Decode.Pipeline as Decode
import Json.Encode as Encode


type Mode
    = Elm
    | Html


{-| A name in the code, as the language server describes it. `link` is its
documentation, for names from packages.
-}
type alias Symbol =
    { signature : String
    , link : Maybe { label : String, url : String }
    }


{-| Moves the cursor to a 1-based position and scrolls it into view; each new
`id` jumps once.
-}
type alias Jump =
    { line : Int
    , column : Int
    , id : Int
    }


{-| `problems` are underlined, and say what they are on hover.

Without `onChange` the editor is read only. `onSymbol` turns on
elm-language-server for this editor (Elm only): a hover card for the name
under the mouse, and the name under the cursor reported as it moves.

-}
type alias Config msg =
    { value : String
    , mode : Mode
    , problems : List Report.Problem
    , fontSize : Int
    , vimMode : Bool
    , lineWrapping : Bool
    , onChange : Maybe (String -> msg)
    , onSymbol : Maybe (Maybe Symbol -> msg)
    , jump : Maybe Jump
    }


view : Config msg -> Html msg
view config =
    Html.node "ellie-code-editor"
        (List.filterMap identity
            [ Maybe.map (\onChange -> Events.on "change" (Decode.map onChange (Decode.at [ "target", "editorValue" ] Decode.string))) config.onChange
            , Maybe.map (\onSymbol -> Events.on "symbol" (Decode.map onSymbol (Decode.field "detail" (Decode.nullable symbolDecoder)))) config.onSymbol
            ]
            ++ [ Attributes.class "relative block h-full w-full"
               , Attributes.property "editorValue" (Encode.string config.value)
               , Attributes.property "mode" (Encode.string (modeToString config.mode))
               , Attributes.property "linterMessages" (Encode.list encodeProblem config.problems)
               , Attributes.property "fontSize" (Encode.int config.fontSize)
               , Attributes.property "vimMode" (Encode.bool config.vimMode)
               , Attributes.property "lineWrapping" (Encode.bool config.lineWrapping)
               , Attributes.property "readOnly" (Encode.bool (config.onChange == Nothing))
               , Attributes.property "languageServer" (Encode.bool (config.onSymbol /= Nothing))
               , Attributes.property "jump" (Maybe.withDefault Encode.null (Maybe.map encodeJump config.jump))
               ]
        )
        []


{-| The type of the name at the cursor, like a status line; the hover card
shows more. Works with the keyboard and on touch screens. Hidden when the
cursor isn't on a name.
-}
viewSymbol : Maybe Symbol -> Html msg
viewSymbol symbol =
    case symbol of
        Just { signature, link } ->
            Html.div [ Attributes.class "flex h-7 shrink-0 items-center gap-x-3 border-t border-ctp-surface0 bg-ctp-mantle px-3 text-xs" ]
                [ Html.code [ Attributes.class "min-w-0 flex-1 truncate text-ctp-subtext1", Attributes.title signature ]
                    [ Html.text (String.join " " (String.words signature)) ]
                , case link of
                    Just { label, url } ->
                        Html.a
                            [ Attributes.href url
                            , Attributes.target "_blank"
                            , Attributes.rel "noopener"
                            , Attributes.title (label ++ " on package.elm-lang.org")
                            , Attributes.class "shrink-0 font-medium text-ctp-mauve hover:underline"
                            ]
                            [ Html.text "Docs ↗" ]

                    Nothing ->
                        Html.text ""
                ]

        Nothing ->
            Html.text ""


symbolDecoder : Decode.Decoder Symbol
symbolDecoder =
    Decode.succeed Symbol
        |> Decode.required "signature" Decode.string
        |> Decode.required "link"
            (Decode.nullable
                (Decode.succeed (\label url -> { label = label, url = url })
                    |> Decode.required "label" Decode.string
                    |> Decode.required "url" Decode.string
                )
            )


modeToString : Mode -> String
modeToString mode =
    case mode of
        Elm ->
            "elm"

        Html ->
            "htmlmixed"


encodeJump : Jump -> Encode.Value
encodeJump { line, column, id } =
    Encode.object
        [ ( "line", Encode.int line )
        , ( "column", Encode.int column )
        , ( "id", Encode.int id )
        ]


{-| CodeMirror's lint addon takes 0-based `{ line, ch }`.
-}
encodeProblem : Report.Problem -> Encode.Value
encodeProblem { title, region } =
    let
        position { line, column } =
            Encode.object
                [ ( "line", Encode.int (line - 1) )
                , ( "ch", Encode.int (column - 1) )
                ]
    in
    Encode.object
        [ ( "severity", Encode.string "error" )
        , ( "message", Encode.string title )
        , ( "from", position region.start )
        , ( "to", position region.end )
        ]
