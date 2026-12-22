module Ellie.Ui.CodeEditor exposing
    ( Config
    , Jump
    , LinterMessage
    , Mode(..)
    , Symbol
    , view
    )

import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events
import Json.Decode as Decode
import Json.Decode.Pipeline as Pipeline
import Json.Encode as Encode


type Mode
    = Elm
    | Html


{-| Positions are 1-based, as elm reports them.
-}
type alias LinterMessage =
    { message : String
    , from : { line : Int, column : Int }
    , to : { line : Int, column : Int }
    }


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


{-| Without `onChange` the editor is read only. `onSymbol` turns on
elm-language-server for this editor (Elm only): a
hover card for the name under the mouse, and the name under the cursor
reported as it moves.
-}
type alias Config msg =
    { value : String
    , mode : Mode
    , linterMessages : List LinterMessage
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
               , Attributes.property "linterMessages" (Encode.list encodeLinterMessage config.linterMessages)
               , Attributes.property "fontSize" (Encode.int config.fontSize)
               , Attributes.property "vimMode" (Encode.bool config.vimMode)
               , Attributes.property "lineWrapping" (Encode.bool config.lineWrapping)
               , Attributes.property "readOnly" (Encode.bool (config.onChange == Nothing))
               , Attributes.property "languageServer" (Encode.bool (config.onSymbol /= Nothing))
               , Attributes.property "jump" (Maybe.withDefault Encode.null (Maybe.map encodeJump config.jump))
               ]
        )
        []


symbolDecoder : Decode.Decoder Symbol
symbolDecoder =
    Decode.succeed Symbol
        |> Pipeline.required "signature" Decode.string
        |> Pipeline.required "link"
            (Decode.nullable
                (Decode.succeed (\label url -> { label = label, url = url })
                    |> Pipeline.required "label" Decode.string
                    |> Pipeline.required "url" Decode.string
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
encodeLinterMessage : LinterMessage -> Encode.Value
encodeLinterMessage linterMessage =
    let
        position { line, column } =
            Encode.object
                [ ( "line", Encode.int (line - 1) )
                , ( "ch", Encode.int (column - 1) )
                ]
    in
    Encode.object
        [ ( "severity", Encode.string "error" )
        , ( "message", Encode.string linterMessage.message )
        , ( "from", position linterMessage.from )
        , ( "to", position linterMessage.to )
        ]
