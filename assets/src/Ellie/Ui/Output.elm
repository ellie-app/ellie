module Ellie.Ui.Output exposing (Config, Log, view)

{-| The running program, in a sandboxed iframe (see Output.js). Programs
compiled with `--debug` report `onCanDebug` once they start, unless they're
static HTML; from then on `showDebugger` swaps the program for the Elm
debugger.
-}

import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events
import Json.Decode as Decode
import Json.Decode.Pipeline as Pipeline
import Json.Encode as Encode


{-| A `Debug.log` call from the running program.
-}
type alias Log =
    { label : String
    , body : String
    }


type alias Config msg =
    { html : String
    , elmSource : Maybe String
    , showDebugger : Bool
    , onLog : Log -> msg
    , onRuntimeException : String -> msg
    , onCanDebug : msg
    }


view : Config msg -> Html msg
view config =
    Html.node "ellie-output"
        [ Attributes.class "block h-full w-full bg-white"
        , Attributes.property "html" (Encode.string config.html)
        , Attributes.property "elmSource" (Maybe.withDefault Encode.null (Maybe.map Encode.string config.elmSource))
        , Attributes.property "showDebugger" (Encode.bool config.showDebugger)
        , Events.on "canDebug" (Decode.succeed config.onCanDebug)
        , Events.on "log"
            (Decode.field "detail"
                (Decode.succeed Log
                    |> Pipeline.required "label" Decode.string
                    |> Pipeline.required "body" Decode.string
                )
                |> Decode.map config.onLog
            )
        , Events.on "runtimeException" (Decode.map config.onRuntimeException (Decode.field "detail" Decode.string))
        ]
        []
