port module Ellie.Formatter exposing
    ( Outcome(..)
    , format
    , onOutcome
    )

{-| elm-format 0.8.8 running in a Web Worker (see Formatter.js). Each outcome
carries the source it formatted, so a result for text that has changed since
can be dropped.
-}

import Json.Decode as Decode exposing (Decoder)


port format : String -> Cmd msg


port formatted : (Decode.Value -> msg) -> Sub msg


type Outcome
    = Formatted { source : String, result : String }
    | Failed { source : String, message : String }


onOutcome : (Outcome -> msg) -> Sub msg
onOutcome toMsg =
    formatted
        (\value ->
            toMsg <|
                case Decode.decodeValue decoder value of
                    Ok outcome ->
                        outcome

                    Err error ->
                        Failed
                            { source = Result.withDefault "" (Decode.decodeValue (Decode.field "source" Decode.string) value)
                            , message = Decode.errorToString error
                            }
        )


decoder : Decoder Outcome
decoder =
    Decode.field "tag" Decode.string
        |> Decode.andThen
            (\tag ->
                case tag of
                    "Formatted" ->
                        Decode.map2 (\source result -> Formatted { source = source, result = result })
                            (Decode.field "source" Decode.string)
                            (Decode.field "result" Decode.string)

                    "Failed" ->
                        Decode.map2 (\source message -> Failed { source = source, message = message })
                            (Decode.field "source" Decode.string)
                            (Decode.field "message" Decode.string)

                    _ ->
                        Decode.fail ("Unknown formatter outcome: " ++ tag)
            )
