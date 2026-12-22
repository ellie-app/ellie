module Ellie.Report exposing
    ( Chunk(..)
    , Problem
    , Region
    , Report(..)
    , Style
    , count
    , decoder
    , problems
    )

{-| The JSON that `elm make --report=json` writes to stderr.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Decode.Pipeline as Decode


type Report
    = CompileErrors (List BadModule)
    | GeneralError { title : String, message : List Chunk }


type alias BadModule =
    { path : String
    , name : String
    , problems : List Problem
    }


type alias Problem =
    { title : String
    , region : Region
    , message : List Chunk
    }


{-| 1-based, as elm reports them.
-}
type alias Region =
    { start : { line : Int, column : Int }
    , end : { line : Int, column : Int }
    }


type Chunk
    = Plain String
    | Styled Style String


type alias Style =
    { bold : Bool
    , underline : Bool
    , color : Maybe String
    }


{-| How many problems to report: a general error (a bad elm.json, say) is one.
-}
count : Report -> Int
count report =
    case report of
        CompileErrors modules ->
            List.sum (List.map (List.length << .problems) modules)

        GeneralError _ ->
            1


problems : Report -> List Problem
problems report =
    case report of
        CompileErrors modules ->
            List.concatMap .problems modules

        GeneralError _ ->
            []



-- DECODERS


decoder : Decoder Report
decoder =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\tipe ->
                case tipe of
                    "compile-errors" ->
                        Decode.map CompileErrors (Decode.field "errors" (Decode.list badModuleDecoder))

                    "error" ->
                        Decode.map2 (\title message -> GeneralError { title = title, message = message })
                            (Decode.field "title" Decode.string)
                            (Decode.field "message" (Decode.list chunkDecoder))

                    _ ->
                        Decode.fail ("Unknown report type: " ++ tipe)
            )


badModuleDecoder : Decoder BadModule
badModuleDecoder =
    Decode.succeed BadModule
        |> Decode.required "path" Decode.string
        |> Decode.required "name" Decode.string
        |> Decode.required "problems" (Decode.list problemDecoder)


problemDecoder : Decoder Problem
problemDecoder =
    Decode.succeed Problem
        |> Decode.required "title" Decode.string
        |> Decode.required "region" regionDecoder
        |> Decode.required "message" (Decode.list chunkDecoder)


regionDecoder : Decoder Region
regionDecoder =
    Decode.succeed Region
        |> Decode.required "start" positionDecoder
        |> Decode.required "end" positionDecoder


positionDecoder : Decoder { line : Int, column : Int }
positionDecoder =
    Decode.succeed (\line column -> { line = line, column = column })
        |> Decode.required "line" Decode.int
        |> Decode.required "column" Decode.int


chunkDecoder : Decoder Chunk
chunkDecoder =
    Decode.oneOf
        [ Decode.map Plain Decode.string
        , Decode.map2 Styled
            (Decode.succeed Style
                |> Decode.required "bold" Decode.bool
                |> Decode.required "underline" Decode.bool
                |> Decode.required "color" (Decode.nullable Decode.string)
            )
            (Decode.field "string" Decode.string)
        ]
