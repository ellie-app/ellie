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
import Json.Decode.Pipeline as Pipeline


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
        |> Pipeline.required "path" Decode.string
        |> Pipeline.required "name" Decode.string
        |> Pipeline.required "problems" (Decode.list problemDecoder)


problemDecoder : Decoder Problem
problemDecoder =
    Decode.succeed Problem
        |> Pipeline.required "title" Decode.string
        |> Pipeline.required "region" regionDecoder
        |> Pipeline.required "message" (Decode.list chunkDecoder)


regionDecoder : Decoder Region
regionDecoder =
    Decode.succeed Region
        |> Pipeline.required "start" positionDecoder
        |> Pipeline.required "end" positionDecoder


positionDecoder : Decoder { line : Int, column : Int }
positionDecoder =
    Decode.succeed (\line column -> { line = line, column = column })
        |> Pipeline.required "line" Decode.int
        |> Pipeline.required "column" Decode.int


chunkDecoder : Decoder Chunk
chunkDecoder =
    Decode.oneOf
        [ Decode.map Plain Decode.string
        , Decode.map2 Styled
            (Decode.succeed Style
                |> Pipeline.required "bold" Decode.bool
                |> Pipeline.required "underline" Decode.bool
                |> Pipeline.required "color" (Decode.nullable Decode.string)
            )
            (Decode.field "string" Decode.string)
        ]
