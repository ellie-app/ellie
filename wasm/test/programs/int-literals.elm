module Main exposing (main)

import Html exposing (text)


big : Int
big =
    9007199254740991


classify : Int -> String
classify n =
    case n of
        4294967295 ->
            "u32 max"

        2147483648 ->
            "i32 max + 1"

        0 ->
            "zero"

        _ ->
            "other"


main =
    text (classify (big - 9007194959773696) ++ String.fromInt 0xFFFFFFFFFF)
