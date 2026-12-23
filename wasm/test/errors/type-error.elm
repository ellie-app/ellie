module Main exposing (main)

import Html exposing (text)


add : Int -> Int -> Int
add a b =
    a + b


main =
    text (add 1 "two")
