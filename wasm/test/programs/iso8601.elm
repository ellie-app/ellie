module Main exposing (main)

import Html exposing (Html, text)
import Iso8601
import Time


main : Html msg
main =
    text (Iso8601.fromTime (Time.millisToPosix 0))
