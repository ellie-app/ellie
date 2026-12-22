module App.Route exposing (Route(..), fromUrl, href, toString)

import Html exposing (Attribute)
import Html.Attributes as Attributes
import Url exposing (Url)
import Url.Builder as Builder
import Url.Parser as Parser exposing (Parser)


{-| `Editor` is a project that was never saved, at `/`. `/new` is the same page:
the old Ellie had it there. `Revision` is a saved project, at `/<id>`.
-}
type Route
    = Editor
    | Revision String


parser : Parser (Route -> a) a
parser =
    Parser.oneOf
        [ Parser.map Editor Parser.top
        , Parser.map Editor (Parser.s "new")
        , Parser.map Revision Parser.string
        ]


fromUrl : Url -> Maybe Route
fromUrl =
    Parser.parse parser


href : Route -> Attribute msg
href route =
    Attributes.href (toString route)


toString : Route -> String
toString route =
    case route of
        Editor ->
            Builder.absolute [] []

        Revision id ->
            Builder.absolute [ id ] []
