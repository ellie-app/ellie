module Ellie.Package exposing
    ( Package
    , Version
    , at
    , decoder
    , docsUrl
    , encode
    , isNewer
    , versionDecoder
    , versionToString
    )

{-| An Elm package at one exact version, as an application's elm.json lists
it: `{ name = "elm/html", version = 1.0.1 }`.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Decode.Pipeline as Pipeline
import Json.Encode as Encode


type alias Package =
    { name : String
    , version : Version
    }


type alias Version =
    { major : Int
    , minor : Int
    , patch : Int
    }


{-| `at "elm/core" 1 0 5`
-}
at : String -> Int -> Int -> Int -> Package
at name major minor patch =
    { name = name, version = { major = major, minor = minor, patch = patch } }


versionToString : Version -> String
versionToString { major, minor, patch } =
    String.join "." (List.map String.fromInt [ major, minor, patch ])


{-| `isNewer a b`: `a` is a later release than `b`.
-}
isNewer : Version -> Version -> Bool
isNewer a b =
    compare ( a.major, a.minor, a.patch ) ( b.major, b.minor, b.patch ) == GT


docsUrl : Package -> String
docsUrl package =
    "https://package.elm-lang.org/packages/" ++ package.name ++ "/" ++ versionToString package.version


versionDecoder : Decoder Version
versionDecoder =
    Decode.string
        |> Decode.andThen
            (\string ->
                case List.map String.toInt (String.split "." string) of
                    [ Just major, Just minor, Just patch ] ->
                        Decode.succeed { major = major, minor = minor, patch = patch }

                    _ ->
                        Decode.fail ("not a version: " ++ string)
            )


{-| `{ "name": "elm/html", "version": "1.0.1" }`
-}
decoder : Decoder Package
decoder =
    Decode.succeed Package
        |> Pipeline.required "name" Decode.string
        |> Pipeline.required "version" versionDecoder


encode : Package -> Encode.Value
encode package =
    Encode.object
        [ ( "name", Encode.string package.name )
        , ( "version", Encode.string (versionToString package.version) )
        ]
