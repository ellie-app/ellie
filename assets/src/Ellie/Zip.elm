port module Ellie.Zip exposing (download)

{-| The project as a zip of files that build outside Ellie: elm.json, the
program in src and index.html (see Zip.js).
-}

import Ellie.Draft exposing (Draft)
import Ellie.Source as Source
import Json.Encode as Encode


port downloadZip : Encode.Value -> Cmd msg


{-| The zip is named after the project. `elmJson` is the one it compiles with.
-}
download : { project : Draft, elmJson : String } -> Cmd msg
download { project, elmJson } =
    downloadZip <|
        Encode.object
            [ ( "name"
              , Encode.string <|
                    case String.trim project.title of
                        "" ->
                            "ellie"

                        title ->
                            title
              )
            , ( "elmJson", Encode.string elmJson )
            , ( "elm", Encode.string project.elm )
            , ( "path", Encode.string (Source.path project.elm) )
            , ( "html", Encode.string project.html )
            ]
