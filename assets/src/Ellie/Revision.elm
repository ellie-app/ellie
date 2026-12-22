module Ellie.Revision exposing
    ( Revision
    , create
    , directPackages
    , get
    )

{-| A saved project, by ID: what the backend's `/api/revisions` stores.
Revisions never change; saving again makes a new one.

The backend keeps the elm.json the compiler built; the editor only needs its
direct packages, since the compiler works the rest out again.

-}

import Ellie.Draft exposing (Draft)
import Ellie.Package as Package exposing (Package)
import Ellie.Source as Source
import Http
import Json.Decode as Decode exposing (Decoder)
import Json.Decode.Pipeline as Pipeline
import Json.Encode as Encode
import Url


type alias Revision =
    { id : String
    , project : Draft
    }


get : String -> (Result Http.Error Revision -> msg) -> Cmd msg
get id toMsg =
    Http.get
        { url = "/api/revisions/" ++ Url.percentEncode id
        , expect = Http.expectJson toMsg decoder
        }


{-| Saves `project` with the elm.json it compiles with, answering with the new
revision's ID.
-}
create : { project : Draft, elmJson : String } -> (Result Http.Error String -> msg) -> Cmd msg
create { project, elmJson } toMsg =
    Http.post
        { url = "/api/revisions"
        , body =
            Http.jsonBody <|
                Encode.object
                    [ ( "title", Encode.string project.title )
                    , ( "elmCode", Encode.string project.elm )
                    , ( "htmlCode", Encode.string project.html )
                    , ( "elmJson", Encode.string elmJson )
                    ]
        , expect = Http.expectJson toMsg (Decode.field "id" Decode.string)
        }


{-| An application elm.json's direct packages, sorted by name.
-}
directPackages : String -> Maybe (List Package)
directPackages elmJson =
    Decode.decodeString directPackagesDecoder elmJson
        |> Result.toMaybe


directPackagesDecoder : Decoder (List Package)
directPackagesDecoder =
    Decode.at [ "dependencies", "direct" ] (Decode.keyValuePairs Package.versionDecoder)
        |> Decode.map (List.map (\( name, version ) -> { name = name, version = version }) >> List.sortBy .name)


decoder : Decoder Revision
decoder =
    Decode.succeed Revision
        |> Pipeline.required "id" Decode.string
        |> Pipeline.custom
            (Decode.succeed Draft
                |> Pipeline.required "title" Decode.string
                |> Pipeline.required "elmCode" (Decode.map Source.withModule Decode.string)
                |> Pipeline.required "htmlCode" Decode.string
                |> Pipeline.required "elmJson"
                    (Decode.string
                        |> Decode.andThen
                            (\elmJson ->
                                case Decode.decodeString directPackagesDecoder elmJson of
                                    Ok packages ->
                                        Decode.succeed packages

                                    Err error ->
                                        Decode.fail (Decode.errorToString error)
                            )
                    )
            )
