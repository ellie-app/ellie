module Ellie.PackageCatalog exposing
    ( Catalog
    , Entry
    , Status(..)
    , fetch
    , find
    , search
    )

{-| Every package with an Elm 0.19 release, at its latest version, from
package.elm-lang.org's `search.json` (about 2,100 entries). Fetched once on
demand and kept in memory; the HTTP cache handles revisits.
-}

import Dict exposing (Dict)
import Ellie.Package as Package exposing (Package)
import Http
import Json.Decode as Decode exposing (Decoder)
import Json.Decode.Pipeline as Decode


type Catalog
    = Catalog
        { entries : List Indexed
        , byName : Dict String Entry
        }


{-| Where fetching it is at.
-}
type Status
    = NotLoaded
    | Loading
    | Loaded Catalog
    | Failed


type alias Entry =
    { package : Package
    , summary : String
    }


{-| `rank` is the position in search.json, which lists elm/ and
elm-explorations/ first and then roughly by popularity.
-}
type alias Indexed =
    { entry : Entry
    , rank : Int
    , name : String
    , project : String
    , parts : List String
    , summary : String
    }


{-| package.elm-lang.org's search.json, through the backend: the site sends no
CORS headers.
-}
fetch : (Result Http.Error Catalog -> msg) -> Cmd msg
fetch toMsg =
    Http.get
        { url = "/api/packages"
        , expect = Http.expectJson toMsg decoder
        }


{-| A package's latest release, by `author/name`.
-}
find : String -> Catalog -> Maybe Entry
find name (Catalog catalog) =
    Dict.get name catalog.byName


{-| The best 20 matches. Every word of the query has to appear in the name or
summary. A word that is the whole project name ranks first; then one that
starts it or is one of its hyphenated parts (`css` in `elm-css`); then one
inside it; then in `author/name`; then in the summary. Ties keep search.json's
order.
-}
search : String -> Catalog -> List Entry
search query (Catalog catalog) =
    let
        words =
            String.words (String.toLower query)

        score indexed =
            if List.all (\word -> String.contains word indexed.name || String.contains word indexed.summary) words then
                Just ( List.sum (List.map (wordScore indexed) words), indexed.rank, indexed.entry )

            else
                Nothing

        wordScore indexed word =
            if indexed.project == word then
                0

            else if String.startsWith word indexed.project || List.member word indexed.parts then
                1

            else if String.contains word indexed.project then
                2

            else if String.contains word indexed.name then
                3

            else
                4
    in
    if List.isEmpty words then
        []

    else
        List.filterMap score catalog.entries
            |> List.sortBy (\( points, rank, _ ) -> ( points, rank ))
            |> List.take 20
            |> List.map (\( _, _, entry ) -> entry)


decoder : Decoder Catalog
decoder =
    Decode.list
        (Decode.succeed Entry
            |> Decode.custom Package.decoder
            |> Decode.required "summary" Decode.string
        )
        |> Decode.map
            (\entries ->
                Catalog
                    { entries = List.indexedMap index entries
                    , byName = Dict.fromList (List.map (\entry -> ( entry.package.name, entry )) entries)
                    }
            )


index : Int -> Entry -> Indexed
index rank entry =
    let
        name =
            String.toLower entry.package.name

        project =
            Maybe.withDefault name (List.head (List.drop 1 (String.split "/" name)))
    in
    { entry = entry
    , rank = rank
    , name = name
    , project = project
    , parts = String.split "-" project
    , summary = String.toLower entry.summary
    }
