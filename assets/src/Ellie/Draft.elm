port module Ellie.Draft exposing
    ( Draft
    , decoder
    , defaultPackages
    , revisionDecoder
    , save
    )

{-| The project being edited, kept in localStorage so a reload doesn't lose
it. It remembers which saved revision it started from, if any: the editor
restores a draft only at that revision's address (or at `/new` for a project
that was never saved).
-}

import Ellie.Package as Package exposing (Package)
import Ellie.Source as Source
import Json.Decode as Decode exposing (Decoder)
import Json.Decode.Pipeline as Decode
import Json.Encode as Encode


{-| An empty title is an untitled project. `packages` are the project's direct
dependencies.
-}
type alias Draft =
    { title : String
    , elm : String
    , html : String
    , packages : List Package
    }


port saveDraft : Encode.Value -> Cmd msg


save : Maybe String -> Draft -> Cmd msg
save revision draft =
    saveDraft <|
        Encode.object
            [ ( "revision", Maybe.withDefault Encode.null (Maybe.map Encode.string revision) )
            , ( "title", Encode.string draft.title )
            , ( "elm", Encode.string draft.elm )
            , ( "html", Encode.string draft.html )
            , ( "packages", Encode.list Package.encode draft.packages )
            ]


{-| Drafts saved before projects had names have no title, those saved before
they had packages get the defaults, and some have no `module` line.
-}
decoder : Decoder Draft
decoder =
    Decode.succeed Draft
        |> Decode.optional "title" Decode.string ""
        |> Decode.required "elm" (Decode.map Source.withModule Decode.string)
        |> Decode.required "html" Decode.string
        |> Decode.optional "packages" (Decode.list Package.decoder) defaultPackages


{-| The ID of the revision a draft started from; drafts from before saving
existed have none.
-}
revisionDecoder : Decoder (Maybe String)
revisionDecoder =
    Decode.oneOf [ Decode.field "revision" (Decode.nullable Decode.string), Decode.succeed Nothing ]


{-| What a new project starts with: enough for the default program.
-}
defaultPackages : List Package
defaultPackages =
    [ Package.at "elm/browser" 1 0 2
    , Package.at "elm/core" 1 0 5
    , Package.at "elm/html" 1 0 1
    ]
