port module Ellie.Compiler exposing
    ( Available
    , Outcome(..)
    , compile
    , onOutcome
    )

{-| Elm 0.19.3 running in a Web Worker (see Compiler.js). Every compile uses
`--debug`, like Ellie always has. The project's elm.json is built from its
direct `packages` and what they depend on.
-}

import Ellie.Package as Package exposing (Package)
import Ellie.Report as Report exposing (Report)
import Ellie.Source as Source
import Json.Decode as Decode exposing (Decoder)
import Json.Decode.Pipeline as Pipeline
import Json.Encode as Encode


port compileProject : Encode.Value -> Cmd msg


compile : { elm : String, packages : List Package } -> Cmd msg
compile { elm, packages } =
    compileProject <|
        Encode.object
            [ ( "elm", Encode.string elm )
            , ( "path", Encode.string (Source.path elm) )
            , ( "packages", Encode.list Package.encode packages )
            ]


port compiled : (Decode.Value -> msg) -> Sub msg


{-| A package the compiler has without downloading anything, and the modules
it exposes.
-}
type alias Available =
    { package : Package
    , modules : List String
    }


{-| `Ready` comes once, when the compiler has loaded, with the packages it has
without downloading anything. `Project` comes before a compile's result, with
the elm.json it uses, unless the project needs packages the compiler doesn't
have. A package version older than the compiler's becomes the compiler's there.
-}
type Outcome
    = Ready (List Available)
    | Project String
    | Compiled { js : String, ms : Float }
    | Failed Report
    | Crashed String


onOutcome : (Outcome -> msg) -> Sub msg
onOutcome toMsg =
    compiled
        (\value ->
            toMsg <|
                case Decode.decodeValue decoder value of
                    Ok outcome ->
                        outcome

                    Err error ->
                        Crashed (Decode.errorToString error)
        )


decoder : Decoder Outcome
decoder =
    Decode.field "tag" Decode.string
        |> Decode.andThen
            (\tag ->
                case tag of
                    "Ready" ->
                        Decode.map Ready
                            (Decode.field "packages"
                                (Decode.list
                                    (Decode.succeed Available
                                        |> Pipeline.custom Package.decoder
                                        |> Pipeline.required "modules" (Decode.list Decode.string)
                                    )
                                )
                            )

                    "Project" ->
                        Decode.map Project (Decode.field "elmJson" Decode.string)

                    "Compiled" ->
                        Decode.map2 (\js ms -> Compiled { js = js, ms = ms })
                            (Decode.field "js" Decode.string)
                            (Decode.field "ms" Decode.float)

                    "Failed" ->
                        Decode.map Failed (Decode.field "report" Report.decoder)

                    "Crashed" ->
                        Decode.map Crashed (Decode.field "message" Decode.string)

                    _ ->
                        Decode.fail ("Unknown compiler outcome: " ++ tag)
            )
