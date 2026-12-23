port module Ellie.Compiler exposing
    ( Available
    , Outcome(..)
    , compile
    , onOutcome
    )

{-| Elm 0.19.3 running in a Web Worker (see Compiler.js). Every compile uses
`--debug`, like Ellie always has. The project's elm.json is built from its
direct `packages` and what they depend on. Those keep the versions they have in
`elmJson`, the project's last one, unless they no longer fit.
-}

import Ellie.Package as Package exposing (Package)
import Ellie.Report as Report exposing (Report)
import Ellie.Source as Source
import Json.Decode as Decode exposing (Decoder)
import Json.Decode.Pipeline as Decode
import Json.Encode as Encode


port compileProject : Encode.Value -> Cmd msg


compile : { elm : String, packages : List Package, elmJson : Maybe String } -> Cmd msg
compile { elm, packages, elmJson } =
    compileProject <|
        Encode.object
            [ ( "elm", Encode.string elm )
            , ( "path", Encode.string (Source.path elm) )
            , ( "packages", Encode.list Package.encode packages )
            , ( "elmJson", Maybe.withDefault Encode.null (Maybe.map Encode.string elmJson) )
            ]


port compiled : (Decode.Value -> msg) -> Sub msg


{-| A package the compiler has without downloading anything, and the modules
it exposes.
-}
type alias Available =
    { package : Package
    , modules : List String
    }


{-| `Ready` comes once, with the packages the compiler has without downloading
anything. A compile that has to wait for others says so with `Downloading`.
`Project` comes before its result, with the elm.json it uses, unless there are
no versions of the project's packages to compile it with. They are the ones it
asks for, or later ones where those can't be had or don't work together.
-}
type Outcome
    = Ready (List Available)
    | Downloading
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
                                        |> Decode.custom Package.decoder
                                        |> Decode.required "modules" (Decode.list Decode.string)
                                    )
                                )
                            )

                    "Downloading" ->
                        Decode.succeed Downloading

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
