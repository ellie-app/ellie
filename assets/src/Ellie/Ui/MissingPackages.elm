module Ellie.Ui.MissingPackages exposing (Config, view)

import Dict
import Ellie.Compiler as Compiler
import Ellie.Package as Package exposing (Package)
import Ellie.Ui.Button as Button
import Ellie.Ui.Icon as Icon
import Html exposing (Html)
import Html.Attributes as Attributes


{-| `available` are the packages the compiler has; `onAdd` gets all the missing
ones.
-}
type alias Config msg =
    { elm : String
    , packages : List Package
    , available : List Compiler.Available
    , onAdd : List Package -> msg
    }


{-| Goes above compile errors: packages the code imports from that the project
lacks, most likely removed by mistake. Nothing when there are none.
-}
view : Config msg -> Html msg
view config =
    case find config of
        [] ->
            Html.text ""

        missing ->
            Html.div [ Attributes.class "m-4 rounded-md bg-ctp-yellow/10 p-4 outline-1 -outline-offset-1 outline-ctp-yellow/30" ]
                [ Html.div [ Attributes.class "flex gap-x-3" ]
                    [ Icon.view [ Icon.class "size-5 shrink-0 text-ctp-yellow" ] Icon.cube
                    , Html.div [ Attributes.class "min-w-0 text-sm text-ctp-text" ]
                        [ Html.p [ Attributes.class "font-medium" ]
                            [ Html.text "The code imports from packages this project doesn’t have" ]
                        , Html.ul [ Attributes.class "mt-2 space-y-1 text-ctp-subtext1" ]
                            (List.map
                                (\( package, modules ) ->
                                    Html.li []
                                        [ Html.span [ Attributes.class "font-medium text-ctp-text" ] [ Html.text package.name ]
                                        , Html.text (" for " ++ String.join ", " modules)
                                        ]
                                )
                                missing
                            )
                        , Html.div [ Attributes.class "mt-3" ]
                            [ Button.view
                                { style = Button.Primary
                                , label =
                                    case missing of
                                        [ ( package, _ ) ] ->
                                            "Add " ++ package.name ++ " and compile"

                                        _ ->
                                            "Add them and compile"
                                , icon = Nothing
                                , title = Nothing
                                , disabled = False
                                , compact = False
                                , onClick = config.onAdd (List.map Tuple.first missing)
                                }
                            ]
                        ]
                    ]
                ]


{-| Packages the compiler has that the code imports from but the project
doesn't depend on directly, with those modules. Only the packages Ellie ships
are known; for those, a missing package is one click away. That wouldn't get an
Elm 0.18 project (elm-lang/core) any further.
-}
find : Config msg -> List ( Package, List String )
find { elm, packages, available } =
    let
        imports =
            List.filterMap
                (\line ->
                    case String.words line of
                        "import" :: name :: _ ->
                            Just name

                        _ ->
                            Nothing
                )
                (String.lines elm)
    in
    List.filterMap
        (\{ package, modules } ->
            if List.any (\{ name } -> name == package.name || name == "elm-lang/core") packages then
                Nothing

            else
                case List.filter (\name -> List.member name modules) imports of
                    [] ->
                        Nothing

                    used ->
                        Just ( package, used )
        )
        (newest available)


{-| One entry per package, at its newest version, sorted by name.
-}
newest : List Compiler.Available -> List Compiler.Available
newest available =
    List.foldl
        (\entry kept ->
            case Dict.get entry.package.name kept of
                Just other ->
                    if Package.isNewer entry.package.version other.package.version then
                        Dict.insert entry.package.name entry kept

                    else
                        kept

                Nothing ->
                    Dict.insert entry.package.name entry kept
        )
        Dict.empty
        available
        |> Dict.values
