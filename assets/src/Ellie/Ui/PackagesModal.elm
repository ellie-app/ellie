module Ellie.Ui.PackagesModal exposing (Config, view)

{-| The project's packages, with package.elm-lang.org's to search. Search only
ever offers a package's latest version; a project that already has an older one
keeps it until updated.
-}

import Ellie.Compiler as Compiler
import Ellie.Package as Package exposing (Package)
import Ellie.PackageCatalog as PackageCatalog
import Ellie.Ui.Button as Button
import Ellie.Ui.GroupHeading as GroupHeading
import Ellie.Ui.Icon as Icon
import Ellie.Ui.Modal as Modal
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events


{-| `removed` were removed while the dialog is open, so each can be put back.
`available` are the packages the compiler has. `onAdd` replaces any other
version of the package.
-}
type alias Config msg =
    { query : String
    , installed : List Package
    , removed : List Package
    , available : List Compiler.Available
    , catalog : PackageCatalog.Status
    , onQuery : String -> msg
    , onAdd : Package -> msg
    , onRemove : Package -> msg
    , onRetry : msg
    , onClose : msg
    }


{-| With no query, the project's packages; while typing, the best matches
among the latest releases.
-}
view : Config msg -> Html msg
view config =
    Modal.view
        { onClose = Just config.onClose
        , initialFocusId = Just searchId
        , title = "Packages"
        , body =
            [ Html.div [ Attributes.class "sticky -top-5 z-10 -mx-5 -mt-5 bg-ctp-mantle px-5 pt-5 pb-3" ]
                [ Html.div [ Attributes.class "grid grid-cols-1" ]
                    [ Html.input
                        [ Attributes.id searchId
                        , Attributes.type_ "search"
                        , Attributes.value config.query
                        , Attributes.placeholder "Search package.elm-lang.org"
                        , Attributes.attribute "aria-label" "Search package.elm-lang.org"
                        , Attributes.autocomplete False
                        , Attributes.spellcheck False
                        , Events.onInput config.onQuery
                        , Attributes.class "col-start-1 row-start-1 block w-full rounded-md bg-ctp-base py-2 pr-3 pl-9 text-base text-ctp-text outline-1 -outline-offset-1 outline-ctp-surface1 placeholder:text-ctp-overlay1 focus:outline-2 focus:-outline-offset-2 focus:outline-ctp-mauve sm:text-sm/6"
                        ]
                        []
                    , Icon.view [ Icon.class "pointer-events-none col-start-1 row-start-1 ml-3 size-4 self-center text-ctp-overlay1" ] Icon.magnifyingGlass
                    ]
                ]
            , if String.isEmpty (String.trim config.query) then
                viewProject config

              else
                viewResults config
            ]
        }


searchId : String
searchId =
    "package-search"



-- THE PROJECT'S PACKAGES


{-| With any removed while the dialog is open, then a few suggestions.
-}
viewProject : Config msg -> Html msg
viewProject config =
    let
        rows =
            List.sortBy (Tuple.first >> .name)
                (List.map (\package -> ( package, viewInstalled )) config.installed
                    ++ List.map (\package -> ( package, viewRemoved )) config.removed
                )

        isListed name =
            List.any (\( package, _ ) -> package.name == name) rows

        suggestions =
            case config.catalog of
                PackageCatalog.Loaded catalog ->
                    List.filterMap (\name -> PackageCatalog.find name catalog) suggested
                        |> List.filter (\entry -> not (isListed entry.package.name))

                _ ->
                    []
    in
    Html.div [ Attributes.class "flex flex-col gap-y-6" ]
        [ Html.section []
            [ GroupHeading.view "In this project"
            , Html.ul [ Attributes.class "divide-y divide-ctp-surface0" ]
                (List.map (\( package, viewRow ) -> viewRow config package) rows)
            ]
        , if List.isEmpty suggestions then
            Html.text ""

          else
            Html.section []
                [ GroupHeading.view "Suggested"
                , Html.ul [ Attributes.class "divide-y divide-ctp-surface0" ]
                    (List.map (viewResult config) suggestions)
                ]
        , Html.p [ Attributes.class "text-sm text-ctp-subtext0" ]
            [ Html.text "Search package.elm-lang.org above for anything else. Changes apply when you compile." ]
        ]


{-| Small, broadly useful packages. Big ones (elm-ui, elm-css) are a search
away instead.
-}
suggested : List String
suggested =
    [ "elm/http", "elm/json", "elm/random", "elm/svg", "elm/time" ]


viewInstalled : Config msg -> Package -> Html msg
viewInstalled config package =
    let
        latest =
            case config.catalog of
                PackageCatalog.Loaded catalog ->
                    PackageCatalog.find package.name catalog
                        |> Maybe.map (.package >> .version)
                        |> Maybe.andThen
                            (\version ->
                                if Package.isNewer version package.version then
                                    Just version

                                else
                                    Nothing
                            )

                _ ->
                    Nothing
    in
    Html.li [ Attributes.class "flex items-center gap-x-3 py-3" ]
        [ Html.div [ Attributes.class "min-w-0 flex-1" ]
            [ viewName package
            , Html.p [ Attributes.class "mt-0.5 flex flex-wrap gap-x-2 text-xs text-ctp-subtext0" ]
                (Html.span [ Attributes.class "font-mono" ] [ Html.text (Package.versionToString package.version) ]
                    :: viewAvailability config package
                )
            ]
        , case latest of
            Just version ->
                viewRowButton ("Update to " ++ Package.versionToString version) (config.onAdd { package | version = version })

            Nothing ->
                Html.text ""
        , if package.name == "elm/core" then
            Html.span [ Attributes.class "shrink-0 px-2 text-xs text-ctp-overlay1" ] [ Html.text "Required" ]

          else
            Button.iconOnly { label = "Remove " ++ package.name, icon = Icon.x, onClick = config.onRemove package }
        ]


viewRemoved : Config msg -> Package -> Html msg
viewRemoved config package =
    Html.li [ Attributes.class "flex items-center gap-x-3 py-3" ]
        [ Html.div [ Attributes.class "min-w-0 flex-1 opacity-60" ]
            [ Html.p [ Attributes.class "truncate text-sm font-medium text-ctp-subtext0 line-through" ] [ Html.text package.name ]
            , Html.p [ Attributes.class "mt-0.5 text-xs text-ctp-subtext0" ]
                [ Html.span [ Attributes.class "font-mono" ] [ Html.text (Package.versionToString package.version) ]
                , Html.text " · Removed"
                ]
            ]
        , viewRowButton "Undo" (config.onAdd package)
        ]


viewRowButton : String -> msg -> Html msg
viewRowButton label onClick =
    Html.button
        [ Attributes.type_ "button"
        , Attributes.class "shrink-0 rounded-md px-2 py-1 text-xs font-semibold text-ctp-mauve hover:bg-ctp-surface0 focus-visible:outline-2 focus-visible:outline-ctp-mauve"
        , Events.onClick onClick
        ]
        [ Html.text label ]



-- SEARCH


viewResults : Config msg -> Html msg
viewResults config =
    case config.catalog of
        PackageCatalog.Loaded catalog ->
            case PackageCatalog.search config.query catalog of
                [] ->
                    Html.p [ Attributes.class "py-10 text-center text-sm text-ctp-subtext0" ]
                        [ Html.text ("No packages match “" ++ String.trim config.query ++ "”.") ]

                results ->
                    Html.ul [ Attributes.class "divide-y divide-ctp-surface0" ]
                        (List.map (viewResult config) results)

        PackageCatalog.Failed ->
            Html.div [ Attributes.class "flex flex-col items-center gap-y-3 py-10 text-center text-sm text-ctp-subtext0" ]
                [ Html.p [] [ Html.text "Couldn’t load the package list." ]
                , viewButton { label = "Try again", title = Nothing, onClick = config.onRetry }
                ]

        _ ->
            Html.div [ Attributes.class "flex items-center justify-center gap-x-2 py-10 text-sm text-ctp-subtext0" ]
                [ Icon.view [ Icon.class "size-4 text-ctp-mauve" ] Icon.spinner
                , Html.text "Loading packages…"
                ]


viewResult : Config msg -> PackageCatalog.Entry -> Html msg
viewResult config { package, summary } =
    let
        installed =
            List.filter (\p -> p.name == package.name) config.installed |> List.head
    in
    Html.li [ Attributes.class "flex items-start gap-x-3 py-3" ]
        [ Html.div [ Attributes.class "min-w-0 flex-1" ]
            [ Html.div [ Attributes.class "flex flex-wrap items-baseline gap-x-2" ]
                [ viewName package
                , Html.span [ Attributes.class "font-mono text-xs text-ctp-overlay1" ] [ Html.text (Package.versionToString package.version) ]
                ]
            , Html.p [ Attributes.class "mt-0.5 line-clamp-2 text-sm text-ctp-subtext0" ] [ Html.text summary ]
            , Html.p [ Attributes.class "flex flex-wrap gap-x-2 text-xs" ] (viewAvailability config package)
            ]
        , case installed of
            Just current ->
                if current.version == package.version then
                    Html.span [ Attributes.class "flex shrink-0 items-center gap-x-1 py-1.5 text-sm font-medium text-ctp-green" ]
                        [ Icon.view [ Icon.class "size-4" ] Icon.check, Html.text "Added" ]

                else
                    viewButton
                        { label = "Update"
                        , title = Just ("Replace " ++ Package.versionToString current.version ++ " with " ++ Package.versionToString package.version)
                        , onClick = config.onAdd package
                        }

            Nothing ->
                viewButton { label = "Add", title = Nothing, onClick = config.onAdd package }
        ]


viewButton : { label : String, title : Maybe String, onClick : msg } -> Html msg
viewButton { label, title, onClick } =
    Button.view
        { style = Button.Secondary
        , label = label
        , icon = Nothing
        , title = title
        , disabled = False
        , compact = False
        , onClick = onClick
        }



-- BOTH


{-| `author/` dimmed, the project name prominent; links to its docs.
-}
viewName : Package -> Html msg
viewName package =
    let
        ( author, project ) =
            case String.split "/" package.name of
                [ a, p ] ->
                    ( a ++ "/", p )

                _ ->
                    ( "", package.name )
    in
    Html.a
        [ Attributes.href (Package.docsUrl package)
        , Attributes.target "_blank"
        , Attributes.rel "noopener"
        , Attributes.class "min-w-0 truncate text-sm font-medium text-ctp-text hover:underline focus-visible:outline-2 focus-visible:outline-ctp-mauve"
        ]
        [ Html.span [ Attributes.class "text-ctp-subtext0" ] [ Html.text author ]
        , Html.text project
        ]


{-| Only the packages Ellie ships with compile, until it can download others.
Says nothing until the compiler has said which those are.
-}
viewAvailability : Config msg -> Package -> List (Html msg)
viewAvailability { available } package =
    if List.isEmpty available || List.any (\known -> known.package == package) available then
        []

    else
        [ Html.span [ Attributes.class "text-ctp-yellow" ] [ Html.text "Not downloadable yet" ] ]
