module Ellie.Ui.Panel exposing
    ( Config
    , Header(..)
    , StackedConfig
    , headerHeight
    , view
    , viewStacked
    )

{-| Panels that open and close from their header. Closed content stays mounted,
so editors keep their state and programs keep running, but can't be focused.
-}

import Ellie.Ui.Icon as Icon exposing (Icon)
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events
import Json.Encode as Encode


type alias Config msg =
    { header : Header msg
    , isOpen : Bool
    , onToggle : msg
    , content : Html msg
    }


{-| The panel whose `value` is `expanded` is open; the others are closed.
-}
type alias StackedConfig a msg =
    { panels : List { value : a, header : Header msg, content : Html msg }
    , expanded : a
    , onExpand : a -> msg
    }


{-| All of a `Title` toggles the panel, except for its `actions`: buttons
beside the chevron. `Controls` keep their own, and the rest of the header
toggles; `label` names that for screen readers.
-}
type Header msg
    = Title { icon : Icon, label : String, aside : List (Html msg), actions : List (Html msg) }
    | Controls { label : String, controls : Html msg, aside : List (Html msg) }


{-| In CSS pixels. All that's left of a closed panel.
-}
headerHeight : Int
headerHeight =
    40


{-| A panel as tall as its parent, which makes room for it (see SplitPane).
-}
view : Config msg -> Html msg
view config =
    Html.div [ Attributes.class "flex h-full flex-col" ]
        [ viewHeader config, viewContent config ]


{-| Panels on top of each other, one open at a time: that one grows into the
space the others leave.
-}
viewStacked : StackedConfig a msg -> Html msg
viewStacked { panels, expanded, onExpand } =
    let
        viewPanel { value, header, content } =
            let
                config =
                    { header = header
                    , isOpen = value == expanded
                    , onToggle = onExpand value
                    , content = content
                    }
            in
            Html.section
                [ Attributes.classList
                    [ ( "flex min-h-0 shrink-0 basis-10 flex-col transition-[flex-grow] duration-300 ease-in-out", True )
                    , ( "grow", config.isOpen )
                    ]
                ]
                [ viewHeader config, viewContent config ]
    in
    Html.div [ Attributes.class "flex h-full flex-col" ] (List.map viewPanel panels)


viewHeader : Config msg -> Html msg
viewHeader { header, isOpen, onToggle } =
    let
        toggle attributes =
            Html.button
                (Attributes.type_ "button"
                    :: Attributes.attribute "aria-expanded"
                        (if isOpen then
                            "true"

                         else
                            "false"
                        )
                    :: Events.onClick onToggle
                    :: attributes
                )

        chevron =
            Icon.view
                [ Icon.classList
                    [ ( "size-5 shrink-0 text-ctp-overlay1 transition-transform duration-300", True )
                    , ( "rotate-180", isOpen )
                    ]
                ]
                Icon.chevronDown

        -- Above the toggle's ::before.
        viewAction action =
            Html.div [ Attributes.class "relative shrink-0" ] [ action ]
    in
    case header of
        Title { icon, label, aside, actions } ->
            Html.div [ Attributes.class "relative flex h-10 shrink-0 items-center gap-x-2 border-b border-ctp-surface0 bg-ctp-mantle px-3 hover:bg-ctp-surface0/50" ]
                (toggle
                    -- Its ::before covers the whole header.
                    [ Attributes.class "flex min-w-0 flex-1 items-center gap-x-2 text-left before:absolute before:inset-0 focus-visible:outline-none focus-visible:before:outline-2 focus-visible:before:-outline-offset-2 focus-visible:before:outline-ctp-mauve" ]
                    [ Icon.view [ Icon.class "size-4 shrink-0 text-ctp-overlay1" ] icon

                    -- Shares the room with `aside`, but keeps enough for "Main.elm".
                    , Html.span [ Attributes.class "min-w-16 truncate text-sm font-medium text-ctp-subtext1" ] [ Html.text label ]
                    , Html.div [ Attributes.class "ml-auto flex items-center gap-x-2 overflow-hidden" ] aside
                    ]
                    :: List.map viewAction actions
                    ++ [ chevron ]
                )

        Controls { label, controls, aside } ->
            Html.div [ Attributes.class "@container flex h-10 w-full shrink-0 items-center gap-x-2 border-b border-ctp-surface0 bg-ctp-mantle pl-1.5" ]
                [ controls
                , toggle
                    [ Attributes.class "flex h-full shrink-0 grow items-center justify-end gap-x-2 pr-3 focus-visible:outline-2 focus-visible:-outline-offset-2 focus-visible:outline-ctp-mauve"
                    , Attributes.attribute "aria-label" label
                    ]
                    (aside ++ [ chevron ])
                ]


viewContent : Config msg -> Html msg
viewContent { isOpen, content } =
    Html.div
        [ Attributes.class "min-h-0 flex-1 overflow-hidden"
        , Attributes.property "inert" (Encode.bool (not isOpen))
        ]
        [ content ]
