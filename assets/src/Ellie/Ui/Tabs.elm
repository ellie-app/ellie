module Ellie.Ui.Tabs exposing (Config, Tab, view)

import Ellie.Ui.Icon as Icon exposing (Icon)
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events


{-| A tab with a `count` shows it, even when it's 0.
-}
type alias Tab a =
    { value : a
    , icon : Icon
    , label : String
    , count : Maybe Int
    }


type alias Config a msg =
    { tabs : List (Tab a)
    , selected : a
    , onSelect : a -> msg
    }


{-| No tab ever changes width, whatever it counts, so they stay put.

Goes in a `@container`: a narrow one has no room for the icons, and scrolls
the tabs if they still don't fit.

-}
view : Config a msg -> Html msg
view config =
    Html.div
        [ Attributes.attribute "role" "tablist"

        -- The padding keeps focus outlines from being cut off.
        , Attributes.class "-m-0.5 flex min-w-0 items-center gap-x-1 overflow-x-auto p-0.5 [scrollbar-width:none]"
        ]
        (List.map (viewTab config) config.tabs)


viewTab : Config a msg -> Tab a -> Html msg
viewTab { selected, onSelect } { value, icon, label, count } =
    Html.button
        [ Attributes.type_ "button"
        , Attributes.attribute "role" "tab"
        , Attributes.attribute "aria-selected"
            (if selected == value then
                "true"

             else
                "false"
            )
        , Attributes.class "relative flex shrink-0 items-center gap-x-1.5 rounded-md px-1.5 py-1 text-sm font-medium text-ctp-subtext0 hover:text-ctp-text focus-visible:outline-2 focus-visible:outline-ctp-mauve aria-selected:bg-ctp-surface0 aria-selected:text-ctp-text @md:px-2"
        , Events.onClick (onSelect value)
        ]
        (Icon.view [ Icon.class "hidden size-4 shrink-0 @md:block" ] icon
            :: Html.text label
            :: Maybe.withDefault [] (Maybe.map viewCount count)
        )


{-| Wide enough for "99+" from the start. A narrow container only has room for
a dot. Counts that start over soften that with a transition.
-}
viewCount : Int -> List (Html msg)
viewCount count =
    [ Html.span
        [ Attributes.classList
            [ ( "rounded-full text-center text-xs/5 font-medium transition-colors @max-md:sr-only @md:w-8", True )
            , ( "text-ctp-overlay1", count == 0 )
            , ( "bg-ctp-surface1 text-ctp-subtext1", count > 0 )
            ]
        ]
        [ Html.text
            (if count > 99 then
                "99+"

             else
                String.fromInt count
            )
        ]
    , Html.span
        [ Attributes.classList
            [ ( "absolute top-1 right-0.5 size-1.5 rounded-full bg-ctp-mauve transition-opacity @md:hidden", True )
            , ( "opacity-0", count == 0 )
            ]
        ]
        []
    ]
