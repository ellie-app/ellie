module App.Page.NotFound exposing (view)

import App.Route as Route
import Html exposing (Html)
import Html.Attributes as Attributes


view : { title : String, heading : Html msg, actions : List (Html msg), content : Html msg }
view =
    { title = "Not found"
    , heading = Html.h1 [ Attributes.class "truncate text-sm font-semibold text-ctp-text" ] [ Html.text "Not found" ]
    , actions = []
    , content =
        Html.div [ Attributes.class "flex h-full flex-col items-center justify-center gap-y-4 px-6 text-center" ]
            [ Html.p [ Attributes.class "text-base font-semibold text-ctp-mauve" ] [ Html.text "404" ]
            , Html.h2 [ Attributes.class "text-3xl font-semibold tracking-tight text-ctp-text" ] [ Html.text "Page not found" ]
            , Html.p [ Attributes.class "text-sm text-ctp-subtext0" ] [ Html.text "There is nothing at this address." ]
            , Html.a
                [ Route.href Route.Editor
                , Attributes.class "rounded-md bg-ctp-mauve px-3 py-2 text-sm font-semibold text-ctp-base hover:bg-ctp-mauve/85"
                ]
                [ Html.text "Open the editor" ]
            ]
    }
