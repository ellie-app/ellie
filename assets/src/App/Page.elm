module App.Page exposing (view)

{-| The application shell: a navbar over a full-height page. `heading` names
the page in the navbar; `title` names it in the browser.
-}

import App.Route as Route
import Browser exposing (Document)
import Ellie.Ui.Icon as Icon
import Ellie.Ui.Logo as Logo
import Html exposing (Html)
import Html.Attributes as Attributes


view : { title : String, heading : Html msg, actions : List (Html msg), content : Html msg } -> Document msg
view { title, heading, actions, content } =
    { title = title ++ " · Ellie"
    , body =
        [ Html.div [ Attributes.class "flex h-full flex-col bg-ctp-base text-ctp-text antialiased" ]
            [ Html.nav [ Attributes.class "flex h-14 shrink-0 items-center gap-x-4 border-b border-ctp-surface0 bg-ctp-mantle px-4" ]
                [ Html.a [ Route.href Route.Editor, Attributes.class "shrink-0 rounded-md focus-visible:outline-2 focus-visible:outline-offset-4 focus-visible:outline-ctp-mauve" ]
                    [ Logo.view "h-6 w-auto" ]
                , Html.div [ Attributes.class "h-6 w-px shrink-0 bg-ctp-surface0", Attributes.attribute "aria-hidden" "true" ] []
                , heading
                , Html.div [ Attributes.class "ml-auto flex items-center gap-x-3" ] (actions ++ [ viewGitHubLink ])
                ]
            , Html.main_ [ Attributes.class "min-h-0 flex-1" ] [ content ]
            ]
        ]
    }


{-| Out of the way: last in the navbar, quieter than the page's own actions,
and only on wide screens.
-}
viewGitHubLink : Html msg
viewGitHubLink =
    Html.a
        [ Attributes.href "https://github.com/ellie-app/ellie"
        , Attributes.target "_blank"
        , Attributes.rel "noopener"
        , Attributes.title "Ellie on GitHub"
        , Attributes.class "rounded-md p-1.5 text-ctp-overlay1 hover:bg-ctp-surface0 hover:text-ctp-text focus-visible:outline-2 focus-visible:outline-ctp-mauve max-lg:hidden"
        ]
        [ Html.span [ Attributes.class "sr-only" ] [ Html.text "Ellie on GitHub" ]
        , Icon.view [ Icon.class "size-5" ] Icon.github
        ]
