module Ellie.Ui.GroupHeading exposing (view)

import Html exposing (Html)
import Html.Attributes as Attributes


{-| Names a group of rows in a dialog or a tab.
-}
view : String -> Html msg
view label =
    Html.h3 [ Attributes.class "text-xs/6 font-semibold tracking-wide text-ctp-overlay1 uppercase" ]
        [ Html.text label ]
