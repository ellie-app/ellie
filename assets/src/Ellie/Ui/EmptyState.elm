module Ellie.Ui.EmptyState exposing (view)

import Ellie.Ui.Icon as Icon exposing (Icon)
import Html exposing (Html)
import Html.Attributes as Attributes


{-| What a tab says while it has nothing to show. Fills the height it's given,
or what a flex column has left.
-}
view : { icon : Icon, title : String, description : String } -> Html msg
view { icon, title, description } =
    Html.div [ Attributes.class "flex h-full flex-1 flex-col items-center justify-center gap-y-2 px-6 text-center" ]
        [ Icon.view [ Icon.class "size-8 text-ctp-overlay0" ] icon
        , Html.p [ Attributes.class "text-sm font-medium text-ctp-text" ] [ Html.text title ]
        , Html.p [ Attributes.class "max-w-sm text-sm text-ctp-subtext0" ] [ Html.text description ]
        ]
