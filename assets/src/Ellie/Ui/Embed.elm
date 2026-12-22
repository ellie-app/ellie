module Ellie.Ui.Embed exposing (code, view)

{-| A saved revision in an iframe, for other sites. The preview is what they
show: the same page, height and sandbox as the code to paste.
-}

import Ellie.Revision exposing (Revision)
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Keyed


{-| The iframe to paste on a site; `origin` is Ellie's.
-}
code : String -> Revision -> String
code origin revision =
    "<iframe src=\""
        ++ origin
        ++ path revision
        ++ "\" style=\"width:100%; height:400px; border:0; overflow:hidden;\" sandbox=\""
        ++ sandbox
        ++ "\"></iframe>"


view : Revision -> Html msg
view revision =
    -- Each revision gets a new frame. Sending the old one to another address
    -- would add to the browser's history, and Back would only undo that.
    Html.Keyed.node "div"
        [ Attributes.class "overflow-hidden rounded-md outline-1 outline-ctp-surface1" ]
        [ ( revision.id
          , Html.iframe
                [ Attributes.src (path revision)
                , Attributes.sandbox sandbox
                , Attributes.title "Preview of the embed"
                , Attributes.class "block h-[400px] w-full"
                ]
                []
          )
        ]


path : Revision -> String
path revision =
    "/embed/" ++ revision.id


{-| An embed runs someone's program on another site, so it's kept from things
like navigating that site. What it opens in a new tab ("Edit on Ellie") leaves
the sandbox: inside it, the editor couldn't download a zip.
-}
sandbox : String
sandbox =
    "allow-modals allow-forms allow-popups allow-popups-to-escape-sandbox allow-scripts allow-same-origin"
