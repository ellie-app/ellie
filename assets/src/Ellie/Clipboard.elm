port module Ellie.Clipboard exposing (copy)

{-| Copying to the clipboard (see Clipboard.js).
-}


port copyToClipboard : String -> Cmd msg


copy : String -> Cmd msg
copy =
    copyToClipboard
