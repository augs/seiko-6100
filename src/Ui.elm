module Ui exposing (icon, pressed)

import Html exposing (Attribute, Html, node)
import Html.Attributes exposing (attribute)


icon : String -> Html msg
icon name =
    node "ui-icon" [ attribute "name" name, attribute "aria-hidden" "true" ] []


pressed : Bool -> Attribute msg
pressed on =
    attribute "aria-pressed"
        (if on then
            "true"

         else
            "false"
        )
