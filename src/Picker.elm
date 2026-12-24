module Picker exposing (view)

import Html exposing (Html, button, div, optgroup, option, select, text)
import Html.Attributes exposing (attribute, class, disabled, selected, title, value)
import Html.Events exposing (onClick, onInput)


{-| Choose what the stage shows, or step through the choices in order.
Options in an unnamed group sit at the top level.
-}
view : String -> (String -> msg) -> String -> List ( String, List ( String, String ) ) -> Html msg
view label choose current groups =
    let
        item ( key, name ) =
            option [ value key, selected (key == current) ] [ text name ]

        group ( name, items ) =
            if name == "" then
                List.map item items

            else
                [ optgroup [ attribute "label" name ] (List.map item items) ]

        keys =
            List.concatMap (Tuple.second >> List.map Tuple.first) groups

        after list =
            case list of
                key :: next :: rest ->
                    if key == current then
                        Just next

                    else
                        after (next :: rest)

                _ ->
                    Nothing

        step name glyph target =
            button
                (title name
                    :: attribute "aria-label" name
                    :: (case target of
                            Just key ->
                                [ onClick (choose key) ]

                            Nothing ->
                                [ disabled True ]
                       )
                )
                [ text glyph ]
    in
    div [ class "stepper" ]
        [ step "Previous" "‹" (after (List.reverse keys))
        , select [ class "picker", attribute "aria-label" label, onInput choose ] (List.concatMap group groups)
        , step "Next" "›" (after keys)
        ]
