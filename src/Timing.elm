module Timing exposing (measure, panel, scope)

import Dynamics exposing (Peak, State)
import Format exposing (fixed)
import Html exposing (Html, button, div, span, text)
import Html.Attributes as A exposing (class)
import Html.Events exposing (onClick, onInput)
import Lever
import Profile exposing (Profile)
import Svg
import Svg.Attributes as S


type alias Reading =
    { rate : Float, amplitude : Float, error : Float, trace : List Float }



-- Use intervals between successive entries into lift, not frame times. A whole
-- number of tick/tock pairs cancels first-order asymmetry in the rate estimate.


measure : Int -> List Peak -> Maybe Reading
measure frequency history =
    let
        ms =
            3600000 / toFloat frequency

        intervals =
            List.map2 (\later earlier -> earlier.period + later.pickup - earlier.pickup) history (List.drop 1 history)

        count =
            2 * (List.length intervals // 2)

        sampled =
            List.take count intervals

        n =
            toFloat count

        mean =
            List.sum sampled / n

        error =
            List.indexedMap
                (\i t ->
                    if modBy 2 i == 0 then
                        t

                    else
                        -t
                )
                sampled
                |> List.sum

        duration =
            List.take count history |> List.map .lift |> List.sum

        trace =
            List.foldl (\t points -> (Maybe.withDefault 0 (List.head points) + (1 - t) * ms) :: points) [ 0 ] (List.reverse sampled) |> List.reverse
    in
    if count < 4 then
        Nothing

    else
        Just
            { rate = 86400 * (1 / mean - 1)
            , amplitude = 90 * Lever.lift / (pi * sin (pi * duration / (2 * n * mean)))
            , error = abs error * ms / n
            , trace = trace
            }


signed digits x =
    (if x > 0 then
        "+"

     else
        ""
    )
        ++ fixed digits x


scope : Profile -> State -> Html msg
scope p physics =
    let
        report =
            measure p.rate physics.history

        stat name unit fmt =
            div [ class "reading" ] [ span [] [ text name ], Html.strong [] [ text (report |> Maybe.map fmt |> Maybe.withDefault "—") ], text unit ]

        trace =
            report |> Maybe.map .trace |> Maybe.withDefault []

        range =
            max 0.5 (List.map abs trace |> List.maximum |> Maybe.withDefault 0)

        point i delta =
            Svg.circle
                [ S.cx (String.fromInt (614 - (List.length trace - i - 1) * 9))
                , S.cy (String.fromFloat (29 - 25 * delta / range))
                , S.r "1.85"
                , S.fill
                    (if modBy 2 (physics.half + i) == 0 then
                        "#f4c17a"

                     else
                        "#7edcd4"
                    )
                ]
                []
    in
    div [ class "timegraph" ]
        [ div [ class "readings" ]
            [ stat "Rate" "s/d" (\r -> signed 1 r.rate)
            , stat "Amplitude" "°" (\r -> fixed 0 r.amplitude)
            , stat "Beat error" "ms" (\r -> fixed 2 r.error)
            ]
        , div [ class "plot" ] [ Svg.svg [ S.class "timeplot", S.viewBox "0 0 628 58", S.preserveAspectRatio "none" ] (List.indexedMap point trace) ]
        , div [ class "scope-foot" ]
            [ text
                (if physics.stalled then
                    "Stopped"

                 else if report == Nothing then
                    "Collecting lift crossings…"

                 else
                    "Timing residual · ±" ++ fixed 2 range ++ " ms"
                )
            , text (String.fromInt p.rate ++ " vph   /   53° lift")
            ]
        ]



-- A single serviced movement, not a factory acceptance range.


readings =
    [ ( "Dial up", ( 6, 242, 0 ) ), ( "Dial down", ( 2, 253, 0 ) ), ( "Crown right", ( -5, 220, 0 ) ), ( "Crown up", ( 4, 220, 0 ) ), ( "Crown left", ( 9, 219, 0.3 ) ), ( "Crown down", ( -4, 206, 0.3 ) ) ]


panel : State -> (Float -> Float -> msg) -> Html msg
panel physics adjust =
    let
        neutral =
            physics.rest * 180 / pi

        control label value units minimum maximum step change =
            div [ class "trim" ]
                [ div [ class "caption" ] [ text label, span [] [ text (signed 1 value ++ units) ] ]
                , Html.input [ A.type_ "range", A.min minimum, A.max maximum, A.step step, A.value (String.fromFloat value), A.attribute "aria-label" label, onInput (String.toFloat >> Maybe.withDefault value >> change) ] []
                ]

        row ( name, ( rate, amp, err ) ) =
            Html.tr [] (List.map (\v -> Html.td [] [ text v ]) [ name, signed 0 rate, String.fromInt amp ++ "°", fixed 1 err ])
    in
    div [ class "rate-controls" ]
        [ control "RATE TRIM" physics.trim " s/d" "-90" "90" "1" (\x -> adjust x neutral)
        , control "BEAT OFFSET" neutral "°" "-2" "2" "0.05" (adjust physics.trim)
        , button [ class "outline", onClick (adjust 0 0) ] [ text "Reset regulator" ]
        , div [ class "sample-data" ]
            [ div [ class "caption" ] [ text "REFERENCE · 7009A" ]
            , Html.table [] [ Html.thead [] [ Html.tr [] (List.map (\v -> Html.th [] [ text v ]) [ "Position", "s/d", "Arc", "ms" ]) ], Html.tbody [] (List.map row readings) ]
            , div [ class "desc" ] [ text "One serviced specimen, not tolerances. The trace measures the model independently. ", Html.a [ A.href "https://17jewels.info/movements/s/seiko/seiko-7009a/", A.target "_blank", A.rel "noopener" ] [ text "17jewels.info ↗" ] ]
            ]
        ]
