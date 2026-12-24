module CalendarStudy exposing (State, advance, at, initial, panel)

import Crown
import Html exposing (Html, button, div, input, span, strong, text)
import Html.Attributes exposing (attribute, class, step, title, type_, value)
import Html.Events exposing (onClick, onInput)


type alias State =
    { minute : Float, cover : Crown.Cover, playing : Bool }


initial : State
initial =
    { minute = -10, cover = Crown.Discs, playing = False }


bounds cover =
    if cover == Crown.Driver then
        ( -180, 420 )

    else
        ( -120, 150 )


advance : Float -> State -> State
advance dt study =
    if not study.playing then
        study

    else
        let
            ( _, last ) =
                bounds study.cover

            minute =
                min last (study.minute + min 0.1 dt * 10)
        in
        { study | minute = minute, playing = minute < last }


{-| A reversible view of a forward stroke, never a change to the user's watch.
-}
at : Float -> State -> Crown.State
at elapsed study =
    let
        start =
            Crown.initial
    in
    { start | epoch = 86400 + 60 * study.minute - elapsed, localDay = 6, localDate = 30, cover = study.cover }


panel : State -> Html (Maybe State)
panel study =
    let
        ( first, last ) =
            bounds study.cover

        face =
            Crown.readout 0 (at 0 study)

        digits =
            String.fromInt >> String.padLeft 2 '0'

        weekday =
            Crown.dayName face.star

        time =
            digits face.hour ++ ":" ++ digits face.minute

        lens cover label =
            let
                ( low, high ) =
                    bounds cover
            in
            button
                [ class
                    (if cover == study.cover then
                        "chosen"

                     else
                        ""
                    )
                , onClick (Just { study | cover = cover, minute = clamp low high study.minute })
                ]
                [ text label ]

        seek minute =
            Just { study | minute = minute, playing = False }

        cue minute label =
            button [ class "outline", onClick (seek minute) ] [ text label ]

        event =
            if face.dayPart > 0 && face.datePart > 0 then
                "Date and day advancing"

            else if face.datePart > 0 then
                "Date finger engaged"

            else if face.dayPart > 0 then
                "Day star advancing"

            else if study.minute < 0 then
                "Before midnight"

            else if study.minute < 120 then
                "Intermediate language"

            else
                "Selected language restored"
    in
    div [ class "keyless turnover" ]
        [ div [ class "segmented" ] [ lens Crown.Dial "Dial", lens Crown.Discs "Discs", lens Crown.Works "Works", lens Crown.Driver "Driver" ]
        , div [ class "spec" ] [ span [] [ text time ], strong [] [ text (weekday ++ "  " ++ digits (1 + modBy 31 face.date)) ] ]
        , input [ type_ "range", Html.Attributes.min (String.fromInt (round first)), Html.Attributes.max (String.fromInt (round last)), step "1", value (String.fromInt (round study.minute)), attribute "aria-label" "Minutes from midnight", attribute "aria-valuetext" time, onInput (String.toFloat >> Maybe.withDefault study.minute >> seek) ] []
        , div [ class "actions adjust" ]
            (if study.cover == Crown.Driver then
                [ cue -150 "21:30", cue 0 "00:00", cue 330 "05:30" ]

             else
                [ cue -60 "23:00", cue 0 "00:00", cue 120 "02:00" ]
            )
        , div [ class "warning" ] [ text event ]
        , div [ class "actions" ]
            [ button
                [ class "outline"
                , title "Play or pause turnover"
                , onClick
                    (Just
                        { study
                            | playing = not study.playing
                            , minute =
                                if study.minute >= last then
                                    first

                                else
                                    study.minute
                        }
                    )
                ]
                [ text
                    (if study.playing then
                        "Pause"

                     else if study.minute >= last then
                        "Replay"

                     else
                        "Play"
                    )
                ]
            , button [ class "outline", title "Leave midnight study", onClick Nothing ] [ text "Return to watch" ]
            ]
        ]
