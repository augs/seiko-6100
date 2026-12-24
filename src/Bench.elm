module Bench exposing (Msg(..), State, advance, camera, initial, next, overlay, panel, pick, pluck, scrubber, stage, update, world)

import CadScene
import Contact
import Dynamics
import EscapementSubsystem as Caliber
import Geometry exposing (segment, vec)
import Html exposing (Html, button, div, span, text)
import Html.Attributes as A exposing (class, style, title)
import Html.Events exposing (onClick, onInput)
import Json.Encode as E
import Lever exposing (Phase(..))
import Profile exposing (Profile)
import Shaders
import Svg
import Svg.Attributes as S
import Timing as Meter
import Viewport exposing (XY)


type Focus
    = Whole
    | Spring
    | Roller
    | Stones


type alias State =
    { physics : Dynamics.State, expanded : Bool, focus : Focus, labels : Bool, grab : Maybe Grab, measuring : Bool }


type alias Grab =
    { id : Int, origin : XY, angle : Float, before : Dynamics.State, resume : Bool, moved : Bool }


type Msg
    = FocusOn Focus
    | Jump Float
    | Scrub String
    | Amplitude String
    | Timing Bool
    | Measure
    | AdjustRate Float Float
    | Labels
    | Drive
    | Loss String
    | Nudge


world : E.Value
world =
    CadScene.bench Shaders.programs


initial : Dynamics.State -> State
initial physics =
    State physics True Whole True Nothing False


sample s =
    Dynamics.sample s.physics


swingSize s =
    max (degrees 31) (Dynamics.amplitude s.physics)


advance rate dt s =
    { s
        | physics =
            if s.expanded then
                Dynamics.advanceStudy rate dt s.physics

            else
                Dynamics.advance rate dt s.physics
    }



-- Invert the study time mapping so switching clocks never jolts the wheel.


convert arc toStudy t =
    if not toStudy then
        Lever.studyTime arc t

    else
        let
            n =
                toFloat (floor t)

            f =
                t - n

            edge =
                acos (Lever.lift / (2 * arc)) / pi
        in
        n
            + (if f < edge then
                f * 0.17 / edge

               else if f > 1 - edge then
                1 - (1 - f) * 0.17 / edge

               else
                0.17 + (f - edge) * 0.66 / (1 - 2 * edge)
              )


phaseTimes =
    [ ( Free, "Free arc", 0.09 ), ( Unlock, "Unlock", 0.215 ), ( Impulse, "Impulse", 0.52 ), ( Drop, "Drop", 0.811 ), ( Locked, "Lock", 0.91 ) ]


phaseName phase =
    case phase of
        Free ->
            "Free arc"

        Unlock ->
            "Unlock"

        Impulse ->
            "Impulse"

        Drop ->
            "Drop"

        Locked ->
            "Lock"


position s =
    convert (swingSize s) True (Dynamics.number s.physics)


stepTo phase s =
    let
        n =
            toFloat (floor (position s))
    in
    { s | physics = Dynamics.move (convert (swingSize s) False (n + phase)) s.physics }


next s =
    let
        t =
            position s

        f =
            t - toFloat (floor t)

        nextTime =
            List.map (\( _, _, v ) -> v) phaseTimes |> List.filter (\v -> v > f + 0.0001) |> List.head |> Maybe.withDefault 1.09
    in
    stepTo nextTime s


update event state =
    case event of
        Labels ->
            { state | labels = not state.labels }

        FocusOn focus ->
            { state | focus = focus }

        Jump t ->
            stepTo t state

        Scrub raw ->
            let
                t =
                    Maybe.withDefault 0 (String.toFloat raw) / 1000

                n =
                    2 * toFloat (floor (Dynamics.number state.physics / 2))

                time =
                    if state.expanded then
                        convert (swingSize state) False (n + t)

                    else
                        n + t
            in
            { state | physics = Dynamics.move time state.physics }

        Amplitude raw ->
            { state | physics = Dynamics.setAmplitude (degrees (Maybe.withDefault 250 (String.toFloat raw))) state.physics }

        Timing expanded ->
            { state | expanded = expanded, measuring = False }

        Measure ->
            { state | expanded = False, measuring = True }

        AdjustRate trim offset ->
            { state | physics = Dynamics.regulate trim offset state.physics }

        Drive ->
            { state | physics = Dynamics.tuning (not state.physics.drive) state.physics.drag state.physics }

        Loss raw ->
            { state | physics = Dynamics.tuning state.physics.drive (Maybe.withDefault 1 (String.toFloat raw)) state.physics }

        Nudge ->
            { state | physics = Dynamics.nudge state.physics }


pick name =
    FocusOn
        (case name of
            "roller" ->
                Roller

            "fork" ->
                Stones

            "escape" ->
                Stones

            "rim" ->
                Spring

            "spring" ->
                Spring

            _ ->
                Whole
        )


camera state v =
    let
        theta =
            case state.focus of
                Whole ->
                    pi

                Spring ->
                    -0.24

                Roller ->
                    pi + 0.43

                Stones ->
                    pi - 0.21
    in
    { v | x = theta, y = 0, zoom = 1, pan = XY 0 0, aim = Nothing, spread = 0 }


layout v state =
    let
        ( cx, cy, diameter ) =
            case state.focus of
                Whole ->
                    ( 1, 0, 6.42 )

                Spring ->
                    ( 0, 0, 6.42 )

                Roller ->
                    ( 0.45, 0, 1.48 )

                Stones ->
                    ( 2.43, 0, 3.7 )

        width =
            if state.focus == Whole then
                8.79

            else
                diameter * 1.14

        chartHeight =
            if state.measuring then
                151

            else
                0

        unit =
            v.zoom
                * max 8
                    (min
                        ((v.width
                            - (if v.width < 600 then
                                20

                               else
                                92
                              )
                         )
                            / width
                        )
                        ((v.height
                            - chartHeight
                            - min (v.height * 0.5)
                                (if v.width < 600 then
                                    164

                                 else
                                    212
                                )
                         )
                            / diameter
                        )
                    )

        centerX =
            v.width / 2 + v.pan.x

        centerY =
            (v.height - chartHeight) / 2 - v.pan.y - 19

        f =
            Lever.axis

        ( bx, by ) =
            Lever.balance

        x0 =
            bx + cx * cos f - cy * sin f

        y0 =
            by + cx * sin f + cy * cos f

        depth =
            if state.focus == Spring then
                1.25

            else
                1.04

        turn x y z =
            let
                x1 =
                    x * cos f + y * sin f

                y1 =
                    y * cos f - x * sin f

                y2 =
                    y1 * cos v.x - z * sin v.x

                z2 =
                    y1 * sin v.x + z * cos v.x
            in
            ( x1 * cos v.y + z2 * sin v.y, y2, z2 * cos v.y - x1 * sin v.y )

        ( ox, oy, oz ) =
            turn x0 y0 depth

        project x y z =
            let
                ( a, b, _ ) =
                    turn ((x - cx) * cos f - y * sin f) ((x - cx) * sin f + y * cos f) (z - depth)
            in
            XY (centerX + a * unit) (centerY - b * unit)
    in
    { unit = unit, project = project, position = vec [ (centerX - v.width / 2) / unit - ox, (v.height / 2 - centerY) / unit - oy, -oz ] }



-- Invert the projected balance plane, including the underside view.


pluck : Viewport.Msg -> Viewport.State -> Bool -> State -> Maybe ( State, Bool )
pluck event v playing state =
    let
        project =
            (layout v state).project

        center =
            project 0 0 1.9

        bearing origin pos =
            let
                dx =
                    pos.x - origin.x

                dy =
                    pos.y - origin.y

                xAxis =
                    project 1 0 1.9

                yAxis =
                    project 0 1 1.9

                orientation =
                    if cos v.x * cos v.y > 0 then
                        -1

                    else
                        1
            in
            atan2 (orientation * ((xAxis.x - center.x) * dy - (xAxis.y - center.y) * dx)) (orientation * ((yAxis.y - center.y) * dx - (yAxis.x - center.x) * dy))

        cancel grab =
            Just ( { state | grab = Nothing, physics = grab.before }, grab.resume )
    in
    case ( event, state.grab ) of
        ( Viewport.Down hit, Nothing ) ->
            if not state.expanded && hit.layer == "rim" && not hit.shift && hit.button == 0 && abs (cos v.x * cos v.y) > 0.1 then
                let
                    origin =
                        XY (center.x + hit.left) (center.y + hit.top)

                    grab =
                        Grab hit.contact.id origin (bearing origin hit.contact.pos) state.physics playing False
                in
                Just ( { state | grab = Just grab }, False )

            else
                Nothing

        ( Viewport.Move contact, Just grab ) ->
            if contact.id /= grab.id then
                Nothing

            else
                let
                    theta =
                        bearing grab.origin contact.pos

                    delta =
                        atan2 (sin (theta - grab.angle)) (cos (theta - grab.angle))
                in
                if not grab.moved && abs delta < 0.012 then
                    Just ( state, False )

                else
                    Just ( { state | grab = Just { grab | angle = theta, moved = True }, physics = Dynamics.displace delta state.physics }, False )

        ( Viewport.Up contact, Just grab ) ->
            if contact.id /= grab.id then
                Nothing

            else if grab.moved then
                Just ( { state | grab = Nothing }, not state.physics.stalled )

            else
                cancel grab

        ( Viewport.Cancel _, Just grab ) ->
            cancel grab

        _ ->
            Nothing


stage v state =
    let
        l =
            layout v state

        current =
            sample state

        pose =
            E.object [ ( "cad", CadScene.escapement current ) ]

        hidden =
            case state.focus of
                Spring ->
                    [ "escape", "fork" ]

                Stones ->
                    [ "rim", "spring" ]

                Roller ->
                    [ "rim", "spring", "escape" ]

                Whole ->
                    []

        frame =
            E.object
                [ ( "pose", pose )
                , ( "position", l.position )
                , ( "rotation", vec [ v.x, v.y, -Lever.axis ] )
                , ( "width", E.float (v.width / l.unit) )
                , ( "height", E.float (v.height / l.unit) )
                , ( "hidden", E.list E.string hidden )
                , ( "spacing", E.float 0 )
                ]
    in
    Viewport.render world frame


caption s =
    let
        a =
            sample s

        name =
            if a.side < 0 then
                "Entry"

            else
                "Exit"
    in
    case a.phase of
        Free ->
            name ++ " pallet holds the train while the balance returns."

        Unlock ->
            "The roller jewel turns the fork. The locked tooth recoils slightly."

        Impulse ->
            if (Contact.contact a.side a.stroke).onClub then
                "The ruby corner now slides along the inclined club face. The fork drives the roller."

            else
                "The leading tooth corner slides across the pallet stone, driving the fork."

        Drop ->
            "The tooth clears the stone. The wheel runs free until the opposite pallet catches it."

        Locked ->
            "The next tooth is locked. The jewel leaves the fork and the balance swings free."


labelDegrees angle =
    String.fromFloat (toFloat (round (angle * 1800 / pi)) / 10) ++ "°"


live : Profile -> Dynamics.State -> Html Msg
live profile physics =
    let
        nano =
            Dynamics.scaleNano profile

        decimal value =
            String.fromFloat (toFloat (round (value * 10)) / 10)

        history =
            List.map .arc physics.history

        y angle =
            String.fromFloat (68 - 64 * angle / degrees 300)

        x i =
            String.fromFloat (234 - toFloat i * 3.6)

        path =
            String.join " " (List.indexedMap (\i a -> x i ++ "," ++ y a) (Dynamics.amplitude physics :: history))

        power =
            case List.head physics.history of
                Just peak ->
                    decimal (nano * peak.work) ++ " / " ++ decimal (nano * peak.lost) ++ " nJ"

                Nothing ->
                    "—"

        stat label reading =
            div [ class "spec" ] [ text label, Html.strong [] [ text reading ] ]
    in
    div [ class "dynamics" ]
        [ div [ class "drive-row" ]
            [ button
                [ class
                    (if physics.drive then
                        "cut"

                     else
                        "restore"
                    )
                , onClick Drive
                ]
                [ text
                    (if physics.drive then
                        "Cut impulse"

                     else
                        "Restore impulse"
                    )
                ]
            , button [ class "tap", onClick Nudge, title "Restart at 160°" ] [ text "Nudge" ]
            ]
        , div [ class "caption" ] [ text "FRICTION", span [] [ text (decimal physics.drag ++ "×") ] ]
        , Html.input [ A.type_ "range", A.min "0.8", A.max "6", A.step "0.1", A.value (String.fromFloat physics.drag), A.attribute "aria-label" "Friction multiplier", onInput Loss ] []
        , div [ class "caption" ] [ text "SWING HISTORY", span [] [ text "64 beats" ] ]
        , Svg.svg [ S.class "energy-chart", S.viewBox "0 0 240 72", S.preserveAspectRatio "none" ]
            [ Svg.path [ S.d "M0 15H240 M0 41H240 M0 67H240", S.stroke "#363c44", S.strokeWidth "1", S.strokeDasharray "3 4" ] []
            , Svg.polygon [ S.points ("234,72 " ++ path ++ " " ++ x (List.length history) ++ ",72"), S.fill "#eeb96917" ] []
            , Svg.polyline [ S.points path, S.stroke "#edbf72", S.strokeWidth "1.8", S.fill "none" ] []
            , Svg.circle [ S.cx "234", S.cy (y (Dynamics.amplitude physics)), S.r "3.4", S.fill "#edbf72" ] []
            ]
        , stat "Stored energy" (decimal (nano * Dynamics.totalEnergy physics) ++ " nJ")
        , stat "In / lost¹" power
        , span [ class "energy-note" ]
            [ text
                (if physics.stalled then
                    "Stopped at the bank. Nudge to restart."

                 else
                    "¹ Last full beat · estimated rim inertia"
                )
            ]
        ]


panel : Profile -> State -> Html Msg
panel profile s =
    let
        current =
            sample s

        buttonFor ( focus, name ) =
            button
                [ class
                    ("lens-preset"
                        ++ (if s.focus == focus then
                                " chosen"

                            else
                                ""
                           )
                    )
                , onClick (FocusOn focus)
                ]
                [ text name ]

        clock expanded label =
            button
                [ class
                    (if expanded == s.expanded && not s.measuring then
                        "chosen"

                     else
                        ""
                    )
                , onClick (Timing expanded)
                ]
                [ text label ]

        phase ( key, name, t ) =
            button
                [ class
                    ("phase-step"
                        ++ (if current.phase == key then
                                " chosen"

                            else
                                ""
                           )
                    )
                , onClick (Jump t)
                , title ("Pause at " ++ name)
                ]
                [ span [] [], text name ]

        spec name value =
            div [ class "spec" ] [ span [] [ text name ], Html.strong [] [ text value ] ]
    in
    Html.aside [ class "bench-panel", A.attribute "aria-label" "Lever escapement" ]
        [ div [ class "list" ]
            [ div [ class "caption" ]
                [ text "FOCUS"
                , button [ class "label-switch", onClick Labels ]
                    [ text
                        (if s.labels then
                            "Hide labels"

                         else
                            "Show labels"
                        )
                    ]
                ]
            , div [ class "presets" ] (List.map buttonFor [ ( Whole, "Full assembly" ), ( Spring, "Hairspring" ), ( Roller, "Roller jewel" ), ( Stones, "Pallet stones" ) ])
            , div [ class "caption" ] [ text "TIMING" ]
            , div [ class "segmented" ]
                [ clock True "Lift study"
                , clock False "Dynamics"
                , button
                    [ class
                        (if s.measuring then
                            "chosen"

                         else
                            ""
                        )
                    , title "Timegrapher"
                    , onClick Measure
                    ]
                    [ text "Scope" ]
                ]
            , if s.measuring then
                Meter.panel s.physics AdjustRate

              else if s.expanded then
                div []
                    [ div [ class "phases" ] (List.map phase phaseTimes)
                    , div [ class "desc" ]
                        [ text
                            (if s.physics.stalled then
                                "Stopped at the bank. Press play to nudge the balance."

                             else
                                caption s
                            )
                        ]
                    ]

              else
                live profile s.physics
            ]
        , div [ class "details" ]
            [ div [ class "caption" ] [ text "AMPLITUDE", span [] [ text (labelDegrees (Dynamics.amplitude s.physics)) ] ]
            , Html.input
                [ A.type_ "range"
                , A.min "60"
                , A.max "300"
                , A.value (String.fromInt (round (Dynamics.amplitude s.physics * 180 / pi)))
                , A.attribute "aria-label" "Balance amplitude"
                , onInput Amplitude
                ]
                []
            , spec "Balance" (labelDegrees current.balance)
            , spec "Pallet fork" (labelDegrees current.fork)
            , spec "Wheel advance" (labelDegrees (degrees (Lever.advance current.side current.stroke)))
            ]
        ]


scrubber state =
    let
        cycle =
            (if state.expanded then
                position state

             else
                Dynamics.number state.physics
            )
                / 2
    in
    div [ class "scrubber" ]
        [ Html.input
            [ A.type_ "range"
            , A.min "0"
            , A.max "1999"
            , A.value (String.fromInt (floor (2000 * (cycle - toFloat (floor cycle)))))
            , A.attribute "aria-label" "Scrub balance cycle"
            , onInput Scrub
            ]
            []
        ]


energyGauge v project physics =
    let
        vertex i =
            let
                ( x, y ) =
                    Geometry.polar 3.49 (degrees (43 + 274 * toFloat i / 120))

                point =
                    project x y 1.88
            in
            String.fromFloat point.x ++ "," ++ String.fromFloat point.y

        points =
            String.join " " (List.map vertex (List.range 0 120))

        segment color start amount =
            Svg.polyline [ S.points points, S.fill "none", S.stroke color, S.strokeWidth "3", S.strokeLinecap "round", A.attribute "pathLength" "100", S.strokeDasharray (String.fromFloat amount ++ " 101"), S.strokeDashoffset (String.fromFloat -start) ] []

        portion value =
            100 * (value / degrees 300) ^ 2

        spring =
            portion physics.x

        kinetic =
            portion physics.v
    in
    div []
        [ Svg.svg [ S.class "energy-trace", S.viewBox ("0 0 " ++ String.fromFloat v.width ++ " " ++ String.fromFloat v.height) ]
            [ segment "#505762" 0 100, segment "#edbf72" 0 spring, segment "#67d6d1" spring kinetic ]
        , div [ class "energy-key" ] [ span [] [ Html.i [] [], text "Spring energy" ], span [] [ Html.i [] [], text "Kinetic energy" ] ]
        ]


overlay profile v state =
    let
        s =
            sample state

        l =
            layout v state

        mark ( x, y ) z =
            let
                pos =
                    l.project x y z
            in
            span [ class "jewel-marker", style "left" (String.fromFloat pos.x ++ "px"), style "top" (String.fromFloat pos.y ++ "px") ] []

        jewel =
            Geometry.polar Lever.rollerRadius s.balance

        stone =
            let
                ( x, y ) =
                    Lever.tip s.side (min 0.94 s.stroke)
            in
            ( Lever.distance + x * cos s.fork - y * sin s.fork, x * sin s.fork + y * cos s.fork )

        px n =
            String.fromFloat n ++ "px"

        tag captionText offX offY ( x, y ) z =
            let
                pt =
                    l.project x y z

                x0 =
                    v.width / 2 + offX * min (v.width / 2 - 141) ((v.height - 220) * 0.63)

                y0 =
                    v.height / 2 - 19 + offY * (v.height - 220)

                dy =
                    pt.y - y0

                dx =
                    pt.x - x0
            in
            div [ class "bench-tag", style "left" (px x0), style "top" (px y0) ]
                [ span
                    [ class "leader"
                    , style "width" (px (sqrt (dx * dx + dy * dy)))
                    , style "transform" ("rotate(" ++ String.fromFloat (atan2 dy dx) ++ "rad)")
                    ]
                    []
                , span
                    [ class
                        (if offX < 0 then
                            "tag-left"

                         else
                            "tag-right"
                        )
                    ]
                    [ text captionText ]
                ]

        forkPoint x y =
            ( Lever.distance + x * cos s.fork - y * sin s.fork, x * sin s.fork + y * cos s.fork )

        mount radius angle =
            Geometry.polar (radius / Caliber.leverScale) (angle - Caliber.axisAngle)

        labels =
            case state.focus of
                Whole ->
                    [ tag "Balance wheel" -0.81 -0.34 ( -2.06, -1.74 ) 1.01
                    , tag "Hairspring" -0.77 0.314 ( -0.86, 0.84 ) 1.25
                    , tag "Roller jewel" 0.24 -0.425 jewel 0.21
                    , tag "Pallet fork" 0.384 0.36 (forkPoint -0.19 0) 0.2
                    , tag "Escape wheel" 0.75 -0.255 ( Lever.distance + Contact.spacing, -1.014 ) 0.165
                    ]

                Spring ->
                    [ tag "Fixed stud" -0.74 -0.29 (mount Caliber.studRadiusMm Caliber.studAngle) (2.65 / Caliber.leverScale)
                    , tag "Curb pins" -0.74 0.29 (mount Caliber.curbRadiusMm Caliber.regulatorAngle) (2.6 / Caliber.leverScale)
                    , tag "Collet" 0.77 -0.19 ( 0.22, 0 ) (2.1 / Caliber.leverScale)
                    , tag "Balance rim" 0.77 0.35 ( 2.16, -1.61 ) (1.86 / Caliber.leverScale)
                    ]

                Roller ->
                    [ tag "Impulse jewel" -0.4 -0.42 jewel 0.253
                    , tag "Guard pin" 0.24 0.36 (forkPoint -1.63 0) 0.204
                    , tag "Safety roller" -0.83 0.38 ( -0.112, -0.128 ) 0.18
                    , tag "Banking pin" 0.77 -0.28 ( Lever.distance - 0.85, -0.207 ) 0.185
                    ]

                Stones ->
                    [ tag "Entry pallet" -0.52 -0.425 (forkPoint 0.231 -0.739) 0.148
                    , tag "Exit pallet" -0.52 0.422 (forkPoint 0.297 0.883) 0.148
                    , tag "Escape wheel" 0.7 -0.39 ( Lever.distance + Contact.spacing, -1.014 ) 0.165
                    ]

        showEnergy =
            not state.measuring && not state.expanded && (state.focus == Whole || state.focus == Spring) && v.zoom <= 1.25

        visible =
            state.labels && not state.measuring && not showEnergy && v.width > 700 && v.height > 550 && abs v.y < 0.04 && abs (v.x - (camera state v).x) < 0.04 && v.zoom == 1 && v.pan == XY 0 0
    in
    div [ class "cycle-overlay" ]
        [ div [ class "phase-badge" ]
            [ span []
                [ text
                    (if state.expanded then
                        "Lift study"

                     else if state.measuring then
                        "Timegrapher"

                     else
                        "Dynamics"
                    )
                ]
            , text
                (if state.physics.stalled then
                    "Stopped"

                 else if state.grab /= Nothing then
                    "Held"

                 else if state.physics.reserve <= 0 then
                    "Run down"

                 else if not state.physics.drive then
                    "Coasting"

                 else
                    phaseName s.phase
                )
            ]
        , if state.measuring then
            Meter.scope profile state.physics

          else
            text ""
        , if showEnergy && state.labels then
            energyGauge v l.project state.physics

          else
            text ""
        , if visible then
            div [] labels

          else
            text ""
        , if not state.expanded || not state.labels || state.focus /= Whole || v.zoom > 1.35 || s.phase == Free || s.phase == Locked then
            text ""

          else
            div [] [ mark jewel 0.253, mark stone 0.18 ]
        ]
