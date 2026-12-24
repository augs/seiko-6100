module CadDrive exposing (behaviorChecks, crown, magicLever, samples, turn)

import AutomaticSubsystem
import Cad exposing (CrownState(..), DrivePose, JointMotion)
import CalendarIndex
import CalendarSubsystem
import Crown
import DateJumper
import Dynamics
import Geometry exposing (tau)
import KeylessSubsystem as K
import Layout
import Mainspring
import Train
import Winding


position : Crown.State -> CrownState
position state =
    case state.position of
        Crown.In ->
            if state.pressed > 0 || state.slide > 0 then
                PushDay

            else
                RunPos

        Crown.Date ->
            QuickDate

        Crown.Time ->
            SetTime


turn : String -> Float -> JointMotion
turn id angle =
    JointMotion id ( 0, 0, 1 ) 0 ( 0, 0, 0 ) angle


{-| The eccentric on the first reduction wheel carries the lever eye; the
pawls stay aimed at the second reduction wheel.
-}
magicLever : Float -> JointMotion
magicLever =
    let
        pivot id =
            AutomaticSubsystem.parts
                |> List.filter (\p -> p.id == id)
                |> List.head
                |> Maybe.map (\p -> ( p.pivotX, p.pivotY ))
                |> Maybe.withDefault ( 0, 0 )

        ( x, y ) =
            pivot "first-reduction"

        ( u, v ) =
            pivot "magic-lever"

        ( rx, ry ) =
            pivot "second-reduction"

        a =
            atan2 (ry - v) (rx - u)
    in
    \rotation ->
        let
            px =
                x + (u - x) * cos rotation - (v - y) * sin rotation

            py =
                y + (u - x) * sin rotation + (v - y) * cos rotation
        in
        JointMotion "magic-lever" ( 0, 0, 1 ) 0 ( px - u, py - v, 0 ) (atan2 (ry - py) (rx - px) - a)


leverPhases : Int
leverPhases =
    8


{-| Motion is relative to the assembled B-Rep, not to the previous frame. The
calendar is viewed from the opposite side to the CAD coordinate system.
-}
crown : Float -> Crown.State -> DrivePose
crown elapsed state =
    let
        face =
            Crown.readout elapsed state
    in
    atClock state face.clock face.dayWheel face.dateWheel


atClock state clock day date =
    let
        stop =
            position state

        -- Only stem travel and lever angle are linear between detents.
        target f =
            if stop == PushDay then
                Crown.pushTravel state * f PushDay

            else
                f stop - state.slide * f QuickDate

        stemTravel =
            target K.stemShiftMm - K.stemShiftMm RunPos

        lever =
            target K.settingLeverAngle

        ( swing, clutch ) =
            K.camMotion lever

        clicks =
            toFloat state.dates + state.progress + state.reverseTurns

        spin =
            let
                raw =
                    clicks * tau / 4 - state.time * tau / 3600 * 16 / 18

                pitch =
                    tau / 18

                aligned =
                    (motion.minute - rest.minute) * 48 / 18
            in
            if stop == SetTime then
                aligned + pitch * toFloat (round ((raw - aligned) / pitch))

            else
                raw

        stem id d =
            let
                x =
                    cos Layout.stemDirection

                y =
                    sin Layout.stemDirection
            in
            JointMotion id ( x, y, 0 ) K.axisZ ( x * d, y * d, 0 ) spin

        motion =
            Train.motion clock

        rest =
            Train.motion 0

        carrier =
            motion.dateWheel - rest.dateWheel + CalendarIndex.carrierLead clock

        ( jx, jy ) =
            CalendarSubsystem.weekdayLift day

        stroke =
            Crown.pushTravel state
    in
    DrivePose "crown"
        [ stem "winding-stem" stemTravel
        , stem "crown-cap" stemTravel
        , stem "crown-gasket" stemTravel
        , stem "clutch-wheel" (clutch - K.clutchInnerR RunPos)
        , turn "setting-lever" (lever - K.settingLeverAngle RunPos)
        , turn "yoke" (swing - K.yokeAngle RunPos)
        , turn "day-corrector" (stroke * CalendarSubsystem.dayLeverAngle)
        , turn "spring-a" (Crown.pushTravel state * CalendarSubsystem.dayLeverAngle)
        , turn "spring-b" (Crown.pushTravel state * K.settingLeverAngle PushDay)
        , turn "day-disk-star" (-day * tau / 14)
        , JointMotion "weekday-tip" ( 0, 0, 1 ) 0 ( jx, jy, 0 ) 0
        , turn "date-dial" (date * tau / 31)
        , turn "date-jumper" (DateJumper.lift date)
        , turn "cannon-pinion" (motion.cannon - rest.cannon)
        , turn "minute-wheel" (motion.minute - rest.minute)
        , turn "hour-wheel" (motion.hour - rest.hour)
        , turn "intermediate-date" (motion.intermediate - rest.intermediate)
        , turn "date-driving-wheel" (motion.dateWheel - rest.dateWheel)
        , turn "date-finger" carrier
        , turn "date-pin" carrier
        , turn "date-carrier" carrier
        ]


{-| Energy and friction are checked by the movement model, alongside the
B-Rep drive checks. They cannot be inferred from a clearance measurement.
-}
behaviorChecks : List ( String, Bool )
behaviorChecks =
    let
        empty =
            Dynamics.wind -Dynamics.capacity Dynamics.initial

        low =
            Dynamics.setAmplitude (degrees 32) empty

        stopped =
            Dynamics.advance 21600 2 low

        restarted =
            Dynamics.advance 21600 2 (Dynamics.nudge (Dynamics.wind Dynamics.capacity stopped))

        metrics =
            Mainspring.compute Mainspring.seiko7009 Dynamics.capacity

        harvest angle =
            Winding.harvested Winding.initial (Winding.rotate angle Winding.initial)

        gravity =
            List.foldl (\_ s -> Winding.advanceWithGravity 1 0 0.02 s) Winding.initial (List.range 1 200)

        trimmed =
            Dynamics.regulate 80 0 Dynamics.initial

        free =
            Dynamics.tuning False 1 Dynamics.initial

        run =
            Dynamics.advance 21600 1
    in
    [ ( "reserve", metrics.reserveHours > 36 && metrics.reserveHours < 44 && (run Dynamics.initial).reserve < Dynamics.initial.reserve )
    , ( "slip", (Dynamics.wind (Dynamics.capacity * 2) empty).reserve == Dynamics.capacity )
    , ( "torque", metrics.plateauTorqueMNm > 2.5 && metrics.plateauTorqueMNm < 4 && Mainspring.barrelTorqueNm Mainspring.seiko7009 0 == 0 )
    , ( "stall-restart", stopped.stalled && not restarted.stalled && restarted.half > stopped.half )
    , ( "friction", Dynamics.amplitude (run (Dynamics.tuning False 3 free)) < Dynamics.amplitude (run free) )
    , ( "impulse", Dynamics.amplitude (run free) < Dynamics.amplitude (run Dynamics.initial) )
    , ( "rate-trim", Dynamics.number (run trimmed) > Dynamics.number (run Dynamics.initial) )
    , ( "rotor-gravity", Winding.harvested Winding.initial gravity > 0 )
    , ( "bidirectional", harvest tau > 0 && abs (harvest tau - harvest -tau) < 0.00001 )
    ]


samples : List DrivePose
samples =
    let
        start =
            Crown.initial

        exercise id hour actions =
            let
                t =
                    hour * 3600

                -- Command checks measure detent-to-detent changes, not
                -- the absolute position of the user's calendar.
                command =
                    List.foldl (Crown.update t) start actions

                state =
                    if id == "push" then
                        { command | pressed = 0.5 }

                    else
                        { command | slide = 0 }

                before =
                    Crown.readout t start

                after =
                    Crown.readout t state

                result =
                    atClock state state.time (toFloat (after.star - before.star)) (toFloat (after.date - before.date))
            in
            { result | id = id }

        date =
            Crown.Pull Crown.Date

        time =
            Crown.Pull Crown.Time

        wind id angle =
            let
                rotor =
                    Winding.rotate angle Winding.initial

                output =
                    Winding.second rotor
            in
            DrivePose id
                [ turn "oscillating-weight" rotor.angle
                , turn "first-reduction" (Winding.eccentric rotor - Winding.eccentric Winding.initial)
                , turn "second-reduction" output
                , turn "ratchet-wheel" (Train.mesh Train.winding output - Train.mesh Train.winding 0)
                ]

        beat =
            Train.atRelease 21600 1

        rest =
            Train.atRelease 21600 0
    in
    [ exercise "run" 12 [ Crown.Turn 44 ]
    , exercise "push" 12 [ Crown.Press ]
    , exercise "release" 12 [ Crown.Press, Crown.Pull Crown.In ]
    , exercise "date-stop" 12 [ date ]
    , exercise "date" 12 [ date, Crown.Turn 44 ]
    , exercise "time-stop" 12 [ time ]
    , exercise "time" 12 [ time, Crown.Turn 15 ]
    , exercise "reverse" 12 [ time, Crown.Turn -15 ]
    , exercise "locked" 22 [ Crown.Press, date, Crown.Turn 44 ]
    , exercise "midnight" 23 [ time, Crown.Turn 60 ]
    , exercise "rollover" 23 [ time, Crown.Turn 180 ]
    , exercise "reverse-midnight" 3 [ time, Crown.Turn -240 ]
    , exercise "return-midnight" 23 [ time, Crown.Turn 240, Crown.Turn -240 ]
    , exercise "repeat-midnight" 23 [ time, Crown.Turn 240, Crown.Turn -240, Crown.Turn 240 ]
    , wind "wind-cw" tau
    , wind "wind-ccw" -tau
    , DrivePose "beat"
        [ turn "barrel-complete" (beat.drum - rest.drum)
        , turn "center-wheel" (beat.center - rest.center)
        , turn "third-wheel" (beat.third - rest.third)
        , turn "fourth-wheel" (beat.fourth - rest.fourth)
        , turn "escape-wheel" (beat.escape - rest.escape)
        ]
    ]
        ++ List.map
            (\i ->
                let
                    rotation =
                        tau * toFloat i / toFloat leverPhases
                in
                DrivePose ("lever-" ++ String.fromInt i) [ turn "first-reduction" rotation, magicLever rotation ]
            )
            (List.range 0 (leverPhases - 1))
