module CadDrive exposing (behaviorChecks, crown, samples, turn)

import Cad exposing (CrownState(..), DrivePose, JointMotion)
import Crown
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
            RunPos

        Crown.Time ->
            SetTime


turn : String -> Float -> JointMotion
turn id angle =
    JointMotion id ( 0, 0, 1 ) 0 ( 0, 0, 0 ) angle


{-| Motion is relative to the assembled B-Rep, not to the previous frame.
-}
crown : Float -> Crown.State -> DrivePose
crown elapsed state =
    let
        face =
            Crown.readout elapsed state
    in
    atClock state face.clock


atClock : Crown.State -> Float -> DrivePose
atClock state clock =
    let
        stop =
            position state

        -- Interpolate stem travel and setting-lever angle cleanly between RunPos and SetTime.
        target f =
            f stop - state.slide * (f SetTime - f RunPos)

        stemTravel =
            target K.stemShiftMm - K.stemShiftMm RunPos

        lever =
            target K.settingLeverAngle

        ( swing, clutch ) =
            K.camMotion lever

        clicks =
            state.windTurns + state.reverseTurns

        spin =
            let
                raw =
                    clicks * tau - state.time * tau / 3600 * 16 / 18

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
    in
    DrivePose "crown"
        [ stem "winding-stem" stemTravel
        , stem "crown-cap" stemTravel
        , stem "crown-gasket" stemTravel
        , stem "clutch-wheel" (clutch - K.clutchInnerR RunPos)
        , turn "setting-lever" (lever - K.settingLeverAngle RunPos)
        , turn "yoke" (swing - K.yokeAngle RunPos)
        , turn "cannon-pinion" (motion.cannon - rest.cannon)
        , turn "minute-wheel" (motion.minute - rest.minute)
        , turn "hour-wheel" (motion.hour - rest.hour)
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
            Mainspring.compute Mainspring.seiko6100 Dynamics.capacity

        harvest angle =
            Winding.harvested Winding.initial (Winding.wind angle Winding.initial)

        trimmed =
            Dynamics.regulate 80 0 Dynamics.initial

        free =
            Dynamics.tuning False 1 Dynamics.initial

        run =
            Dynamics.advance 21600 1
    in
    [ ( "reserve", metrics.reserveHours > 36 && metrics.reserveHours < 46 && (run Dynamics.initial).reserve < Dynamics.initial.reserve )
    , ( "capacity-cap", (Dynamics.wind (Dynamics.capacity * 2) empty).reserve == Dynamics.capacity )
    , ( "torque", metrics.plateauTorqueMNm > 2.5 && metrics.plateauTorqueMNm < 5.0 && Mainspring.barrelTorqueNm Mainspring.seiko6100 0 == 0 )
    , ( "stall-restart", stopped.stalled && not restarted.stalled && restarted.half > stopped.half )
    , ( "friction", Dynamics.amplitude (run (Dynamics.tuning False 3 free)) < Dynamics.amplitude (run free) )
    , ( "impulse", Dynamics.amplitude (run free) < Dynamics.amplitude (run Dynamics.initial) )
    , ( "rate-trim", Dynamics.number (run trimmed) > Dynamics.number (run Dynamics.initial) )
    , ( "manual-wind", harvest tau > 0 && harvest -tau == 0 )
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

                command =
                    List.foldl (Crown.update t) start actions

                state =
                    { command | slide = 0 }

                result =
                    atClock state state.time
            in
            { result | id = id }

        time =
            Crown.Pull Crown.Time

        wind id angle =
            let
                wound =
                    Winding.wind angle Winding.initial

                ratchet =
                    Winding.ratchet wound

                crownWheel =
                    -ratchet / Winding.crownToRatchetRatio
            in
            DrivePose id
                [ turn "arbor" ratchet
                , turn "ratchet-wheel" ratchet
                , turn "crown-wheel" crownWheel
                , turn "ratchet-screw" ratchet
                ]

        beat =
            Train.atRelease 21600 1

        rest =
            Train.atRelease 21600 0
    in
    [ exercise "run" 12 [ Crown.Turn 44 ]
    , exercise "time-stop" 12 [ time ]
    , exercise "time" 12 [ time, Crown.Turn 15 ]
    , exercise "reverse" 12 [ time, Crown.Turn -15 ]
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
