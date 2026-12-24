module BenchTest exposing (suite)

import Crown
import Dynamics
import Expect
import Test exposing (..)
import Time
import Timing
import Train


local offset epoch =
    Crown.initial |> Crown.synchronize (Time.customZone offset []) (Time.millisToPosix epoch) 21600 37.25 |> Crown.readout 37.25


suite =
    describe "Local time, manual crown and timing bench"
        [ test "browser time west of UTC reads 16:00 at the UTC new year" <|
            \_ ->
                let
                    a =
                        local -480 1704067200000
                in
                Expect.equal ( 16, 0 ) ( a.hour, a.minute )
        , test "half-hour offset reads 00:00 at midnight" <|
            \_ ->
                let
                    a =
                        local 330 1704047400000
                in
                Expect.equal ( 0, 0 ) ( a.hour, a.minute )
        , test "turning the crown while pushed in winds forward and freewheels backward without moving hands" <|
            \_ ->
                let
                    start =
                        Crown.initial

                    cw =
                        Crown.update 36000 (Crown.Turn 44) start

                    ccw =
                        Crown.update 36000 (Crown.Turn -44) cw
                in
                Expect.all
                    [ \_ -> Expect.within (Expect.Absolute 0.0001) 1.0 cw.windTurns
                    , \_ -> Expect.within (Expect.Absolute 0.0001) 1.0 ccw.windTurns
                    , \_ -> Expect.within (Expect.Absolute 0.0001) -1.0 ccw.reverseTurns
                    , \_ -> Expect.within (Expect.Absolute 0.0001) 0 ccw.time
                    ]
                    ()
        , test "preload springs back or snaps into the time-setting detent without chattering" <|
            \_ ->
                let
                    drag x y =
                        Crown.update 36000 (Crown.Drag x y)

                    tick =
                        Crown.advance 0.03

                    start =
                        Crown.initial

                    loaded =
                        start |> drag 16 4 |> tick

                    cancelled =
                        loaded |> Crown.update 36000 (Crown.Release False) |> tick

                    clicked =
                        loaded |> drag 38 4

                    settled =
                        clicked |> tick |> tick |> tick
                in
                Expect.all
                    [ \_ -> Expect.equal Crown.In loaded.position
                    , \_ -> Expect.equal 0 cancelled.slide
                    , \_ -> Expect.equal ( Crown.Time, 1 ) ( clicked.position, clicked.snap )
                    , \_ -> Expect.equal ( Crown.Time, 0 ) ( settled.position, settled.slide )
                    , \_ -> Expect.equal Crown.In (drag 4 4 settled).position
                    ]
                    ()
        , test "pulling to click 1 sets hands forward and backward cleanly" <|
            \_ ->
                let
                    start =
                        Crown.initial |> Crown.update 36000 (Crown.Pull Crown.Time)

                    forward =
                        Crown.update 36000 (Crown.Turn 15) start

                    back =
                        Crown.update 36000 (Crown.Turn -45) forward

                    face =
                        Crown.readout 36000 back
                in
                Expect.equal ( 9, 30 ) ( face.hour, face.minute )
        , test "motion works reduces cannon pinion 12:1 to the hour wheel" <|
            \_ ->
                let
                    m0 =
                        Train.motion 0

                    m12 =
                        Train.motion (12 * 3600)
                in
                Expect.within (Expect.Absolute 0.00001) (2 * pi) (m12.hour - m0.hour)
        , test "scope rejects a partial pair" <| \_ -> Expect.equal Nothing (Timing.measure 21600 [])
        , test "rate trim changes the independently measured lift intervals" <|
            \_ ->
                let
                    run trim =
                        Dynamics.initial |> Dynamics.regulate trim 0 |> Dynamics.advance 21600 9 |> .history |> Timing.measure 21600
                in
                case ( run 0, run 40 ) of
                    ( Just a, Just b ) ->
                        Expect.all [ \_ -> Expect.within (Expect.Absolute 0.5) 40 (b.rate - a.rate), \_ -> Expect.within (Expect.Absolute 5) 250 a.amplitude ] ()

                    _ ->
                        Expect.fail "missing lift crossings"
        , test "moving the neutral point separates alternating beats" <|
            \_ ->
                case Dynamics.initial |> Dynamics.regulate 0 1.5 |> Dynamics.advance 21600 7 |> .history |> Timing.measure 21600 of
                    Just reading ->
                        Expect.greaterThan 0.35 reading.error

                    Nothing ->
                        Expect.fail "missing beat error"
        ]
