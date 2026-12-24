module MovementTest exposing (suite)

import Crown
import Dynamics
import Expect
import Fuzz
import Geometry exposing (tau)
import Json.Decode as D
import Movement
import Profile
import Test exposing (..)
import Train
import Winding


close =
    Expect.within (Expect.Absolute 0.000001)


suite =
    describe "Movement study"
        [ test "gear axes do not advance between releases" <| \_ -> Expect.equal (Train.angles 21600 199) (Train.angles 21600 199.44)
        , test "one beat releases half an escape-wheel tooth" <| \_ -> close (-tau / 30) ((Train.angles 21600 1).escape - (Train.angles 21600 0).escape)
        , test "one hour advances center once, third 8 times, fourth sixty times (61A 80:10 · 60:8)" <|
            \_ ->
                let
                    a =
                        Train.angles 21600 0

                    b =
                        Train.angles 21600 21600
                in
                Expect.all [ \_ -> close tau (b.center - a.center), \_ -> close (-8 * tau) (b.third - a.third), \_ -> close (60 * tau) (b.fourth - a.fourth), \_ -> close (-720 * tau) (b.escape - a.escape) ] ()
        , fuzz (Fuzz.intRange 1 10000) "the fourth wheel stays synchronized across a change of beat rate" <|
            \seconds ->
                let
                    angle rate bps =
                        (Train.angles rate (toFloat (seconds * bps))).fourth
                in
                close (angle 21600 6) (angle 28800 8)
        , test "motion works turn the hour wheel once per twelve turns of the cannon pinion" <|
            \_ ->
                let
                    start =
                        Train.motion 0

                    end =
                        Train.motion 43200
                in
                Expect.all [ \_ -> close (12 * tau) (end.cannon - start.cannon), \_ -> close tau (end.hour - start.hour) ] ()
        , test "the Seiko 6100A fourth wheel drives a 12:1 escape pinion (96:8)" <|
            \_ ->
                let
                    f =
                        Train.fourth 21600
                in
                Expect.equal ( 96, 8 ) ( f.wheel, f.pinion )
        , test "setting time in crown position 2 moves hour & minute hands without moving seconds or fourth wheel" <|
            \_ ->
                let
                    angleOf key node =
                        D.decodeValue (D.at [ "angles", key ] D.float) node
                            |> Result.withDefault 999

                    cadAngleOf key node =
                        D.decodeValue (D.at [ "cad", "motions", key, "radians" ] D.float) node
                            |> Result.withDefault 999

                    baseCrown =
                        Crown.initial |> Crown.update 0 (Crown.Pull Crown.Time)

                    turnedCrown =
                        Crown.update 0 (Crown.Turn 30) baseCrown

                    before =
                        Movement.pose Profile.reference Dynamics.initial Winding.initial baseCrown

                    after =
                        Movement.pose Profile.reference Dynamics.initial Winding.initial turnedCrown
                in
                Expect.all
                    [ \_ -> Expect.greaterThan 0.01 (abs (angleOf "minutes" before - angleOf "minutes" after))
                    , \_ -> Expect.greaterThan 0.001 (abs (angleOf "hours" before - angleOf "hours" after))
                    , \_ -> close (angleOf "seconds" before) (angleOf "seconds" after)
                    , \_ -> close (cadAngleOf "fourth-wheel" before) (cadAngleOf "fourth-wheel" after)
                    ]
                    ()
        ]
