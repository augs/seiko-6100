module PowerTest exposing (suite)

import Acoustics
import Dynamics as D
import Expect
import Geometry exposing (tau)
import Mainspring
import Test exposing (..)
import Winding


close =
    Expect.within (Expect.Absolute 0.000001)


empty =
    D.wind -D.capacity D.initial


suite =
    describe "Energy path, manual winding and beat events"
        [ test "winding moves the free band toward the wall without crossing the next turn" <|
            \_ ->
                let
                    spec =
                        Mainspring.seiko7009

                    clear p =
                        let
                            r =
                                Mainspring.packRadius p

                            separation i =
                                let
                                    n =
                                        (p.turns - 1) * toFloat i / 500
                                in
                                r (n + 1) - r n
                        in
                        r 0
                            - spec.thicknessMm
                            / 2
                            > spec.arborDiameterMm
                            / 2
                            && r p.turns
                            + spec.thicknessMm
                            / 2
                            + 0.025
                            < spec.barrelInnerDiameterMm
                            / 2
                            && p.opening
                            > 0.7
                            && List.all (\i -> separation i > spec.thicknessMm) (List.range 0 500)

                    packs =
                        List.map (\i -> Mainspring.pack spec (toFloat i / 20)) (List.range 0 20)

                    centres =
                        List.map (\p -> Mainspring.packRadius p p.transfer) packs
                in
                Expect.all
                    [ \_ -> Expect.equal True (List.all clear packs)
                    , \_ -> Expect.equal (List.sort centres) centres
                    , \_ -> Expect.equal True (List.all identity (List.map2 (<) centres (List.drop 1 centres)))
                    ]
                    ()
        , test "manual crown winding advances ratchet by 34:52 CW and freewheels CCW" <|
            \_ ->
                let
                    cw =
                        Winding.wind tau Winding.initial

                    ccw =
                        Winding.wind -tau cw
                in
                Expect.all
                    [ \_ -> close (tau * 34 / 52) (Winding.ratchet cw)
                    , \_ -> close (Winding.ratchet cw) (Winding.ratchet ccw)
                    , \_ -> close 0 ccw.crownAngle
                    ]
                    ()
        , test "winding travel is independent of pointer sampling" <|
            \_ ->
                let
                    slow =
                        List.foldl (\_ s -> Winding.wind 0.05 s) Winding.initial (List.range 1 500)

                    fast =
                        Winding.wind 25 Winding.initial
                in
                close (Winding.ratchet slow) (Winding.ratchet fast)
        , test "one ratchet revolution yields six hours of running time" <|
            \_ ->
                let
                    a =
                        Winding.initial

                    b =
                        Winding.windRatchet tau a
                in
                close 21600 (Winding.harvested a b)
        , test "a let-down spring stops the balance within seconds" <|
            \_ ->
                let
                    go n s =
                        if n == 0 || s.stalled then
                            n

                        else
                            go (n - 1) (D.advance 21600 (1 / 60) s)
                in
                go (60 * 10) empty |> Expect.greaterThan 0
        , test "an empty spring gives no impulse but still unlocks, and full reserve caps at capacity" <|
            \_ ->
                let
                    full =
                        D.wind (2 * D.capacity) empty

                    noDrive =
                        D.tuning False 1 D.initial
                in
                Expect.all [ \_ -> close D.capacity full.reserve, \_ -> D.amplitude (D.advance 21600 3 empty) |> Expect.lessThan (D.amplitude (D.advance 21600 3 noDrive)) ] ()
        , test "five manual crown turns deliver enough power to recover from low amplitude" <|
            \_ ->
                let
                    wound =
                        Winding.wind (5 * tau) Winding.initial

                    weak =
                        D.setAmplitude (degrees 65) empty

                    powered =
                        D.wind (Winding.harvested Winding.initial wound) weak
                in
                Expect.greaterThan (D.amplitude weak) (D.amplitude (D.advance 21600 4 powered))
        , test "Seiko 6100A 0401525 (1.10×0.12×320 mm, Ø9.5 mm) fixed-end mainspring yields realistic torque and ~37–46h reserve" <|
            \_ ->
                let
                    ms =
                        Mainspring.compute Mainspring.seiko6100 (Mainspring.reserveSeconds Mainspring.seiko6100 * 0.75)
                in
                Expect.all
                    [ \_ -> Expect.greaterThan 34 ms.reserveHours
                    , \_ -> Expect.lessThan 48 ms.reserveHours
                    , \_ -> Expect.greaterThan 3.0 ms.plateauTorqueMNm
                    , \_ -> Expect.lessThan 6.0 ms.plateauTorqueMNm
                    ]
                    ()
        , test "mainspring geometry yields ~39h reserve, ~3 mN·m torque, and ~50 nJ/beat" <|
            \_ ->
                let
                    ms =
                        Mainspring.compute Mainspring.seiko7009 (Mainspring.reserveSeconds Mainspring.seiko7009 * 0.75)
                in
                Expect.all
                    [ \_ -> Expect.greaterThan 36 ms.reserveHours
                    , \_ -> Expect.lessThan 44 ms.reserveHours
                    , \_ -> Expect.greaterThan 2.5 ms.plateauTorqueMNm
                    , \_ -> Expect.lessThan 4.0 ms.plateauTorqueMNm
                    , \_ -> Expect.greaterThan 40 ms.escapeEnergyPerBeatNJ
                    , \_ -> Expect.lessThan 70 ms.escapeEnergyPerBeatNJ
                    ]
                    ()
        , test "S-curve torque stays flat across the central plateau" <|
            \_ ->
                Expect.all
                    [ \_ -> close 0 (Mainspring.torqueCurve 0)
                    , \_ -> Expect.greaterThan 0.9 (Mainspring.torqueCurve 0.2)
                    , \_ -> Expect.lessThan 1.06 (Mainspring.torqueCurve 1.0)
                    , \_ -> Expect.lessThan 0.1 (Mainspring.torqueCurve 0.85 - Mainspring.torqueCurve 0.2)
                    ]
                    ()
        , test "hand displacement stores spring energy and starts at rest" <|
            \_ ->
                let
                    held =
                        D.displace (degrees 100) D.initial
                in
                Expect.all [ \_ -> close 0 held.v, \_ -> close (degrees 150 ^ 2 / 2) (D.totalEnergy held), \_ -> Expect.greaterThan 0 (D.advance 21600 0.02 held).v ] ()
        , test "low frame rates still emit both sets of three contact sounds" <|
            \_ ->
                let
                    end =
                        D.advance 21600 (1 / 3) D.initial
                in
                Acoustics.events 0.25 D.initial end |> List.map .clip |> Expect.equal [ 0, 1, 2, 3, 4, 5 ]
        , test "no synthesized strikes during a free arc" <| \_ -> Acoustics.events 0.05 D.initial (D.advance 21600 0.05 D.initial) |> Expect.equal []
        ]
