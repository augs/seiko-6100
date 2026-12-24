module PowerTest exposing (suite)

import Acoustics
import Dynamics as D
import Expect
import Geometry exposing (tau)
import Mainspring
import Test exposing (..)
import Train
import Winding


close =
    Expect.within (Expect.Absolute 0.000001)


empty =
    D.wind -D.capacity D.initial


suite =
    describe "Energy path and beat events"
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
        , test "one eccentric turn in either direction advances 8.46 sawteeth (4.23 per half-stroke, 1:1 rim lock)" <|
            \_ ->
                let
                    angle =
                        tau * toFloat Train.automatic.pinion / toFloat Train.automatic.wheel

                    a =
                        Winding.rotate angle Winding.initial

                    b =
                        Winding.rotate -angle a
                in
                Expect.all [ \_ -> close 8.46 a.teeth, \_ -> close 16.92 b.teeth, \_ -> close 0 b.angle ] ()
        , test "winding travel is independent of pointer sampling" <|
            \_ ->
                let
                    slow =
                        List.foldl (\_ s -> Winding.rotate 0.05 s) Winding.initial (List.range 1 500)

                    fast =
                        Winding.rotate 25 Winding.initial
                in
                close slow.teeth fast.teeth
        , test "one ratchet revolution yields six hours of running time" <|
            \_ ->
                let
                    a =
                        Winding.initial
                in
                close 21600 (Winding.harvested a { a | teeth = 496 })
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
        , test "an empty spring gives no impulse but still unlocks, and a full one slips" <|
            \_ ->
                let
                    full =
                        D.wind (2 * D.capacity) empty

                    noDrive =
                        D.tuning False 1 D.initial
                in
                Expect.all [ \_ -> close D.capacity full.reserve, \_ -> D.amplitude (D.advance 21600 3 empty) |> Expect.lessThan (D.amplitude (D.advance 21600 3 noDrive)) ] ()
        , test "gravity swings the oscillating weight to the bottom when inverted and winds the barrel" <|
            \_ ->
                let
                    -- Watch tilted 90° sideways (g = (1, 0)): rotor swings smoothly to 3 o'clock & winds barrel
                    settled =
                        List.foldl (\_ s -> Winding.advanceWithGravity 1 0 0.02 s) Winding.initial (List.range 1 200)

                    smallTilt =
                        -- 10° tilt (< 19° Coulomb static-friction threshold) holds rotor steady!
                        Winding.advanceWithGravity (sin (degrees 10)) -(cos (degrees 10)) 0.05 Winding.initial
                in
                Expect.all
                    [ \_ -> Expect.greaterThan 15 (Winding.harvested Winding.initial settled)
                    , \_ -> Expect.greaterThan 0.8 (sin settled.angle)
                    , \_ -> close 0 smallTilt.velocity
                    ]
                    ()
        , test "a full-speed rotor spin delivers enough power to recover from low amplitude" <|
            \_ ->
                let
                    rotor =
                        List.foldl (\_ s -> Winding.advanceWithGravity 0 0 0.05 s) (Winding.spin 32 Winding.initial) (List.range 1 100)

                    weak =
                        D.setAmplitude (degrees 65) empty

                    powered =
                        D.wind (Winding.harvested Winding.initial rotor) weak
                in
                Expect.greaterThan (D.amplitude weak) (D.amplitude (D.advance 21600 4 powered))
        , test "SPRON 100 mainspring geometry yields ~39h reserve, ~3 mN·m torque, and ~50 nJ/beat" <|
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
        , test "S-curve torque stays flat across the central plateau and caps at the slipping bridle" <|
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
