module AutomaticSubsystem exposing (cageTravel, firstWheelRadius, fittingAngle, magicLever, measuredChecks, parts, reductionPhase, reductionPinion, rules)

{-| Milestone M3 — Seiko 7009A Automatic Magic Lever Winding Subsystem (Figs. 25–27, 39–41).

Models:

  - `511 002` First reduction wheel (55T, eccentric cam, timing hole, straight pivots in `011 151/162`)
  - `831 001` Magic Lever pawl lever (V-fork pull & push pawls engaging 120T sawtooth wheel)
  - `514 002` Second reduction wheel (15L pinion meshing 62T ratchet + 120T sawtooth upper wheel)
  - `012 539` Left-hand 3-slot second reduction wheel screw on pressed `013 197` tube
  - `509 069` Oscillating weight with 55T pinion, 5-ball radial bearing, curved window & stepped peripheral mass

-}

import Cad exposing (..)
import CadFrame exposing (autoXY, barrelXY, circlePath, congeArc, reductionXY, scaleMm, translatePath)
import Cycloid
import Geometry exposing (Path, arc, curve, eased, polar, rotatePoint, segment, shift, tau)
import Layout
import Machining
import Train



-- GEOMETRY HELPERS


pawlRoot =
    2.875


pawlCrest =
    2.96


sawtoothOutline : Int -> Float -> Float -> Path
sawtoothOutline teeth rOuter rRoot =
    let
        step =
            tau / toFloat teeth

        tooth i =
            let
                a =
                    toFloat i * step
            in
            [ polar rRoot a
            , polar rOuter (a + 0.18 * step)
            , polar rRoot (a + 0.86 * step)
            ]
    in
    List.concatMap tooth (List.range 0 (teeth - 1))



-- PART 21: FIRST REDUCTION WHEEL (Fig. 40 · 511 002)


fittingAngle : Float
fittingAngle =
    Layout.stemDirection + pi / 2


firstWheelOutline : Path
firstWheelOutline =
    Cycloid.cadOutline Train.automatic.pinion Train.automatic.wheel ((Train.pitch Train.automatic).pinion * scaleMm)


firstWheelRadius : Float
firstWheelRadius =
    List.maximum (List.map (\( x, y ) -> sqrt (x * x + y * y)) firstWheelOutline) |> Maybe.withDefault 0


firstReductionPart : Part
firstReductionPart =
    let
        ( ax, ay ) =
            autoXY

        -- 55-tooth steel wheel meshing 1:1 with the rotor's 55T pinion at z = 3.24..3.44 mm
        lineAngle =
            atan2 ay ax

        -- Guide p. 5: point the weight at the stem and line up the
        -- inspection hole with the upper of the two balance-cock holes.
        timingHole =
            let
                ( u, v ) =
                    Layout.difference Layout.balanceSteady Layout.automatic
            in
            polar 2.065 (atan2 v u - (lineAngle + pi) + fittingAngle)

        wheel =
            Prism
                { outline = firstWheelOutline
                , holes = [ circlePath 24 0.32, translatePath timingHole (circlePath 40 0.32) ]
                , zMin = 3.24
                , height = 0.2
                }

        -- Eccentric driving cam beneath the wheel driving the Magic Lever eye (e = 0.26 mm, z = 2.90..3.16 mm!)
        eccentricCam =
            Cylinder { x = 0.26, y = 0, zMin = 2.9, radius = 0.51, height = 0.26, bore = 0 }

        -- The entire lower shaft must pass through the upper jewel before the clip goes on.
        rp =
            0.075

        rf =
            0.035

        arbor =
            Revolve
                { x = 0
                , y = 0
                , z = 0
                , profile =
                    [ ( 0, 0.525 )
                    , ( rp * 0.8, 0.525 )
                    , ( rp, 0.533 )
                    ]
                        ++ congeArc 5 (rp + rf) 0.695 rf pi (3 * pi / 2)
                        ++ [ ( 0.18, 0.73 )
                           , ( 0.18, 2.099 )
                           , ( 0.17, 2.109 )
                           , ( 0.105, 2.109 )
                           , ( 0.105, 2.233 )
                           , ( 0.17, 2.233 )
                           , ( 0.18, 2.243 )
                           , ( 0.18, 2.64 )
                           , ( 0.23, 2.67 )
                           , ( 0.23, 3.16 )
                           , ( 0.32, 3.22 )
                           , ( 0.32, 3.5 )
                           , ( 0.28, 3.52 )
                           , ( 0, 3.52 )
                           ]
                }

        boss =
            Paint 0x00BE9B69
                (Revolve
                    { x = 0
                    , y = 0
                    , z = 0
                    , profile =
                        [ ( 0.32, 3.44 )
                        , ( 1.25, 3.44 )
                        , ( 1.25, 3.48 )
                        , ( 1.205, 3.517 )
                        , ( 1.155, 3.517 )
                        , ( 1.12, 3.483 )
                        , ( 0.44, 3.483 )
                        , ( 0.39, 3.505 )
                        , ( 0.32, 3.505 )
                        ]
                    }
                )

        solid =
            Transform { x = ax, y = ay, z = 0, rz = lineAngle + pi, solid = Fuse [ Paint 0x00BE9B69 wheel, eccentricCam, Member 40 "pivot" arbor, boss ] }
    in
    { id = "first-reduction"
    , reference = "511 002"
    , name = "First reduction wheel (55T + eccentric)"
    , catalogueStep = 40
    , material = HardenedSteel
    , solid = solid
    , datums =
        [ Axis "first-reduction-arbor" ( ax, ay, 0 ) ( 0, 0, 1 )
        , Plane "wheel-midplane" 3.34
        , Plane "eccentric-midplane" 3.03
        ]
    , dimensions =
        [ ( "Tooth count", Documented 55 (TeardownPhoto "55:55 1:1 gear driven by oscillating weight pinion") )
        , ( "Eccentric throw", Estimated 0.26 "Reciprocates 831 001 Magic Lever ±0.26 mm per rotor turn" )
        , ( "Timing inspection hole Ø", Measured 0.64 0.05 (TeardownPhoto "Off-center hole visible on Seiko_7009A_ohne_Rotor.jpg") )
        ]
    , color = 0x008A929E
    , pivotX = ax
    , pivotY = ay
    }



-- PART 22: PAWL LEVER / MAGIC LEVER (Fig. 41 · 831 001)


magicLever : { part : Part, release : List Float, photoAngle : Float }
magicLever =
    let
        ( ax, ay ) =
            autoXY

        ( rx, ry ) =
            reductionXY

        lineAngle =
            atan2 ay ax

        eccWorldX =
            ax + 0.26 * cos (lineAngle + pi)

        eccWorldY =
            ay + 0.26 * sin (lineAngle + pi)

        dx =
            rx - eccWorldX

        dy =
            ry - eccWorldY

        dist =
            sqrt (dx * dx + dy * dy)

        ang =
            atan2 dy dx

        eyeAngle =
            degrees 19.4

        -- The 1510 × 1144 photo is the loose stamping viewed from the back.
        -- Register the eye first; only the free ends spread to the tooth lands.
        trace ( px, py ) =
            let
                u =
                    px - 288

                v =
                    py - 314

                a =
                    eyeAngle
            in
            ( (u * cos a + v * sin a) / 105.5, (v * cos a - u * sin a) / 105.5 )

        edge a b c d =
            curve a b c d |> List.take 20

        seating bearing fraction landmark =
            let
                pitch =
                    tau / toFloat Layout.pawlTeeth

                phase =
                    atan2 (Tuple.second barrelXY - ry) (Tuple.first barrelXY - rx) + reductionPhase - ang

                a =
                    phase + toFloat (round ((bearing - phase) / pitch)) * pitch

                ( x1, y1 ) =
                    polar pawlRoot (a - 0.14 * pitch)

                ( x2, y2 ) =
                    polar pawlRoot a

                ( u, v ) =
                    trace landmark
            in
            ( dist + x1 + fraction * (x2 - x1) - u, y1 + fraction * (y2 - y1) - v )

        hook =
            ( 1142, 879 )

        barb =
            ( 1296, 408 )

        pull =
            seating 1.957 0.79 hook

        push =
            seating -1.972 0.5 barb

        start =
            1.7

        span =
            6.6

        point pixel =
            let
                ( u, v ) =
                    trace pixel

                flex =
                    eased ((u - start) / span)

                ( du, dv ) =
                    if v > 0 then
                        pull

                    else
                        push
            in
            ( u + flex * du, v + flex * dv )

        claw =
            List.map point
                ([ hook, ( 1143, 893 ), ( 1163, 936 ), ( 1151, 965 ) ]
                    ++ edge ( 1147, 967 ) ( 1077, 972 ) ( 1026, 953 ) ( 998, 914 )
                    ++ edge ( 998, 914 ) ( 958, 852 ) ( 986, 792 ) ( 877, 715 )
                    ++ edge ( 877, 715 ) ( 740, 615 ) ( 601, 535 ) ( 469, 456 )
                    ++ edge ( 469, 456 ) ( 437, 437 ) ( 424, 433 ) ( 393, 453 )
                    ++ edge ( 393, 453 ) ( 278, 541 ) ( 118, 461 ) ( 116, 315 )
                    ++ edge ( 116, 315 ) ( 114, 224 ) ( 190, 143 ) ( 287, 143 )
                    ++ edge ( 287, 143 ) ( 369, 143 ) ( 433, 194 ) ( 455, 272 )
                    ++ edge ( 455, 272 ) ( 465, 307 ) ( 478, 319 ) ( 510, 323 )
                    ++ [ ( 510, 323 ) ]
                    ++ edge ( 1009, 379 ) ( 1103, 391 ) ( 1148, 341 ) ( 1214, 317 )
                    ++ edge ( 1214, 317 ) ( 1261, 301 ) ( 1328, 290 ) ( 1380, 291 )
                    ++ edge ( 1380, 291 ) ( 1401, 291 ) ( 1417, 301 ) ( 1427, 319 )
                    ++ [ ( 1427, 319 ), ( 1413, 353 ), ( 1314, 386 ) ]
                    ++ edge ( 1314, 386 ) ( 1298, 391 ) ( 1296, 396 ) barb
                    ++ edge barb ( 1273, 382 ) ( 1231, 384 ) ( 1153, 403 )
                    ++ edge ( 1153, 403 ) ( 1124, 411 ) ( 1096, 408 ) ( 1054, 403 )
                    ++ [ ( 1054, 403 ) ]
                    ++ edge ( 513, 343 ) ( 452, 337 ) ( 425, 397 ) ( 477, 431 )
                    ++ edge ( 477, 431 ) ( 642, 533 ) ( 789, 613 ) ( 958, 746 )
                    ++ edge ( 958, 746 ) ( 1002, 781 ) ( 1014, 846 ) ( 1093, 897 )
                    ++ edge ( 1093, 897 ) ( 1126, 918 ) ( 1131, 893 ) hook
                )

        stamping =
            Member 41 "pawl-leaf" (Paint 0x00CBC6B8 (Prism { outline = claw, holes = [ circlePath 80 1.05 ], zMin = 2.96, height = 0.16 }))

        eye =
            Member 41
                "pawl-eye"
                (Revolve
                    { x = 0
                    , y = 0
                    , z = 0
                    , profile =
                        [ ( 0.54, 2.968 ), ( 0.56, 2.951 ), ( 0.785, 2.951 ), ( 0.82, 2.931 ), ( 1.02, 2.931 ), ( 1.05, 2.96 ), ( 1.05, 3.128 ), ( 1.025, 3.153 ), ( 0.83, 3.153 ), ( 0.804, 3.13 ), ( 0.58, 3.13 ), ( 0.54, 3.1 ) ]
                    }
                )

        solid =
            Transform
                { x = eccWorldX
                , y = eccWorldY
                , z = 0
                , rz = ang
                , solid = Fuse [ stamping, eye ]
                }
    in
    { release = [ start, span, Tuple.first pull, Tuple.second pull, Tuple.first push, Tuple.second push ]
    , photoAngle = eyeAngle - ang
    , part =
        { id = "magic-lever"
        , reference = "831 001"
        , name = "Pawl lever (Seiko Magic Lever)"
        , catalogueStep = 41
        , material = HardenedSteel
        , solid = solid
        , datums =
            [ Plane "pawl-midplane" 3.04
            , PointDatum "eccentric-eye" ( eccWorldX, eccWorldY, 3.04 )
            ]
        , dimensions =
            [ ( "Lever reach", Inferred dist "Spans 511 002 eccentric to 514 002 120T sawtooth rim" )
            , ( "Tine thickness", Estimated 0.16 "Stamped spring-steel bidirectional pull/push fork" )
            , ( "Eccentric eye clearance", Inferred 0.03 "0.030 mm radial clearance around Ø 1.02 mm eccentric cam" )
            ]
        , color = 0x00C8CED8
        , pivotX = eccWorldX
        , pivotY = eccWorldY
        }
    }



-- PART 23: SECOND REDUCTION WHEEL (Fig. 27 · 514 002)
-- Clock the lower pinion independently of the pawl teeth.


reductionPinion radius =
    Cycloid.cadOutline Train.winding.wheel Train.winding.pinion radius
        |> List.map (rotatePoint (0.54 * tau / toFloat Train.winding.wheel - reductionPhase))


reductionPhase =
    0.58 * tau / toFloat Train.winding.wheel


secondReductionPart : Part
secondReductionPart =
    let
        ( rx, ry ) =
            reductionXY

        pWind =
            Train.pitch Train.winding

        pinPitchR =
            pWind.wheel * scaleMm

        -- 15-leaf steel lower pinion meshing directly with 62T ratchet wheel (z = 2.66..2.90 mm!)
        ( bx, by ) =
            barrelXY

        lineToBar =
            atan2 (by - ry) (bx - rx)

        pinion =
            Prism
                { outline = reductionPinion pinPitchR
                , holes = []
                , zMin = 2.66
                , height = 0.24
                }

        -- 120-tooth sawtooth upper automatic wheel driven by Magic Lever pawls (z = 2.95..3.16 mm!)
        sawWheel =
            Prism
                { outline = sawtoothOutline Layout.pawlTeeth pawlCrest pawlRoot
                , holes = []
                , zMin = 2.95
                , height = 0.21
                }

        hub =
            Cylinder { x = 0, y = 0, zMin = 2.66, radius = 0.85, height = 0.52, bore = 0 }

        -- The web is recessed inside the tooth band; the bearing boss
        -- still sets endshake against the three-slot screw.
        dishRadius =
            2.29

        webZ =
            3.065

        dish =
            Revolve
                { x = 0
                , y = 0
                , z = 0
                , profile =
                    [ ( 0.85, 3.21 )
                    , ( 0.85, webZ + 0.025 )
                    , ( 0.875, webZ )
                    , ( dishRadius - 0.049, webZ )
                    , ( dishRadius - 0.032, webZ + 0.017 )
                    , ( dishRadius - 0.032, 3.128 )
                    , ( dishRadius, 3.16 )
                    , ( dishRadius, 3.21 )
                    ]
                }

        -- Bearing bore riding cleanly on pressed steel post 013 197 (R = 0.54 mm -> 20 µm clearance!)
        postBore =
            Cylinder { x = 0, y = 0, zMin = 2.6, radius = 0.56, height = 0.64, bore = 0 }

        solid =
            Transform
                { x = rx
                , y = ry
                , z = 0
                , rz = lineToBar + reductionPhase
                , solid = Cut (Fuse [ pinion, sawWheel, hub ]) [ postBore, dish ]
                }
    in
    { id = "second-reduction"
    , reference = "514 002"
    , name = "Second reduction wheel (120T / 15L)"
    , catalogueStep = 27
    , material = HardenedSteel
    , solid = solid
    , datums =
        [ Axis "second-reduction-axis" ( rx, ry, 0 ) ( 0, 0, 1 )
        , Plane "web-face" webZ
        , Plane "tooth-land" 3.16
        , Plane "sawtooth-midplane" 3.055
        , Plane "pinion-midplane" 2.78
        ]
    , dimensions =
        [ ( "Sawtooth count", Documented 120 (TeardownPhoto "120T fine sawtooth driven by Magic Lever pawls") )
        , ( "Drive pinion leaves", Documented 15 (TeardownPhoto "15:62 ratio driving 285 013 ratchet wheel") )
        , ( "Recess diameter", Inferred (2 * dishRadius) "Circular shoulder scaled against the toothed rim in the rotor-off photograph" )
        , ( "Recess depth", Estimated (3.16 - webZ) "Dish between hub and raised tooth band" )
        , ( "Bearing bore Ø (on 013 197)", Inferred 1.12 "0.020 mm radial running clearance on 013 197 post" )
        ]
    , color = 0x00B8BFC9
    , pivotX = rx
    , pivotY = ry
    }



-- PART 24: LEFT-HAND 3-SLOT SECOND REDUCTION WHEEL SCREW (Fig. 26 · 012 539)


secondReductionScrewPart : Part
secondReductionScrewPart =
    let
        ( rx, ry ) =
            reductionXY

        rMajor =
            0.38

        rMinor =
            0.32

        rHead =
            1.15

        body =
            Revolve
                { x = rx
                , y = ry
                , z = 0
                , profile =
                    [ ( 0, 2.3 ) ]
                        ++ Machining.thread 2.35 3.2 rMinor rMajor 0.22
                        ++ [ ( rHead - 0.03, 3.2 )
                           , ( rHead, 3.23 )
                           , ( rHead, 3.4 )
                           , ( rHead - 0.04, 3.43 )
                           , ( rHead - 0.14, 3.44 )
                           , ( 0, 3.44 )
                           ]
                }

        -- Seiko's iconic THREE parallel slots signifying a left-hand thread (manual p. 4 & Seiko_7009A_ohne_Rotor.jpg!)
        slotAt dy =
            let
                a =
                    Layout.orientation + degrees 17
            in
            Machining.driverSlot ( rx - dy * sin a, ry + dy * cos a ) a { radius = rHead, width = 0.214, face = 3.44, floor = 3.262 }

        solid =
            Cut body [ slotAt -0.46, slotAt 0, slotAt 0.46 ]
    in
    { id = "second-reduction-screw"
    , reference = "012 539"
    , name = "Second reduction screw (3-slot LH)"
    , catalogueStep = 26
    , material = HardenedSteel
    , solid = solid
    , datums = [ Axis "screw-012539" ( rx, ry, 0 ) ( 0, 0, 1 ), Plane "clamp-face" 3.2 ]
    , dimensions =
        [ ( "Head diameter", Measured (2 * rHead) 0.08 (TeardownPhoto "Wide 3-parallel-slot left-hand head on Seiko_7009A_ohne_Rotor.jpg") )
        , ( "Head top height", Inferred 3.44 "0.84 mm vertical clearance beneath 509 069 oscillating weight" )
        ]
    , color = 0x006A85B0
    , pivotX = rx
    , pivotY = ry
    }



-- PART 25: OSCILLATING WEIGHT WITH 5-BALL BEARING & 55T PINION (Fig. 25 · 509 069)


track : Float
track =
    2.03


ballRadius : Float
ballRadius =
    0.195



-- For a fixed inner race, the rolling centre moves at half the
-- tangential speed of the outer contact, at the smaller track radius.


cageTravel : Float -> Float
cageTravel rotation =
    rotation * (track + ballRadius) / (2 * track)


rotorInnerFloor =
    4.22


rotorOuterFloor =
    4.115


oscillatingWeightPart : Part
oscillatingWeightPart =
    let
        pAuto =
            Train.pitch Train.automatic

        pitchR =
            pAuto.wheel * scaleMm

        ( ax, ay ) =
            autoXY

        lineAngle =
            atan2 ay ax

        -- 55-tooth steel rotor pinion on underside meshing 1:1 with 511 002 at z = 3.24..3.44 mm!
        rotorPinion =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = lineAngle + 0.5 * tau / toFloat Train.automatic.wheel
                , solid =
                    Prism
                        { outline = Cycloid.cadOutline Train.automatic.wheel Train.automatic.pinion pitchR
                        , holes = [ circlePath 96 2.235 ]
                        , zMin = 3.24
                        , height = 0.2
                        }
                }

        outerRace =
            Paint 0x00333843
                (Revolve
                    { x = 0
                    , y = 0
                    , z = 0
                    , profile =
                        [ ( 2.235, 3.44 ), ( 2.59, 3.44 ), ( 2.59, 4.46 ), ( 2.56, 4.5 ), ( 2.51, 4.5 ), ( 2.49, 4.466 ), ( 2.29, 4.466 ), ( 2.27, 4.5 ), ( 2.215, 4.5 ), ( 2.155, 4.46 ), ( 2.155, 4.403 ), ( 2.235, 4.365 ) ]
                    }
                )

        innerRace =
            Revolve
                { x = 0
                , y = 0
                , z = 0
                , profile =
                    [ ( 0.72, 3.22 ), ( 0.76, 3.18 ), ( 1.77, 3.18 ), ( 1.825, 3.235 ), ( 1.825, 4.405 ), ( 1.885, 4.46 ), ( 1.885, 4.5 ), ( 0.76, 4.5 ), ( 0.72, 4.46 ) ]
                }

        bearingBalls =
            let
                ballProfile =
                    List.range 0 20
                        |> List.map
                            (\k ->
                                let
                                    t =
                                        -pi / 2 + pi * toFloat k / 20
                                in
                                ( max 0 (ballRadius * cos t), 4.205 + ballRadius * sin t )
                            )
            in
            List.range 0 4
                |> List.map
                    (\i ->
                        let
                            a =
                                tau * toFloat i / 5
                        in
                        Member 25 "bearing-balls" (Paint 0x00E4E8F0 (Revolve { x = track * cos a, y = track * sin a, z = 0, profile = ballProfile }))
                    )

        -- Traced from the installed rotor in the assembled-back photograph,
        -- scaled to its hub and outer diameter.
        sectorEdge =
            degrees -33

        neck =
            degrees -27.5

        shoulder =
            curve (polar 4.56 neck) ( 3.93, -2.32 ) ( 3.86, -2.5 ) ( 3.9, -2.78 )
                ++ List.drop 1 (curve ( 3.9, -2.78 ) ( 3.94, -3.08 ) ( 4.06, -3.2 ) ( 4.38, -3.32 ))
                ++ curve ( 7.2, -4.37 ) ( 7.75, -4.56 ) ( 8.05, -4.42 ) ( 8.42, -4.44 )
                ++ List.drop 1 (curve ( 8.42, -4.44 ) ( 9.2, -4.5 ) ( 9.62, -5.12 ) (polar 10.68 sectorEdge))

        webOutline =
            shoulder
                ++ arc 13.12 sectorEdge (-pi - sectorEdge) 88
                ++ List.map (\( x, y ) -> ( -x, y )) (List.reverse shoulder)
                ++ (arc 4.56 (pi - neck) neck 78 |> List.drop 1 |> List.take 77)

        windowCutout =
            let
                left =
                    degrees -109.5

                right =
                    degrees -70.5

                cap a offset =
                    let
                        ( x, y ) =
                            polar 5.27 a
                    in
                    shift x y (arc 0.63 (a + offset) (a + offset + pi) 18) |> List.drop 1 |> List.take 17
            in
            arc 5.9 left right 30 ++ cap right 0 ++ arc 4.64 right left 30 ++ cap left pi

        rotorWeb =
            Prism { outline = webOutline, holes = [ circlePath 120 2.592, windowCutout, translatePath ( 6, -4.84 ) (circlePath 32 0.39) ], zMin = 4.28, height = 0.2 }

        -- The movement-side band starts inside the rivet circle. Its
        -- deeper outer land passes outside the regulator and endstone.
        underweight =
            let
                blank =
                    Revolve
                        { x = 0
                        , y = 0
                        , z = 0
                        , profile =
                            [ ( 8.67, 4.28 )
                            , ( 8.72, rotorInnerFloor )
                            , ( 10.79, rotorInnerFloor )
                            , ( 10.88, 4.264 )
                            , ( 11.03, 4.264 )
                            , ( 11.16, rotorOuterFloor )
                            , ( 12.21, rotorOuterFloor )
                            , ( 12.31, 4.198 )
                            , ( 12.49, 4.198 )
                            , ( 12.59, rotorOuterFloor )
                            , ( 13.39, rotorOuterFloor )
                            , ( 13.45, 4.175 )
                            , ( 13.45, 4.79 )
                            , ( 13.4, 4.84 )
                            , ( 12.46, 4.84 )
                            , ( 12.4, 4.815 )
                            , ( 10.74, 4.815 )
                            , ( 10.68, 4.755 )
                            , ( 10.68, 4.48 )
                            , ( 13.13, 4.48 )
                            , ( 13.13, 4.28 )
                            ]
                        }

                trim =
                    Prism { outline = ( 0, 0 ) :: arc 16 (degrees -32.5) (degrees 212.5) 14, holes = [], zMin = 4, height = 1 }
            in
            Member 25 "weight" (Paint 0x00BEAF90 (Cut blank [ trim ]))

        rivet ( x, y ) =
            Paint 0x00DCDCDC (Revolve { x = x, y = y, z = 4.48, profile = [ ( 0, 0 ), ( 0.25, 0 ), ( 0.25, 0.025 ), ( 0.19, 0.06 ), ( 0.115, 0.06 ), ( 0.084, 0.04 ), ( 0, 0.04 ) ] })

        cage =
            Member 25 "bearing-cage" (Paint 0x00333843 (Machining.bevelRing ( 0, 0 ) 3.49 1.85 2.21 0.51 0.022))

        boss =
            let
                hub =
                    Revolve
                        { x = 0
                        , y = 0
                        , z = 0
                        , profile =
                            [ ( 0.265, 4.5 )
                            , ( 1.91, 4.5 )
                            , ( 1.94, 4.53 )
                            , ( 1.94, 4.675 )
                            , ( 1.9, 4.715 )
                            , ( 1.86, 4.73 )
                            , ( 0.734, 4.73 )
                            , ( 0.695, 4.718 )
                            , ( 0.65, 4.658 )
                            , ( 0.62, 4.642 )
                            , ( 0.48, 4.642 )
                            , ( 0.428, 4.682 )
                            , ( 0.385, 4.682 )
                            , ( 0.31, 4.627 )
                            , ( 0.265, 4.535 )
                            ]
                        }

                slot direction =
                    let
                        a =
                            Layout.orientation - degrees 66
                    in
                    Machining.driverSlot (polar (direction * 1.39) a) a { radius = 0.625, width = 0.21, face = 4.73, floor = 4.598 }
            in
            Member 25 "bearing-head" (Paint 0x00D3D4D8 (Cut hub [ slot 1, slot -1 ]))

        solid =
            Fuse
                ([ rotorPinion
                 , outerRace
                 , Member 25 "bearing-core" innerRace
                 , cage
                 , boss
                 , rotorWeb
                 , underweight
                 , rivet ( -6.97, -7 )
                 , rivet ( 6.97, -7 )
                 , rivet ( 0, -9.9 )
                 ]
                    ++ bearingBalls
                )
    in
    { id = "oscillating-weight"
    , reference = "509 069"
    , name = "Oscillating weight (5-ball bearing)"
    , catalogueStep = 25
    , material = HardenedSteel
    , solid = solid
    , datums =
        [ Axis "rotor-bearing" ( 0, 0, 0 ) ( 0, 0, 1 )
        , Plane "rotor-underside" rotorOuterFloor
        , Plane "web-underside" 4.28
        , Plane "movement-top-plane" 4.84
        ]
    , dimensions =
        [ ( "Movement overall height", Inferred 4.84 "Measured in the model from the dial seat; catalogue ceiling 4.90 mm" )
        , ( "Underside weight inner radius", Inferred 8.67 "Inner arc scaled to the rotor OD on Seiko_7009A_Rotor.jpg" )
        , ( "Underside projection", Estimated (4.28 - rotorOuterFloor) "Stepped to clear the balance cock" )
        , ( "Rotor outer diameter", Documented 26.9 (ServiceManual 1 "Fits cleanly inside 27.0 mm casing diameter") )
        , ( "Ball bearing complement", Documented 5 (TeardownPhoto "5-ball radial bearing visible on Seiko_7009A_Rotor.jpg") )
        , ( "Ball diameter", Estimated (2 * ballRadius) "Fitted to the visible race channel" )
        , ( "Ball track diameter", Inferred (2 * track) "Ratio to installed rotor hub in the back photograph" )
        , ( "Pinion tooth count", Documented 55 (TeardownPhoto "55T rotor pinion driving 55T first reduction wheel (1:1)") )
        ]
    , color = 0x00B4BAC4
    , pivotX = 0
    , pivotY = 0
    }



-- PART 25B: FIRST REDUCTION WHEEL HOLDER / SLIDING CLIP (Fig. 39 · 836 002)


firstReductionHolderPart : Part
firstReductionHolderPart =
    let
        ( ax, ay ) =
            autoXY

        thickness =
            0.06

        -- The arms narrow towards the ends of the crescent, but the two
        -- seating arcs stay concentric with the arbor groove.
        jaw =
            let
                segment a b c d =
                    curve a b c d |> List.drop 1

                lip =
                    polar 1.01 (degrees 158)

                throat =
                    polar 0.142 (degrees 136)

                heel =
                    polar 0.142 (degrees 70)

                horn =
                    polar 0.65 (degrees 55)
            in
            segment lip ( -0.957, 0.327 ) ( -0.932, 0.299 ) ( -0.876, 0.3 )
                ++ segment ( -0.876, 0.3 ) ( -0.532, 0.308 ) ( -0.235, 0.189 ) throat
                ++ List.drop 1 (arc 0.142 (degrees 136) (degrees 70) 16)
                ++ segment heel ( 0.124, 0.106 ) ( 0.361, 0.385 ) ( 0.323, 0.495 )
                ++ segment ( 0.323, 0.495 ) ( 0.311, 0.537 ) ( 0.337, 0.558 ) horn

        outline =
            arc 1.01 (degrees -158) (degrees 158) 96
                ++ jaw
                ++ (arc 0.65 (degrees 55) (degrees -55) 36 |> List.drop 1 |> List.take 35)
                ++ List.map (\( x, y ) -> ( x, -y )) (List.reverse jaw)

        solid =
            Transform
                { x = ax
                , y = ay
                , z = 0
                , rz = degrees -49
                , solid = Prism { outline = outline, holes = [], zMin = 2.2 - thickness, height = thickness }
                }
    in
    { id = "first-reduction-holder"
    , reference = "836 002"
    , name = "First reduction wheel holder (clip)"
    , catalogueStep = 39
    , material = HardenedSteel
    , solid = solid
    , datums = [ Axis "holder-center" ( ax, ay, 0 ) ( 0, 0, 1 ), Plane "holder-midplane" (2.2 - thickness / 2) ]
    , dimensions =
        [ ( "Clip thickness", Estimated thickness "Retains 511 002 & 831 001 beneath 112 143 train bridge" )
        , ( "Outer diameter", Inferred 2.02 "Scaled against the first reduction centre and fourth pivot on the 17jewels bridge underside" )
        ]
    , color = 0x008F98A6
    , pivotX = ax
    , pivotY = ay
    }



-- ALL 6 M3 AUTOMATIC MAGIC LEVER PARTS


parts : List Part
parts =
    [ firstReductionPart
    , firstReductionHolderPart
    , magicLever.part
    , secondReductionPart
    , secondReductionScrewPart
    , oscillatingWeightPart
    ]



-- M3 MATING & CLEARANCE RULES


rules : List MatingRule
rules =
    [ -- Bearings & running clearances
      { partA = "main-plate", partB = "first-reduction", kind = RunningClearance { minMm = 0.004, maxMm = 0.025 }, description = "Lower 511 002 pivot in lower 011 151 ruby jewel" }
    , { partA = "train-bridge", partB = "first-reduction", kind = RunningClearance { minMm = 0.004, maxMm = 0.025 }, description = "Upper 511 002 pivot in upper 011 162 ruby jewel" }
    , { partA = "train-bridge", partB = "second-reduction", kind = RunningClearance { minMm = 0.008, maxMm = 0.04 }, description = "514 002 bore running smoothly on pressed 013 197 tube" }
    , { partA = "first-reduction", partB = "magic-lever", kind = RunningClearance { minMm = 0.01, maxMm = 0.06 }, description = "831 001 eccentric eye riding on 511 002 eccentric cam" }

    -- Fixed mechanical joints
    , { partA = "train-bridge", partB = "second-reduction-screw", kind = FixedJoint, description = "012 539 3-slot left-hand screw threaded into 013 197 post" }
    , { partA = "train-bridge", partB = "oscillating-weight", kind = FixedJoint, description = "509 069 inner bearing race seated on 112 143 center post" }

    -- Automatic winding gear & pawl engagements
    , { partA = "oscillating-weight", partB = "first-reduction", kind = SlidingContact, description = "55T rotor pinion meshing 1:1 with 55T first reduction wheel" }
    , { partA = "magic-lever", partB = "second-reduction", kind = SlidingContact, description = "831 001 twin V-pawls engaging 120T sawtooth wheel" }
    , { partA = "second-reduction", partB = "ratchet-wheel", kind = SlidingContact, description = "15L second reduction pinion driving 62T ratchet wheel (4.13:1)" }

    -- Critical 360° rotor & automatic clearance checks
    , { partA = "oscillating-weight", partB = "balance-cock", kind = MustNotTouch { minClearanceMm = 0.08 }, description = "509 069 stepped rotor underside clears 171 022 balance cock" }
    , { partA = "oscillating-weight", partB = "balance-screw", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "509 069 outer weight clears 012 420 balance screw" }
    , { partA = "oscillating-weight", partB = "ratchet-screw", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "509 069 rotor clears 012 919 wide-brim ratchet screw" }
    , { partA = "oscillating-weight", partB = "second-reduction-screw", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "509 069 rotor clears 012 539 3-slot left-hand screw" }
    , { partA = "oscillating-weight", partB = "magic-lever", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "509 069 rotor pinion & bearing clear 831 001 Magic Lever" }
    , { partA = "train-bridge", partB = "magic-lever", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "831 001 Magic Lever reciprocates freely above 112 143 bridge" }
    , { partA = "second-reduction", partB = "second-reduction-screw", kind = MustNotTouch { minClearanceMm = 0.015 }, description = "012 539 retains 514 002 with 0.02 mm axial endshake" }
    , { partA = "first-reduction", partB = "balance-cock", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "511 002 tooth ring clears the scalloped edge of 171 022" }
    , { partA = "first-reduction", partB = "balance-complete", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "511 002 clears swinging balance wheel rim" }
    , { partA = "first-reduction-holder", partB = "first-reduction", kind = MustNotTouch { minClearanceMm = 0.03 }, description = "836 002 retaining clip clears rotating 511 002 arbor" }
    , { partA = "first-reduction-holder", partB = "train-bridge", kind = MustNotTouch { minClearanceMm = 0.02 }, description = "836 002 clip seats cleanly beneath 112 143 underside" }
    ]



-- The rotor's own clearances are swept through a full turn by the kernel.


measuredChecks : List MeasuredCheck
measuredChecks =
    [ { id = "pawl-bridge-z", name = "Magic Lever to 112 143 train bridge clearance", measure = Gap "magic-lever" "train-bridge", minMm = 0.1, maxMm = 0.6, provenance = "Estimated", note = "Twin pawls clear train bridge screws (2.82 mm) cleanly" }
    , { id = "red2-endshake", name = "514 002 second reduction axial endshake", measure = Gap "second-reduction" "second-reduction-screw", minMm = 0.01, maxMm = 0.08, provenance = "Inferred", note = "012 539 retains 514 002 on 013 197 without binding" }
    ]
