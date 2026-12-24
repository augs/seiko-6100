module TrainSubsystem exposing (centerPin1XY, centerPin2XY, centerScrewPos, clickAbutment, diafixAssembly, fourthUnderside, locator, locatorRadius, measuredChecks, parts, ratchetTeeth, rules, stackChecks, trainScrewPositions)

import BridgeSurvey
import Cad exposing (..)
import CadFrame exposing (backMm, barrelXY, congeArc, crownXY, escXY, roundedRect, sampleEvery, scaleMm, scalePath, thirdXY, toMm, translatePath)
import Click
import Cycloid
import Geometry exposing (Path, Point, eased, polar, rotatePoint, tau)
import HandFit
import Layout
import Machining
import Mainspring
import PlateDeck
import Plates
import Train
import Wheel



-- The barrel gear and drum floor sit just above the center wheel rim.


barrelGearZ : Float
barrelGearZ =
    0.96


centerRimZ : Float
centerRimZ =
    0.76


centerRimHeight : Float
centerRimHeight =
    0.15


centerScrewPos : Point
centerScrewPos =
    backMm 305 559


centerPin1XY : Point
centerPin1XY =
    backMm 215 484


centerPin2XY : Point
centerPin2XY =
    backMm 403 622


locator =
    backMm 543 139


locatorRadius =
    0.605


trainScrewPositions : List Point
trainScrewPositions =
    [ locator, backMm 108 476, backMm 285 678 ]



-- GEOMETRY HELPERS
-- Half a pitch, from the tooth crown to the bottom of the gullet.
-- The click locks against a pinion-driven tooth, not a separate saw.


ratchetOutline : Int -> Float -> Path
ratchetOutline teeth outer =
    let
        step =
            tau / toFloat teeth

        flank =
            [ ( 0.09, 0.008 )
            , ( 0.17, 0.036 )
            , ( 0.222, 0.08 )
            , ( 0.245, 0.13 )
            , ( 0.27, 0.255 )
            , ( 0.31, 0.308 )
            , ( 0.39, 0.34 )
            ]

        profile =
            [ ( 0, 0 ) ]
                ++ flank
                ++ [ ( 0.5, 0.35 ) ]
                ++ List.map (\( u, d ) -> ( 1 - u, d )) (List.reverse flank)

        tooth i =
            List.map (\( u, d ) -> polar (outer - d) ((toFloat i + 0.33 + u) * step)) profile
    in
    List.concatMap tooth (List.range 0 (teeth - 1))


crossings : Int -> Float -> List Path
crossings count radius =
    List.range 0 (count - 1)
        |> List.map (\i -> Wheel.window radius count (tau * toFloat i / toFloat count) |> sampleEvery 2)


holeJewelSolid : Bool -> Point -> Float -> Float -> Float -> Float -> Solid
holeJewelSolid lowerCup ( x, y ) zBase outerR boreR height =
    let
        oliveR =
            boreR + 0.008

        sinkR =
            outerR * 0.68

        zMid =
            zBase + height * 0.42

        zTop =
            zBase + height

        zSink =
            zBase + height * 0.68
    in
    Paint 0x00E84B8A
        (Revolve
            { x = x
            , y = y
            , z = 0
            , profile =
                [ ( oliveR
                  , if lowerCup then
                        zBase + 0.047

                    else
                        zBase
                  )
                , ( boreR, zMid )
                , ( oliveR, zSink )
                , ( sinkR, zTop )
                , ( outerR - 0.02, zTop )
                , ( outerR, zTop - 0.025 )
                , ( outerR, zBase + 0.02 )
                , ( outerR - 0.02, zBase )
                ]
                    ++ (if lowerCup then
                            [ ( outerR * 0.62, zBase ), ( outerR * 0.55, zBase + 0.02 ), ( oliveR + 0.03, zBase + 0.038 ) ]

                        else
                            []
                       )
            }
        )


{-| Seiko Diafix cap jewel (011 206) and brass diamond retainer spring (015 113)
used on the upper and lower bearings of the third and escape wheels in the
21-jewel Seiko 6100A.
-}
diafixAssembly : Point -> Float -> Float -> Float -> Float -> Float -> Float -> Bool -> List Solid
diafixAssembly ( x, y ) zFlat capR clipLen clipWid clipH orientation isUpper =
    let
        dir =
            if isUpper then
                1

            else
                -1

        capThick =
            0.095

        capProfile =
            [ ( 0, zFlat )
            , ( capR, zFlat )
            , ( capR, zFlat + dir * 0.025 )
            , ( capR * 0.85, zFlat + dir * 0.068 )
            , ( capR * 0.52, zFlat + dir * 0.088 )
            , ( 0, zFlat + dir * capThick )
            ]

        capJewel =
            Paint 0x00E84B8A
                (Revolve
                    { x = x
                    , y = y
                    , z = 0
                    , profile =
                        if isUpper then
                            capProfile

                        else
                            List.reverse capProfile
                    }
                )

        -- Characteristic Seiko Diafix elongated diamond clip with circular ruby aperture.
        l =
            clipLen

        w =
            clipWid

        diamondOutline =
            [ ( l, 0 )
            , ( l * 0.92, w * 0.22 )
            , ( l * 0.52, w * 0.55 )
            , ( l * 0.24, w * 0.92 )
            , ( 0, w )
            , ( -l * 0.24, w * 0.92 )
            , ( -l * 0.52, w * 0.55 )
            , ( -l * 0.92, w * 0.22 )
            , ( -l, 0 )
            , ( -l * 0.92, -w * 0.22 )
            , ( -l * 0.52, -w * 0.55 )
            , ( -l * 0.24, -w * 0.92 )
            , ( 0, -w )
            , ( l * 0.24, -w * 0.92 )
            , ( l * 0.52, -w * 0.55 )
            , ( l * 0.92, -w * 0.22 )
            ]

        aperture =
            List.range 0 23
                |> List.map (\i -> polar (capR * 0.62) (tau * toFloat i / 24))

        clipZMin =
            if isUpper then
                zFlat + capThick

            else
                zFlat - capThick - clipH

        brassClip =
            Paint 0x00D8A648
                (Transform
                    { x = x
                    , y = y
                    , z = 0
                    , rz = orientation
                    , solid = Prism { outline = diamondOutline, holes = [ aperture ], zMin = clipZMin, height = clipH }
                    }
                )
    in
    [ capJewel, brassClip ]



-- PART 10: MAINSPRING BARREL COMPLETE (Fig. 44 · 201 024)


barrelCompletePart : Part
barrelCompletePart =
    let
        ( bx, by ) =
            barrelXY

        p =
            Train.pitch Train.barrel

        pitchR =
            p.wheel * scaleMm

        spec =
            Mainspring.seiko6100

        phys =
            Mainspring.compute spec (Mainspring.reserveSeconds spec * 0.75)

        rInnerWall =
            Mainspring.barrelInnerRadiusMm spec

        rArborHub =
            spec.arborDiameterMm / 2

        -- 84-tooth brass gear flange at bottom of barrel (z = 0.96..1.18 mm, meshes with center 12L pinion!)
        gearFlange =
            Paint 0x00DFB054
                (Cut (Prism { outline = Cycloid.cadOutline Train.barrel.wheel Train.barrel.pinion pitchR, holes = [], zMin = barrelGearZ, height = 0.22 })
                    [ Cylinder { x = 0, y = 0, zMin = 0.92, radius = rInnerWall, height = 0.32, bore = 0 } ]
                )

        -- Golden brass barrel drum wall & floor (Ø 9.50 mm exact inner cavity!) + brushed steel snap-in lid (z = 0.96..2.00 mm)
        drumWall =
            Member 44 "drum-wall" (Paint 0x00E8AE50 (Machining.bevelRing ( 0, 0 ) 1.18 rInnerWall 5.48 0.82 0.042))

        drumFloor =
            Cylinder { x = 0, y = 0, zMin = barrelGearZ, radius = rInnerWall, height = 0.08, bore = 0.92 }

        drumLid =
            Revolve
                { x = 0
                , y = 0
                , z = 0
                , profile =
                    [ ( 0.92, 1.93 )
                    , ( rInnerWall, 1.93 )
                    , ( rInnerWall, 1.975 )
                    , ( rInnerWall - 0.06, 2 )
                    , ( 1.22, 2 )
                    , ( 1.15, 1.975 )
                    , ( 0.96, 1.975 )
                    , ( 0.92, 1.955 )
                    ]
                }

        -- Spread the rise over the inner coil, with zero slope at both
        -- ends. Only the hub has a sharp shoulder at the tail.
        rise =
            degrees 165

        relief angle =
            0.14 * (1 - eased (angle / rise))

        hookBase =
            rArborHub - relief 0.38

        shoulder =
            let
                station i =
                    let
                        a =
                            -0.391 + (rise + 0.011) * toFloat i / 96
                    in
                    polar (rArborHub - relief (a + 0.38) - 0.003) a
            in
            Prism
                { outline = List.map station (List.range 0 96) ++ Geometry.arc (rArborHub + 0.16) (rise - 0.38) -0.391 24
                , holes = []
                , zMin = 1.02
                , height = 0.92
                }

        coiledSpring =
            let
                packing =
                    Mainspring.pack spec 0.75

                sweep =
                    packing.turns * tau

                count =
                    ceiling (sweep * 4)

                flank sign u =
                    let
                        end =
                            clamp 0 1 (1 + 2 * (u - 1) * packing.turns)

                        ease =
                            end * end * (3 - 2 * end)

                        radius =
                            Mainspring.packRadius packing (u * packing.turns) - relief (u * sweep)

                        half =
                            spec.thicknessMm / 2 + 0.025 * ease
                    in
                    polar (radius + sign * half) (u * sweep - 0.38)

                stations =
                    List.map (\i -> toFloat i / (3 * toFloat count)) (List.range 0 35)
                        ++ List.map (\i -> toFloat i / toFloat count) (List.range 12 count)
            in
            Paint 0x003D5E96
                (Cut (Ribbon { outer = List.map (flank 1) stations, inner = List.map (flank -1) stations, zMin = 1.06, height = 0.85 })
                    [ AlongX 1.485 (Prism { outline = roundedRect 4 0.47 0.326 0.06, holes = [], zMin = hookBase - 0.05, height = 0.205 }) ]
                )

        -- Turned hardened steel barrel arbor (Ø 3.20 mm central hub = R_b / 3, integral inner spring hook, square upper ratchet drive!)
        arbor =
            Revolve
                { x = 0
                , y = 0
                , z = 0
                , profile =
                    [ ( 0, 0.56 )
                    , ( 0.44, 0.56 )
                    , ( 0.48, 0.58 )
                    , ( 0.48, 0.98 )
                    , ( 0.9, 0.98 )
                    , ( 0.9, 1.04 )
                    , ( rArborHub, 1.04 )
                    , ( rArborHub, 1.92 )
                    , ( 0.9, 1.92 )
                    , ( 0.9, 2.0 )
                    , ( 0.58, 2.0 )
                    , ( 0.58, 2.66 )
                    , ( 0, 2.66 )
                    ]
                }

        -- Integral radial inner spring hook (snag) on the Ø 3.20 mm arbor hub catching the spring's inner eye
        arborHook =
            Prism
                { outline = [ ( hookBase - 0.065, -0.09 ), ( hookBase + 0.091, -0.116 ), ( hookBase + 0.135, -0.145 ), ( hookBase + 0.135, -0.045 ), ( hookBase + 0.074, 0.106 ), ( hookBase - 0.065, 0.13 ) ]
                , holes = []
                , zMin = 1.315
                , height = 0.34
                }

        -- Machined square ratchet drive (0.76 × 0.76 mm) positively locking 285 613 ratchet wheel
        arborSquare =
            Prism
                { outline = roundedRect 4 0.76 0.76 0.05
                , holes = []
                , zMin = 2.65
                , height = 0.25
                }

        -- Tapped internal bore in top of barrel arbor for 022 380 ratchet wheel screw
        arborScrewHole =
            Cylinder { x = 0, y = 0, zMin = 2.18, radius = 0.3, height = 0.78, bore = 0 }

        solid =
            Transform
                { x = bx
                , y = by
                , z = 0
                , rz = Train.mesh Train.barrel 0
                , solid = Fuse [ gearFlange, drumWall, Paint 0x00DFB054 drumFloor, Member 44 "cover" (Paint 0x00EBC376 drumLid), Member 44 "mainspring" coiledSpring, Member 44 "arbor" (Cut (Fuse [ Cut arbor [ shoulder ], arborSquare, arborHook ]) [ arborScrewHole ]) ]
                }
    in
    { id = "barrel-complete"
    , reference = "205 617"
    , name = "Mainspring barrel complete (84T · 0401525)"
    , catalogueStep = 44
    , material = HardenedSteel
    , solid = solid
    , datums =
        [ Axis "barrel-arbor" ( bx, by, 0 ) ( 0, 0, 1 )
        , Plane "barrel-gear-midplane" 1.07
        , Plane "barrel-lid-top" 2.0
        ]
    , dimensions =
        [ ( "Barrel tooth count", Documented 84 (PublishedSpec "Seiko 61A 84-tooth drum meshing 12-leaf center pinion (7:1)") )
        , ( "Barrel inner cavity Ø", Documented spec.barrelInnerDiameterMm (PublishedSpec "Seiko 6100A / 61A barrel inner Ø 9.50 mm") )
        , ( "Mainspring 0401525 (h × t × L)", Documented spec.lengthMm (PublishedSpec "1.10 × 0.12 × 320 mm fixed tongue end, E = 220 GPa") )
        , ( "Spring end shoulder", Estimated (relief 0) "Radial stop behind the captive inner end; the hook enters the punched eye" )
        , ( "Arbor hub Ø (with hook)", Inferred spec.arborDiameterMm "Ø 3.20 mm hub with radial snag & square ratchet drive" )
        , ( "Plateau torque (0401525)", Inferred phys.plateauTorqueMNm "Euler-Bernoulli strip bending torque (mN·m) with fixed tongue end" )
        , ( "Usable reserve (manual wind)", Inferred phys.reserveHours "Derived from 5.92 usable turns × 7 h/turn (84:12 ratio)" )
        ]
    , color = 0x00A7AEB8
    , pivotX = bx
    , pivotY = by
    }



-- PART 11: CENTER WHEEL AND PINION (Fig. 49 · 224 613)


centerWheelPart : Part
centerWheelPart =
    let
        pCenter =
            Train.pitch Train.center

        wheelPitchR =
            pCenter.wheel * scaleMm

        pBar =
            Train.pitch Train.barrel

        pinPitchR =
            pBar.pinion * scaleMm

        -- 80-tooth 5-spoke brass center wheel sitting in the deep center recess (z = 0.76..0.91 mm, below barrel!)
        wheel =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = 0
                , solid =
                    Prism
                        { outline = Cycloid.cadOutline Train.center.wheel Train.center.pinion wheelPitchR
                        , holes = crossings 5 wheelPitchR
                        , zMin = centerRimZ
                        , height = centerRimHeight
                        }
                }

        -- 12-leaf steel center pinion phased via Train.mesh to barrel 84T gear!
        pinion =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = Train.mesh Train.barrel (Train.mesh Train.barrel 0)
                , solid =
                    Prism
                        { outline = Cycloid.cadOutline Train.barrel.pinion Train.barrel.wheel pinPitchR
                        , holes = []
                        , zMin = barrelGearZ
                        , height = 0.24
                        }
                }

        -- Hollow steel center wheel arbor (bore R = 0.15 mm allows fourth wheel sweep-seconds shaft R = 0.095 mm!)
        arbor =
            Revolve
                { x = 0
                , y = 0
                , z = 0
                , profile =
                    [ ( 0.15, 0.5 )
                    , ( 0.27, 0.5 )
                    , ( 0.27, 0.76 )
                    , ( 0.42, 0.76 )
                    , ( 0.42, 1.28 )
                    , ( 0.235, 1.28 )
                    , ( 0.235, 1.5 )
                    , ( 0.15, 1.5 )
                    ]
                }

        -- Cut hollow bore right through wheel & pinion so fourth wheel shaft runs cleanly through!
        centerBore =
            Cylinder { x = 0, y = 0, zMin = 0.45, radius = 0.15, height = 1.15, bore = 0 }

        solid =
            Cut (Fuse [ wheel, pinion, arbor ]) [ centerBore ]
    in
    { id = "center-wheel"
    , reference = "224 613"
    , name = "Center wheel and pinion (80T / 12L)"
    , catalogueStep = 49
    , material = GlucydurBrass
    , solid = solid
    , datums =
        [ Axis "center-arbor" ( 0, 0, 0 ) ( 0, 0, 1 )
        , Plane "center-wheel-midplane" 0.86
        , Plane "center-pinion-midplane" 1.14
        ]
    , dimensions =
        [ ( "Wheel tooth count", Documented 80 (PublishedSpec "Seiko 61A 80T 5-spoke brass wheel") )
        , ( "Pinion leaf count", Documented 12 (PublishedSpec "84:12 = 7:1 barrel-to-center ratio") )
        , ( "Hollow sweep-seconds bore Ø", Estimated 0.3 "Passes Ø 0.19 mm fourth wheel seconds shaft with 0.055 mm clearance" )
        , ( "Upper journal Ø", Estimated 0.47 "Runs in 122 612 center cock jewel (Ø 0.50 mm bore)" )
        ]
    , color = 0x006F665B
    , pivotX = 0
    , pivotY = 0
    }



-- PART 12: CENTER WHEEL COCK (Fig. 48 · 122 004)


centerCockPart : Part
centerCockPart =
    let
        ( sx, sy ) =
            centerScrewPos

        ( p1x, p1y ) =
            centerPin1XY

        ( p2x, p2y ) =
            centerPin2XY

        ( tx, ty ) =
            thirdXY

        -- Real Seiko 122 004 boomerang/triangular plate silhouette from Plates.centerOutline
        outline =
            Plates.centerOutline
                |> scalePath scaleMm

        web =
            Prism { outline = outline, holes = [], zMin = 1.32, height = 0.2 }

        -- Two mounting feet seating on main plate datum z = 1.00 mm around the steady pins & screw
        foot1 =
            Cylinder { x = p1x, y = p1y, zMin = 1.0, radius = 0.52, height = 0.34, bore = 0 }

        foot2 =
            Cylinder { x = p2x, y = p2y, zMin = 1.0, radius = 0.52, height = 0.34, bore = 0 }

        screwFoot =
            Cylinder { x = sx, y = sy, zMin = 1.0, radius = 0.62, height = 0.34, bore = 0 }

        -- Clearances: center jewel seat, third-wheel arbor pass-through bore, screw bore
        centerSeat =
            Cylinder { x = 0, y = 0, zMin = 1.28, radius = 0.44, height = 0.3, bore = 0 }

        thirdClear =
            Cylinder { x = tx, y = ty, zMin = 1.28, radius = 0.42, height = 0.3, bore = 0 }

        screwClear =
            Cylinder { x = sx, y = sy, zMin = 0.95, radius = 0.42, height = 0.65, bore = 0 }

        body =
            Cut (Fuse [ web, foot1, foot2, screwFoot ])
                [ centerSeat
                , thirdClear
                , screwClear
                , Cylinder { x = p1x, y = p1y, zMin = 0.98, radius = 0.32, height = 0.58, bore = 0 }
                , Cylinder { x = p2x, y = p2y, zMin = 0.98, radius = 0.29, height = 0.58, bore = 0 }
                , Machining.spotface ( 0, 0 ) 1.52 0.67 0.035
                , Machining.spotface centerScrewPos 1.52 0.55 0.025
                ]

        -- Pressed upper center wheel ruby jewel (bore R = 0.250 mm around center journal R = 0.235 mm -> 15 µm clearance!)
        upperCenterJewel =
            holeJewelSolid False ( 0, 0 ) 1.33 0.44 0.25 0.18

        solid =
            Fuse [ body, upperCenterJewel ]
    in
    { id = "center-cock"
    , reference = "122 612"
    , name = "Center wheel cock"
    , catalogueStep = 48
    , material = NickelSilver
    , solid = solid
    , datums =
        [ Plane "seating-plane" 1.0
        , Plane "top-plane" 1.52
        , Axis "upper-center-jewel" ( 0, 0, 0 ) ( 0, 0, 1 )
        ]
    , dimensions =
        [ ( "Cock web thickness", Estimated 0.2 "Sits between center wheel (0.94 mm) and third wheel (1.72 mm)" )
        , ( "Upper center jewel bore Ø", Inferred 0.5 "0.015 mm radial clearance on center arbor journal" )
        , ( "Third-wheel clearance bore Ø", Inferred 0.84 "Third arbor passes cleanly up to third wheel blade" )
        ]
    , color = 0x009AA3B0
    , pivotX = 0
    , pivotY = 0
    }



-- PART 13: CENTER WHEEL COCK SCREW (012 424)


centerScrewPart : Part
centerScrewPart =
    let
        ( sx, sy ) =
            centerScrewPos

        rHead =
            0.56

        body =
            Revolve
                { x = sx
                , y = sy
                , z = 0
                , profile =
                    Machining.screwMeridian
                        { zTip = 0.751, zClamp = 1.52, zTop = 1.591, rMajor = 0.3, rMinor = 0.246, pitch = 0.14, rHead = rHead, chamfer = 0.014 }
                }

        slotCut =
            Machining.driverSlot centerScrewPos 0 { radius = rHead, width = 0.31 * rHead, face = 1.591, floor = 1.538 }
    in
    { id = "center-screw"
    , reference = "022 351"
    , name = "Center wheel cock screw"
    , catalogueStep = 47
    , material = HardenedSteel
    , solid = Cut body [ slotCut ]
    , datums = [ Axis "center-screw" ( sx, sy, 0 ) ( 0, 0, 1 ), Plane "clamp-face" 1.52 ]
    , dimensions =
        [ ( "Nominal thread Ø", Estimated 0.6 "Shared 012 424 thread envelope" )
        , ( "Head top height", Inferred 1.591 "Shoulder seated on center cock" )
        ]
    , color = 0x006581AC
    , pivotX = sx
    , pivotY = sy
    }



-- PART 14: THIRD WHEEL AND PINION (Fig. 45 · 231 006)


thirdWheelPart : Part
thirdWheelPart =
    let
        ( tx, ty ) =
            thirdXY

        pThird =
            Train.pitch Train.third

        wheelPitchR =
            pThird.wheel * scaleMm

        pCenter =
            Train.pitch Train.center

        pinPitchR =
            pCenter.pinion * scaleMm

        -- 60-tooth 4-spoke brass third wheel (z = 1.72..1.86 mm, above center cock & escape blade!)
        wheel =
            Prism
                { outline = Cycloid.cadOutline Train.third.wheel Train.third.pinion wheelPitchR
                , holes = crossings 4 wheelPitchR
                , zMin = 1.72
                , height = 0.14
                }

        -- 10-leaf steel third pinion (z = 0.76..0.98 mm, meshes directly with 80T center wheel!)
        pinion =
            Prism
                { outline = Cycloid.cadOutline Train.center.pinion Train.center.wheel pinPitchR
                , holes = []
                , zMin = 0.76
                , height = 0.22
                }

        -- Straight cylindrical pivots (Ø 0.130 mm) with quarter-circle congé fillets
        rp =
            0.065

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
                           , ( 0.18, 1.66 )
                           , ( 0.28, 1.66 )
                           , ( 0.28, 1.9 )
                           , ( 0.16, 1.9 )
                           , ( 0.16, 2.2 )
                           ]
                        ++ congeArc 5 (rp + rf) 2.235 rf (pi / 2) pi
                        ++ [ ( rp, 2.45 )
                           , ( rp * 0.8, 2.458 )
                           , ( 0, 2.458 )
                           ]
                }

        solid =
            Transform { x = tx, y = ty, z = 0, rz = Train.mesh Train.center 0, solid = Fuse [ Cut wheel [ arbor ], Paint 0x00C6CEDB (Cut pinion [ arbor ]), Member 45 "pivot" (Paint 0x00D8DDE6 arbor) ] }
    in
    { id = "third-wheel"
    , reference = "231 617"
    , name = "Third wheel and pinion (60T / 10L)"
    , catalogueStep = 45
    , material = GlucydurBrass
    , solid = solid
    , datums =
        [ Axis "third-arbor" ( tx, ty, 0 ) ( 0, 0, 1 )
        , Plane "third-wheel-midplane" 1.79
        , Plane "third-pinion-midplane" 0.87
        ]
    , dimensions =
        [ ( "Wheel tooth count", Documented 60 (PublishedSpec "Seiko 61A 60T 4-spoke brass third wheel") )
        , ( "Pinion leaf count", Documented 10 (PublishedSpec "80:10 = 8:1 center-to-third ratio") )
        , ( "Straight pivot Ø", Estimated (2 * rp) "Straight cylindrical pivots with 0.035 mm congé fillets" )
        ]
    , color = 0x00B59B71
    , pivotX = tx
    , pivotY = ty
    }



-- PART 15: FOURTH WHEEL AND PINION (Fig. 43 · 241 613)


fourthUnderside : Float
fourthUnderside =
    2.08


fourthWheelPart : Part
fourthWheelPart =
    let
        f4 =
            Train.fourth 21600

        pFourth =
            Train.pitch f4

        wheelPitchR =
            pFourth.wheel * scaleMm

        pThird =
            Train.pitch Train.third

        pinPitchR =
            pThird.pinion * scaleMm

        -- 96-tooth five-spoke brass fourth wheel phased directly to the 8-leaf escape pinion at lockAngle!
        ( ex, ey ) =
            escXY

        escLine =
            atan2 ey ex

        wheelAngle =
            escLine + 0.5 * tau / toFloat f4.wheel

        wheel =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = wheelAngle
                , solid =
                    Prism
                        { outline = Cycloid.cadOutline f4.wheel f4.pinion wheelPitchR
                        , holes = crossings 5 wheelPitchR
                        , zMin = fourthUnderside
                        , height = 0.13
                        }
                }

        -- 8-leaf steel fourth pinion (z = 1.68..1.90 mm, meshes directly with 60T third wheel!)
        pinion =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = Train.mesh Train.third (Train.mesh Train.center 0)
                , solid =
                    Prism
                        { outline = Cycloid.cadOutline Train.third.pinion Train.third.wheel pinPitchR
                        , holes = []
                        , zMin = 1.68
                        , height = 0.22
                        }
                }

        -- Coaxial sweep-seconds arbor: long slender shaft (R = 0.095 mm) runs down through hollow center wheel bore (R = 0.15 mm!)
        rpUp =
            0.065

        rf =
            0.035

        arbor =
            Revolve
                { x = 0
                , y = 0
                , z = 0
                , profile =
                    [ ( 0, HandFit.seconds.tip )
                    , ( 0.079, HandFit.seconds.tip )
                    , ( HandFit.seconds.radius, HandFit.seconds.tip + 0.025 )
                    , ( 0.095, 1.56 )
                    , ( 0.18, 1.56 )
                    , ( 0.18, 1.98 )
                    , ( 0.28, 1.98 )
                    , ( 0.28, 2.21 )
                    , ( 0.16, 2.21 )
                    ]
                        ++ congeArc 5 (rpUp + rf) 2.245 rf (pi / 2) pi
                        ++ [ ( rpUp, 2.46 )
                           , ( rpUp * 0.8, 2.468 )
                           , ( 0, 2.468 )
                           ]
                }
    in
    { id = "fourth-wheel"
    , reference = "241 613"
    , name = "Fourth wheel and pinion (96T / 8L)"
    , catalogueStep = 43
    , material = GlucydurBrass
    , solid = Fuse [ Cut wheel [ arbor ], Paint 0x00C6CEDB (Cut pinion [ arbor ]), Member 43 "pivot" (Paint 0x00D8DDE6 arbor) ]
    , datums =
        [ Axis "fourth-arbor" ( 0, 0, 0 ) ( 0, 0, 1 )
        , Plane "fourth-wheel-midplane" (fourthUnderside + 0.065)
        , Plane "fourth-pinion-midplane" 1.79
        ]
    , dimensions =
        [ ( "Wheel tooth count", Documented 96 (PublishedSpec "Seiko 61A 96T 5-spoke wheel driving 8L escape pinion (12:1)") )
        , ( "Crossings", Documented 5 (PublishedSpec "Five spokes on Seiko 61A fourth wheel") )
        , ( "Pinion leaf count", Documented 8 (PublishedSpec "60:8 = 7.5:1 third-to-fourth (8 × 7.5 = 60:1 minute-to-second)") )
        , ( "Sweep-seconds shaft Ø", Estimated 0.19 "Runs coaxially inside hollow Ø 0.30 mm center wheel bore" )
        , ( "Upper straight pivot Ø", Estimated (2 * rpUp) "Runs in train bridge upper fourth-wheel ruby jewel (011 306)" )
        ]
    , color = 0x00C5A87D
    , pivotX = 0
    , pivotY = 0
    }



-- PART 16: BARREL AND TRAIN WHEEL BRIDGE (Fig. 38 · 111 614 — manual-wind 21J with Diafix & captive crown wheel boss)


trainBridgePart : Part
trainBridgePart =
    let
        ( tx, ty ) =
            thirdXY

        ( ex, ey ) =
            escXY

        ( cx, cy ) =
            crownXY

        bridgeOutline =
            Plates.carrierOutline
                |> scalePath scaleMm

        wheelSlot =
            Plates.trainWindow |> scalePath scaleMm

        ( portX, portY ) =
            toMm (BridgeSurvey.register ( 72, 131 ))

        face =
            BridgeSurvey.faceZ

        seat =
            2.62

        web =
            Prism
                { outline = bridgeOutline
                , holes = [ wheelSlot, Plates.trainSlot |> scalePath scaleMm, translatePath ( portX, portY ) (Geometry.circle 0.617) ]
                , zMin = 2.26
                , height = face - 2.26
                }

        -- Clearances: barrel arbor bushing, fourth ruby seat, third/escape Diafix seats, 3 screw bores
        bore ( x, y ) r =
            Cylinder { x = x, y = y, zMin = 2.2, radius = r, height = face - 2.18, bore = 0 }

        recess center radius floor =
            Machining.spotface center face radius (face - floor)

        screwClear (( sx, sy ) as position) =
            Cylinder
                { x = sx
                , y = sy
                , zMin = 0.95
                , radius =
                    if position == locator then
                        locatorRadius + 0.025

                    else
                        0.42
                , height = face - 0.93
                , bore = 0
                }

        -- Integral captive steel bearing boss & retaining cap for the 34T crown wheel on 111 614
        crownBoss =
            Paint 0x008A95A6
                (Revolve
                    { x = cx
                    , y = cy
                    , z = 0
                    , profile =
                        [ ( 0, seat )
                        , ( 0.96, seat )
                        , ( 0.96, 2.93 )
                        , ( 1.24, 2.93 )
                        , ( 1.24, 2.99 )
                        , ( 1.18, 3.01 )
                        , ( 0.35, 3.01 )
                        , ( 0.3, 2.98 )
                        , ( 0, 2.98 )
                        ]
                    }
                )

        -- Relieve underside over the swinging balance rim rather than punching out the edge.
        ( balX, balY ) =
            toMm Layout.balance

        balanceRimClear =
            Cylinder { x = balX, y = balY, zMin = 2.18, radius = 5.05, height = 0.55, bore = 0 }

        undercut center radius =
            underside (BridgeSurvey.reversePoint center)
                [ ( 0, 2.2 ), ( radius + 0.1, 2.2 ), ( radius + 0.082, 2.26 ), ( radius, 2.31 ), ( 0, 2.31 ) ]

        underside ( x, y ) profile =
            Revolve { x = x, y = y, z = 0, profile = profile }

        leadIn p =
            if p == locator then
                underside p [ ( 0.6, 2.22 ), ( 0.74, 2.22 ), ( 0.72, 2.26 ), ( 0.63, 2.32 ), ( 0.6, 2.32 ) ]

            else
                underside p [ ( 0.4, 2.22 ), ( 0.66, 2.22 ), ( 0.64, 2.26 ), ( 0.57, 2.299 ), ( 0.42, 2.299 ), ( 0.4, 2.303 ) ]

        body =
            Cut web
                ([ undercut ( 381, 111 ) 4.945
                 , undercut ( 427, 183 ) 4.495
                 , underside ( 0, 0 ) [ ( 1.08, 2.29 ), ( 1.23, 2.29 ), ( 1.18, 2.345 ), ( 1.13, 2.345 ) ]
                 , underside barrelXY [ ( 0.55, 2.23 ), ( 1.29, 2.23 ), ( 1.29, 2.265 ), ( 1.24, 2.303 ), ( 0.75, 2.303 ), ( 0.61, 2.36 ), ( 0.55, 2.36 ) ]
                 , underside crownXY [ ( 0, 2.23 ), ( 0.72, 2.23 ), ( 0.68, 2.286 ), ( 0.45, 2.286 ), ( 0.45, 2.32 ), ( 0, 2.32 ) ]
                 , underside ( portX, portY ) [ ( 0.6, 2.22 ), ( 1.12, 2.22 ), ( 1.06, 2.26 ), ( 0.617, 2.409 ), ( 0.6, 2.409 ) ]
                 , bore barrelXY 0.61
                 , bore ( 0, 0 ) 0.48
                 , bore thirdXY 0.51
                 , bore escXY 0.49
                 , balanceRimClear
                 , recess barrelXY 4.79 seat
                 , recess crownXY 3.12 seat
                 , recess barrelXY 1.37 2.582
                 , recess barrelXY 0.95 2.525
                 , recess ( 0, 0 ) 0.62 2.58
                 , recess thirdXY 0.78 2.58
                 , recess thirdXY 0.54 2.5
                 , recess escXY 0.76 2.56
                 , recess escXY 0.52 2.48
                 ]
                    ++ List.map screwClear trainScrewPositions
                    ++ List.map leadIn trainScrewPositions
                    ++ List.map (\p -> recess p 0.81 seat) trainScrewPositions
                )

        -- Pressed upper ruby jewels: 011 306 (fourth), 011 532 (third + Diafix), 011 528 (escape + Diafix)
        upperFourthJewel =
            holeJewelSolid True ( 0, 0 ) 2.31 0.48 0.08 0.2

        upperThirdJewel =
            holeJewelSolid True thirdXY 2.28 0.51 0.075 0.2

        upperEscJewel =
            holeJewelSolid True escXY 2.26 0.49 0.063 0.19

        solid =
            Fuse
                ([ body
                 , crownBoss
                 , upperFourthJewel
                 , upperThirdJewel
                 , upperEscJewel
                 ]
                    ++ diafixAssembly thirdXY 2.5 0.46 0.72 0.44 0.06 (degrees 35) True
                    ++ diafixAssembly escXY 2.48 0.44 0.7 0.42 0.06 (degrees -25) True
                )
    in
    { id = "train-bridge"
    , reference = "111 614"
    , name = "Barrel & train wheel bridge (manual wind)"
    , catalogueStep = 38
    , material = NickelSilver
    , solid = solid
    , datums =
        [ Plane "seating-plane" 2.26
        , Plane "underside-plane" 2.26
        , Plane "train-relief" 2.31
        , Plane "top-plane" face
        , Axis "upper-escape-jewel" ( ex, ey, 0 ) ( 0, 0, 1 )
        , Axis "upper-third-jewel" ( tx, ty, 0 ) ( 0, 0, 1 )
        , Axis "crown-wheel-post" ( cx, cy, 0 ) ( 0, 0, 1 )
        ]
    , dimensions =
        [ ( "Bridge web thickness", Estimated (face - 2.26) "Clean manual-wind bridge with no automatic rotor post" )
        , ( "Upper fourth jewel bore Ø (011 306)", Inferred 0.16 "0.015 mm radial sideshake on 241 613 upper pivot" )
        , ( "Upper escape jewel bore Ø (011 528 · Diafix)", Inferred 0.126 "0.008 mm radial sideshake with 011 206 cap jewel & 015 113 spring" )
        , ( "Upper third jewel bore Ø (011 532 · Diafix)", Inferred 0.15 "0.010 mm radial sideshake with 011 206 cap jewel & 015 113 spring" )
        , ( "Captive crown-wheel boss Ø", Inferred 1.92 "Retains captive 34T crown wheel meshing the 52T ratchet wheel" )
        , ( "Top plane datum", Inferred face "Level engraved land (SEIKO · 6100A · 21 JEWELS · JAPAN)" )
        ]
    , color = 0x00A1A8B4
    , pivotX = 0
    , pivotY = 0
    }



-- PART 17: BARREL & TRAIN BRIDGE SCREWS (Fig. 37 · 012 420, 3 pcs)


trainScrewsPart : Part
trainScrewsPart =
    let
        rMajor =
            0.38

        rHead =
            0.72

        makeScrew angle ( sx, sy ) =
            let
                body =
                    Revolve
                        { x = sx
                        , y = sy
                        , z = 0
                        , profile =
                            Machining.screwMeridian
                                { zTip = 0.35
                                , zClamp = 2.62
                                , zTop = 2.82
                                , rMajor = rMajor
                                , rMinor = rMajor - 0.065
                                , pitch = 0.18
                                , rHead = rHead
                                , chamfer = 0.03
                                }
                        }

                slotCut =
                    Machining.driverSlot ( sx, sy ) (Layout.orientation + degrees angle) { radius = rHead, width = 0.22, face = 2.82, floor = 2.672 }
            in
            Cut body [ slotCut ]
    in
    { id = "train-screws"
    , reference = "022 271"
    , name = "Train bridge screws (3 pcs)"
    , catalogueStep = 37
    , material = HardenedSteel
    , solid = Fuse (List.map2 makeScrew [ -81, -5, 78 ] trainScrewPositions)
    , datums = [ Plane "clamp-face" 2.62 ]
    , dimensions =
        [ ( "Nominal thread Ø", Estimated (2 * rMajor) "M0.76 bridge screws (3 pcs, manual p. 4)" )
        , ( "Head top height", Inferred 2.82 "Clears automatic winding wheel & rotor cleanly" )
        ]
    , color = 0x006581AC
    , pivotX = Tuple.first (List.head trainScrewPositions |> Maybe.withDefault ( 0, 0 ))
    , pivotY = Tuple.second (List.head trainScrewPositions |> Maybe.withDefault ( 0, 0 ))
    }



-- PART 18: RATCHET WHEEL (Fig. 36 · 285 613 · 52T)


ratchetTeeth =
    let
        outer =
            (Train.pitch Train.winding).pinion * scaleMm + 0.12
    in
    ratchetOutline Train.winding.pinion outer


ratchetWheelPart : Part
ratchetWheelPart =
    let
        ( bx, by ) =
            barrelXY

        pWind =
            Train.pitch Train.winding

        rOuter =
            pWind.pinion * scaleMm + 0.12

        disc =
            Prism
                { outline = ratchetTeeth
                , holes = []
                , zMin = 2.66
                , height = 0.24
                }

        -- Square bore (0.80 × 0.80 mm) positively engaging barrel arbor's 0.76 × 0.76 mm square drive!
        arborHole =
            Prism
                { outline = roundedRect 4 0.8 0.8 0.05
                , holes = []
                , zMin = 2.6
                , height = 0.36
                }

        solid =
            Transform { x = bx, y = by, z = 0, rz = Train.mesh Train.barrel 0, solid = Cut disc [ arborHole, Cylinder { x = 0, y = 0, zMin = 2.875, radius = 1.85, height = 0.04, bore = 1.48 } ] }
    in
    { id = "ratchet-wheel"
    , reference = "285 613"
    , name = "Ratchet wheel (52T)"
    , catalogueStep = 36
    , material = HardenedSteel
    , solid = solid
    , datums =
        [ Axis "ratchet-axis" ( bx, by, 0 ) ( 0, 0, 1 )
        , Plane "ratchet-top" 2.9
        ]
    , dimensions =
        [ ( "Ratchet tooth count", Documented (toFloat Train.winding.pinion) (PublishedSpec "Seiko 61A 52-tooth ratchet wheel on barrel arbor") )
        , ( "Outer diameter", Inferred (2 * rOuter) "Meshes with captive 34T crown wheel at 7.191 mm center distance" )
        , ( "Thickness", Estimated 0.24 "z = 2.66..2.90 mm above train bridge" )
        ]
    , color = 0x00C2C8D2
    , pivotX = bx
    , pivotY = by
    }



-- PART 18B: CAPTIVE CROWN WHEEL (Fig. 39 · 111 614 · 34T)


crownWheelPart : Part
crownWheelPart =
    let
        ( bx, by ) =
            barrelXY

        ( cx, cy ) =
            crownXY

        pWind =
            Train.pitch Train.winding

        rOuter =
            pWind.wheel * scaleMm + 0.12

        line =
            atan2 (cy - by) (cx - bx)

        ratchetRz =
            Train.mesh Train.barrel 0

        -- Phase the 34T crown wheel so a crown gullet meets a 52T ratchet tooth along the center line.
        crownRz =
            line + pi + ((line - ratchetRz) * toFloat Train.winding.pinion / tau - 0.33 - 0.83) * (tau / toFloat Train.winding.wheel)

        disc =
            Prism
                { outline = ratchetOutline Train.winding.wheel rOuter
                , holes = []
                , zMin = 2.66
                , height = 0.24
                }

        -- Central bearing bore (R = 0.98 mm) running around the 111 614 captive bridge boss (R = 0.96 mm -> 20 µm clearance).
        bearingBore =
            Cylinder { x = 0, y = 0, zMin = 2.6, radius = 0.98, height = 0.36, bore = 0 }

        topGroove =
            Cylinder { x = 0, y = 0, zMin = 2.875, radius = 1.92, height = 0.04, bore = 1.56 }

        solid =
            Transform { x = cx, y = cy, z = 0, rz = crownRz, solid = Cut disc [ bearingBore, topGroove ] }
    in
    { id = "crown-wheel"
    , reference = "111 614"
    , name = "Captive crown wheel (34T)"
    , catalogueStep = 39
    , material = HardenedSteel
    , solid = solid
    , datums =
        [ Axis "crown-wheel-axis" ( cx, cy, 0 ) ( 0, 0, 1 )
        , Plane "crown-wheel-top" 2.9
        ]
    , dimensions =
        [ ( "Crown wheel tooth count", Documented (toFloat Train.winding.wheel) (PublishedSpec "Seiko 61A 34-tooth captive crown wheel on 111 614 bridge") )
        , ( "Outer diameter", Inferred (2 * rOuter) "34:52 pitch mesh with 285 613 ratchet wheel" )
        , ( "Bearing bore Ø", Estimated 1.96 "0.020 mm radial running clearance on 111 614 captive boss" )
        , ( "Thickness", Estimated 0.24 "Coplanar with 285 613 ratchet wheel (z = 2.66..2.90 mm)" )
        ]
    , color = 0x00C2C8D2
    , pivotX = cx
    , pivotY = cy
    }



-- PART 19: RATCHET WHEEL SCREW (Fig. 35 · 022 380 — wide thin brim + domed slotted boss!)


ratchetScrewPart : Part
ratchetScrewPart =
    let
        ( bx, by ) =
            barrelXY

        rMajor =
            0.29

        rMinor =
            0.23

        rBrim =
            2.22

        rBoss =
            1.29

        -- Washer and boss radii scale from the ratchet rim in the uncovered back.
        body =
            Revolve
                { x = bx
                , y = by
                , z = 0
                , profile =
                    [ ( 0, 2.26 ) ]
                        ++ Machining.thread 2.3 2.9 rMinor rMajor 0.2
                        ++ [ ( rBrim, 2.9 )
                           , ( rBrim, 2.947 )
                           , ( rBrim - 0.035, 2.98 )
                           , ( rBoss + 0.1, 2.98 )
                           , ( rBoss + 0.075, 2.966 )
                           , ( rBoss, 3.0 )
                           , ( rBoss, 3.12 )
                           , ( rBoss - 0.08, 3.18 )
                           , ( 0, 3.2 )
                           ]
                }

        slotCut =
            Machining.driverSlot barrelXY (Layout.orientation - degrees 69) { radius = rBoss, width = 0.31, face = 3.2, floor = 2.991 }
    in
    { id = "ratchet-screw"
    , reference = "022 380"
    , name = "Ratchet wheel screw (wide brim)"
    , catalogueStep = 35
    , material = HardenedSteel
    , solid = Cut body [ slotCut ]
    , datums = [ Axis "ratchet-screw" ( bx, by, 0 ) ( 0, 0, 1 ), Plane "clamp-face" 2.9 ]
    , dimensions =
        [ ( "Wide washer brim Ø", Inferred (2 * rBrim) "Washer is about half the ratchet diameter in the back photograph" )
        , ( "Domed boss Ø", Inferred (2 * rBoss) "Slotted central dome, about 58% of the washer diameter" )
        , ( "Head top height", Inferred 3.2 "Low-profile manual-wind barrel screw" )
        ]
    , color = 0x006A85B0
    , pivotX = bx
    , pivotY = by
    }



-- The foot bears against the straight edge of the lower landing.


clickAbutment : Solid
clickAbutment =
    let
        ( ax, ay ) =
            toMm Click.landing

        ( tx, ty ) =
            toMm Click.tip

        w =
            Click.halfWidth

        angle =
            atan2 (ty - ay) (tx - ax)

        -- The outer lip is turned concentrically with the plate blank.
        station a =
            let
                ( x, y ) =
                    polar (PlateDeck.rimRadius * scaleMm - 0.7) (Layout.orientation + degrees a)
            in
            rotatePoint -angle ( x - ax, y - ay )

        edge =
            List.range 55 67 |> List.map (toFloat >> station)
    in
    Transform
        { x = ax
        , y = ay
        , z = 0
        , rz = angle
        , solid =
            Prism
                { outline =
                    [ ( -0.59, w ), ( Click.spanToPost, w ), ( 1.04, 1.42 ), ( -1.59, 3.43 ) ]
                        ++ (Geometry.curve ( -2.39, 2.86 ) ( -2.67, 2.77 ) ( -2.83, 2.68 ) (station 55) |> List.take 20)
                        ++ edge
                        ++ (Geometry.curve (station 67) ( -0.84, 0.1 ) ( -0.71, w ) ( -0.59, w ) |> List.drop 1 |> List.take 19)
                , holes = []
                , zMin = 0.97
                , height = 1.25
                }
        }


clickLeaf : Solid
clickLeaf =
    let
        ( ax, ay ) =
            toMm Click.anchor

        ( tx, ty ) =
            toMm Click.tip

        len =
            sqrt ((tx - ax) ^ 2 + (ty - ay) ^ 2)

        end =
            len + Click.tail

        w =
            Click.halfWidth

        -- Keep stations along both edges so the mesh bends from the post.
        span z =
            List.range 0 24 |> List.map (\i -> ( len * toFloat i / 24, z ))

        cheek =
            [ ( -1.51 - Click.spanToPost, Click.top ) ]
                ++ span Click.top
                ++ [ ( end, Click.top ), ( end, Click.bottom ) ]
                ++ List.reverse (span Click.bottom)
                ++ List.map (\( x, z ) -> ( x - Click.spanToPost, z ))
                    [ ( 0, Click.bottom )
                    , ( 0, 2.06 )
                    , ( -0.43, 2.06 )
                    , ( -0.43, 1.25 )
                    , ( -0.86, 1.25 )
                    , ( -0.86, 0.64 )
                    , ( -0.9, 0.6 )
                    , ( -1.3, 0.6 )
                    , ( -1.34, 0.64 )
                    , ( -1.34, 1.25 )
                    , ( -1.51, 1.25 )
                    ]

        strip =
            Transform { x = 0, y = 0, z = 0, rz = pi / 2, solid = AlongX 0 (Prism { outline = List.map (\( x, z ) -> ( -z, -x )) cheek, holes = [], zMin = -w, height = 2 * w }) }

        nose =
            Prism { outline = Click.blade len, holes = [], zMin = Click.top, height = 2.89 - Click.top }
    in
    Transform
        { x = ax
        , y = ay
        , z = 0
        , rz = atan2 (ty - ay) (tx - ax)
        , solid = Cut (Fuse [ strip, nose ]) []
        }


clickAssemblyPart : Part
clickAssemblyPart =
    let
        ( x0, y0 ) =
            toMm Click.anchor

        ( tipX, tipY ) =
            toMm Click.tip

        ( sx, sy ) =
            toMm Click.socket
    in
    { id = "click-assembly"
    , reference = "382 612"
    , name = "Click (vertical spring-steel leaf)"
    , catalogueStep = 42
    , material = HardenedSteel
    , solid = clickLeaf
    , datums = [ PointDatum "slot-foot" ( sx, sy, 0.6 ), PointDatum "click-tip" ( tipX, tipY, 2.78 ), Plane "click-midplane" 2.78 ]
    , dimensions =
        [ ( "Leaf blade thickness", Estimated (2 * Click.halfWidth) "Edge-on spring strip between the foot and the round support" )
        , ( "Leaf height (on edge)", Inferred (Click.top - Click.bottom) "Span between the drum lid and bridge underside" )
        ]
    , color = 0x00C6CEDB
    , pivotX = x0
    , pivotY = y0
    }



-- ALL 12 M2 GOING TRAIN & BARREL PARTS


parts : List Part
parts =
    [ barrelCompletePart
    , centerWheelPart
    , centerCockPart
    , centerScrewPart
    , thirdWheelPart
    , fourthWheelPart
    , trainBridgePart
    , trainScrewsPart
    , ratchetWheelPart
    , crownWheelPart
    , ratchetScrewPart
    , clickAssemblyPart
    ]



-- M2 MATING & CLEARANCE RULES (verified by Open CASCADE alongside M1!)


rules : List MatingRule
rules =
    [ -- Bearings & running clearances
      { partA = "main-plate", partB = "barrel-complete", kind = RunningClearance { minMm = 0.005, maxMm = 0.05 }, description = "Lower barrel arbor journal in main plate bearing" }
    , { partA = "train-bridge", partB = "barrel-complete", kind = RunningClearance { minMm = 0.005, maxMm = 0.05 }, description = "Upper barrel arbor journal in 111 614 train bridge bushing" }
    , { partA = "train-bridge", partB = "crown-wheel", kind = RunningClearance { minMm = 0.005, maxMm = 0.04 }, description = "Captive 34T crown wheel running on 111 614 bridge boss" }
    , { partA = "main-plate", partB = "center-wheel", kind = RunningClearance { minMm = 0.005, maxMm = 0.04 }, description = "Lower center arbor journal in main plate jewel" }
    , { partA = "center-cock", partB = "center-wheel", kind = RunningClearance { minMm = 0.005, maxMm = 0.035 }, description = "Upper center arbor journal in 122 612 ruby jewel" }
    , { partA = "main-plate", partB = "third-wheel", kind = RunningClearance { minMm = 0.004, maxMm = 0.025 }, description = "Lower third wheel straight pivot in main plate Diafix jewel" }
    , { partA = "train-bridge", partB = "third-wheel", kind = RunningClearance { minMm = 0.004, maxMm = 0.025 }, description = "Upper third wheel straight pivot in 111 614 Diafix jewel (011 532)" }
    , { partA = "train-bridge", partB = "fourth-wheel", kind = RunningClearance { minMm = 0.004, maxMm = 0.025 }, description = "Upper fourth wheel straight pivot in 111 614 ruby jewel (011 306)" }
    , { partA = "train-bridge", partB = "escape-wheel", kind = RunningClearance { minMm = 0.004, maxMm = 0.025 }, description = "Upper 251 613 escape pivot in 111 614 Diafix jewel (011 528)" }
    , { partA = "center-wheel", partB = "fourth-wheel", kind = RunningClearance { minMm = 0.02, maxMm = 0.08 }, description = "Fourth wheel sweep-seconds shaft coaxial inside hollow center arbor" }

    -- Fixed mechanical joints
    , { partA = "main-plate", partB = "center-cock", kind = FixedJoint, description = "122 612 center wheel cock seated on main plate" }
    , { partA = "center-cock", partB = "center-screw", kind = FixedJoint, description = "022 351 screw clamping 122 612 center cock" }
    , { partA = "main-plate", partB = "center-screw", kind = FixedJoint, description = "022 351 center cock screw engaged in main plate" }
    , { partA = "main-plate", partB = "train-bridge", kind = FixedJoint, description = "111 614 train bridge pillars seated on main plate" }
    , { partA = "train-bridge", partB = "train-screws", kind = FixedJoint, description = "022 271 bridge screws (3 pcs) clamping 111 614" }
    , { partA = "main-plate", partB = "train-screws", kind = FixedJoint, description = "022 271 bridge screws engaged in main plate" }
    , { partA = "barrel-complete", partB = "ratchet-wheel", kind = FixedJoint, description = "285 613 ratchet wheel seated on barrel arbor square" }
    , { partA = "ratchet-wheel", partB = "ratchet-screw", kind = FixedJoint, description = "022 380 wide-brim screw clamping 285 613 ratchet wheel" }
    , { partA = "barrel-complete", partB = "ratchet-screw", kind = FixedJoint, description = "022 380 threads engaged in barrel arbor bore" }
    , { partA = "main-plate", partB = "click-assembly", kind = FixedJoint, description = "382 612 shoulders seated over the plate socket" }
    , { partA = "train-bridge", partB = "click-assembly", kind = MustNotTouch { minClearanceMm = 0.015 }, description = "Spring passes beneath the bridge and rises outside its edge" }

    -- Gear train & manual-winding meshing pairs (exact pitch engagement)
    , { partA = "barrel-complete", partB = "center-wheel", kind = SlidingContact, description = "84T barrel drum meshing 12L center pinion (7:1)" }
    , { partA = "center-wheel", partB = "third-wheel", kind = SlidingContact, description = "80T center wheel meshing 10L third pinion (8:1)" }
    , { partA = "third-wheel", partB = "fourth-wheel", kind = SlidingContact, description = "60T third wheel meshing 8L fourth pinion (7.5:1)" }
    , { partA = "fourth-wheel", partB = "escape-wheel", kind = SlidingContact, description = "96T fourth wheel meshing 8L escape pinion (12:1)" }
    , { partA = "crown-wheel", partB = "ratchet-wheel", kind = SlidingContact, description = "34T captive crown wheel meshing 52T ratchet wheel (285 613)" }
    , { partA = "ratchet-wheel", partB = "click-assembly", kind = SlidingContact, description = "382 612 click nose engaging 52T ratchet wheel teeth" }

    -- Key vertical & radial clearances (must never touch)
    , { partA = "barrel-complete", partB = "center-cock", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "Barrel drum clears 122 612 center wheel cock" }
    , { partA = "barrel-complete", partB = "fourth-wheel", kind = MustNotTouch { minClearanceMm = 0.03 }, description = "Barrel lid clears fourth wheel underside" }
    , { partA = "barrel-complete", partB = "third-wheel", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "Barrel drum clears third wheel" }
    , { partA = "barrel-complete", partB = "click-assembly", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "Leaf clears the barrel lid beneath the train bridge" }
    , { partA = "crown-wheel", partB = "train-screws", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "Captive 34T crown wheel clears 022 271 bridge screws" }
    , { partA = "crown-wheel", partB = "click-assembly", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "Captive 34T crown wheel clears 382 612 click spring" }
    , { partA = "center-cock", partB = "third-wheel", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "Center cock top (1.52 mm) clears third wheel blade (1.72 mm)" }
    , { partA = "center-screw", partB = "third-wheel", kind = MustNotTouch { minClearanceMm = 0.03 }, description = "Center cock screw head (1.591 mm) clears third wheel (1.72 mm)" }
    , { partA = "third-wheel", partB = "escape-wheel", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "Third wheel blade (1.72 mm) clears escape wheel blade (1.66 mm)" }
    , { partA = "fourth-wheel", partB = "pallet-cock", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "Fourth wheel outer teeth clear 161 805 pallet cock" }
    , { partA = "fourth-wheel", partB = "balance-complete", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "Fourth wheel teeth pass above the swinging balance rim" }
    , { partA = "third-wheel", partB = "balance-complete", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "Third wheel (1.86 mm) clears swinging balance rim & rollers" }
    , { partA = "center-wheel", partB = "balance-complete", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "Center wheel clears balance complete" }
    , { partA = "center-cock", partB = "balance-complete", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "Center wheel cock clears swinging balance rim & rollers" }
    , { partA = "barrel-complete", partB = "balance-complete", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "Mainspring barrel clears balance complete" }
    , { partA = "train-bridge", partB = "pallet-cock", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "111 614 train bridge clears 161 805 pallet cock" }
    , { partA = "train-bridge", partB = "balance-complete", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "111 614 train bridge clears swinging balance wheel rim" }
    , { partA = "train-bridge", partB = "balance-cock", kind = MustNotTouch { minClearanceMm = 0.02 }, description = "111 614 train bridge clears 171 524 balance cock across bridge seam" }
    , { partA = "train-bridge", partB = "ratchet-wheel", kind = MustNotTouch { minClearanceMm = 0.03 }, description = "Ratchet wheel (2.66 mm) runs cleanly above 111 614 bridge (2.62 mm)" }
    ]


stackChecks : List StackCheck
stackChecks =
    [ { id = "barrel-center-z", name = "Center wheel to barrel floor Z gap", actualMm = barrelGearZ - (centerRimZ + centerRimHeight), minMm = 0.03, maxMm = 0.3, provenance = "Inferred", note = "80T center wheel runs cleanly beneath 84T barrel drum" }
    ]


measuredChecks : List MeasuredCheck
measuredChecks =
    [ { id = "barrel-fourth-z", name = "Barrel lid to fourth wheel clearance", measure = Gap "barrel-complete" "fourth-wheel", minMm = 0.025, maxMm = 0.25, provenance = "Inferred", note = "96T fourth wheel sweeps over closed brushed barrel lid" }
    , { id = "cock-third-z", name = "Center cock screw to third wheel clearance", measure = Gap "center-screw" "third-wheel", minMm = 0.025, maxMm = 0.25, provenance = "Estimated", note = "60T third wheel clears 122 612 screw head" }
    , { id = "third-esc-z", name = "Escape blade to third wheel clearance", measure = Gap "escape-wheel" "third-wheel", minMm = 0.03, maxMm = 0.9, provenance = "Inferred", note = "60T third wheel clears lowered 15T steel escape wheel blade" }
    , { id = "ratchet-bridge-z", name = "Train bridge to ratchet wheel clearance", measure = Gap "train-bridge" "ratchet-wheel", minMm = 0.025, maxMm = 0.2, provenance = "Estimated", note = "285 613 ratchet runs smoothly above 111 614 bridge" }
    ]
