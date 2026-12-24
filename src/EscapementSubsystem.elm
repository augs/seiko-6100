module EscapementSubsystem exposing (assembly, axisAngle, curbRadiusMm, leverScale, regulatorAngle, sensitivity, studAngle, studRadiusMm)

import AutomaticSubsystem
import Cad exposing (..)
import CadDrive
import CadFrame exposing (backMm, barrelXY, congeArc, escXY, roundedRect, sampleEvery, scaleMm, scalePath, thirdXY, toMm, translatePath)
import CalendarSubsystem
import CalendarSurvey
import Click
import Contact
import Cycloid
import Diashock
import Dynamics
import Geometry exposing (Point, curve, polar, rotatePoint, tau)
import KeylessSubsystem
import Layout
import Lever
import Machining
import PalletFork
import PlateDeck
import PlateSurvey
import Plates
import Train
import TrainSubsystem


balXY : Point
balXY =
    toMm Layout.balance


forkXY : Point
forkXY =
    toMm Plates.forkPivot


axisAngle : Float
axisAngle =
    let
        ( bx, by ) =
            balXY

        ( ex, ey ) =
            escXY
    in
    atan2 (ey - by) (ex - bx)


leverScale : Float
leverScale =
    let
        ( bx, by ) =
            balXY

        ( ex, ey ) =
            escXY
    in
    sqrt ((ex - bx) ^ 2 + (ey - by) ^ 2) / (Lever.distance + Contact.spacing)


palletScrew1XY : Point
palletScrew1XY =
    backMm 598 504


palletScrew2XY : Point
palletScrew2XY =
    backMm 659 357


balanceScrewXY : Point
balanceScrewXY =
    backMm 604 620


balanceSteadyXY : Point
balanceSteadyXY =
    toMm Layout.balanceSteady



-- Stud and curb-pin angular positions around balance center (matching Seiko_7009A_ohne_Rotor.jpg)


studAngle : Float
studAngle =
    Layout.orientation - degrees 5.5


regulatorAngle : Float
regulatorAngle =
    Layout.orientation + degrees 68.5


studRadiusMm : Float
studRadiusMm =
    balanceRadius * 0.762


curbRadiusMm : Float
curbRadiusMm =
    balanceRadius * 0.672



-- Normalized to the rim in the 602 × 700 back macro (centre 287,329).


balanceRadius =
    3.24 * 0.87 * leverScale



-- The rotor-off view shows the fourth-wheel teeth crossing over the rim.


rimTop =
    2.02


rimThickness =
    0.4


spokeBottom =
    1.91


coilRadius =
    balanceRadius * 0.57


studAxis =
    studAngle + degrees 80


studZ =
    3.68


atStud solid =
    let
        ( x, y ) =
            studXY
    in
    Transform { x = x, y = y, z = 0, rz = studAxis, solid = solid }


studXY : Point
studXY =
    let
        ( bx, by ) =
            balXY
    in
    ( bx + studRadiusMm * cos studAngle, by + studRadiusMm * sin studAngle )



-- DOCUMENTED & ENGINEERED DIMENSIONS (all in mm)


movementMaxHeight : Dimension
movementMaxHeight =
    Documented 4.9 (ServiceManual 1 "Height 4.9 mm")


plateTopZ : Dimension
plateTopZ =
    Estimated 1.0 "Main plate train-side datum (dial face at z = 0)"


wellFloorZ : Dimension
wellFloorZ =
    Estimated PlateDeck.forkFloor "Clear the exit stone while keeping a web above the jumper fixing"


escapePivotRadius : Dimension
escapePivotRadius =
    Estimated 0.055 "Straight cylindrical escape pivot (Ø 0.110 mm, Boley 251-012 straight piv.)"


escapeJewelBore : Dimension
escapeJewelBore =
    Inferred 0.063 "0.008 mm radial / 0.016 mm diametral sideshake for Ø 0.110 mm pivot"


forkPivotRadius : Dimension
forkPivotRadius =
    Estimated 0.055 "Straight cylindrical pallet staff pivot (Ø 0.110 mm)"


forkJewelBore : Dimension
forkJewelBore =
    Inferred 0.063 "0.008 mm radial / 0.016 mm diametral sideshake for Ø 0.110 mm pivot"


balancePivotRadius : Perturbation -> Dimension
balancePivotRadius p =
    Estimated (0.0375 + p.balancePivotRadiusMm) "Conical Diashock balance staff pivot (Ø 0.075 mm nominal, part 315 008)"


balanceJewelBore : Dimension
balanceJewelBore =
    Inferred 0.044 "0.0065 mm radial / 0.013 mm diametral sideshake for Ø 0.075 mm pivot"


palletScrewRadius : Dimension
palletScrewRadius =
    Estimated 0.35 "M0.70 pallet cock screw shank (012 066)"


palletScrewHeadRadius : Dimension
palletScrewHeadRadius =
    Estimated 0.74 "Wide thin flat head (012 066, manual p. 4)"


balanceScrewRadius : Dimension
balanceScrewRadius =
    Estimated 0.38 "Shared 012 420 bridge screw shank"


balanceScrewHeadRadius : Dimension
balanceScrewHeadRadius =
    Estimated 0.72 "Narrow tall cylindrical cheese head (012 420, manual p. 4)"


studScrewRadius : Dimension
studScrewRadius =
    Estimated 0.15 "Side-entry screw in 345 007 holder; thread size inferred from head"



-- GEOMETRY HELPERS
-- WATCHMAKING TURNED PROFILES (Revolve meridians in [radius, z] mm)


{-| Turned ruby hole jewel with olive bore, crowned oil sink, and rounded rim.
-}
holeJewelSolid : Point -> Float -> Float -> Float -> Float -> Solid
holeJewelSolid ( x, y ) zBase outerR boreR height =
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
                [ ( oliveR, zBase )
                , ( boreR, zMid )
                , ( oliveR, zSink )
                , ( (sinkR + oliveR) / 2, zSink + height * 0.09 )
                , ( sinkR, zTop )
                , ( outerR - 0.02, zTop )
                , ( outerR, zTop - 0.025 )
                , ( outerR, zBase + 0.02 )
                , ( outerR - 0.02, zBase )
                ]
            }
        )


{-| Domed Diashock cap jewel (011 220): flat endstone contact face + domed top.
-}
capJewelSolid : Point -> Float -> Float -> Bool -> Solid
capJewelSolid ( x, y ) zFlat outerR domeUp =
    let
        dir =
            if domeUp then
                1

            else
                -1
    in
    Paint 0x00F25E9B
        (Revolve
            { x = x
            , y = y
            , z = 0
            , profile =
                [ ( 0, zFlat )
                , ( outerR - 0.03, zFlat )
                , ( outerR, zFlat + dir * 0.02 )
                , ( outerR, zFlat + dir * 0.055 )
                , ( outerR * 0.72, zFlat + dir * 0.105 )
                , ( outerR * 0.35, zFlat + dir * 0.125 )
                , ( 0, zFlat + dir * 0.13 )
                ]
            }
        )


{-| Straight cylindrical watchmaking pivot arbor with quarter-circle congé fillets
and oil-retaining turned shoulders.
-}
escapeArborSolid : Point -> Float -> Solid
escapeArborSolid ( x, y ) zOff =
    let
        rp =
            mm escapePivotRadius

        rf =
            0.035

        rs =
            0.14

        rPinionBase =
            0.165

        rFlange =
            0.255

        zLowTip =
            0.525 + zOff

        zLowFilletStart =
            0.695 + zOff

        zLowShoulder =
            zLowFilletStart + rf

        zUpperShoulder =
            2.185 + zOff

        zUpFilletEnd =
            zUpperShoulder + rf

        zUpTip =
            2.445 + zOff
    in
    Revolve
        { x = x
        , y = y
        , z = 0
        , profile =
            [ ( 0, zLowTip )
            , ( rp * 0.8, zLowTip )
            , ( rp, zLowTip + 0.008 )
            ]
                ++ congeArc 6 (rp + rf) zLowFilletStart rf pi (3 * pi / 2)
                ++ [ ( rs, zLowShoulder )
                   , ( rs, 0.78 + zOff )
                   , ( rFlange, 0.78 + zOff )
                   , ( rFlange, 1.03 + zOff )
                   , ( rs, 1.03 + zOff )
                   , ( rPinionBase, 1.95 + zOff )
                   , ( rPinionBase, 2.18 + zOff )
                   , ( rs, 2.18 + zOff )
                   , ( rs, zUpperShoulder )
                   ]
                ++ congeArc 6 (rp + rf) zUpFilletEnd rf (pi / 2) pi
                ++ [ ( rp, zUpTip - 0.008 )
                   , ( rp * 0.8, zUpTip )
                   , ( 0, zUpTip )
                   ]
        }


{-| Straight cylindrical pallet fork staff with congé fillets and press-fit fork hub.
-}
forkStaffSolid : Point -> Solid
forkStaffSolid ( x, y ) =
    let
        rp =
            mm forkPivotRadius

        rf =
            0.035

        rs =
            0.14

        rHub =
            0.21

        zLowTip =
            0.525

        zLowFilletStart =
            0.695

        zLowShoulder =
            zLowFilletStart + rf

        zUpperShoulder =
            1.285

        zUpFilletEnd =
            zUpperShoulder + rf

        zUpTip =
            1.6
    in
    Revolve
        { x = x
        , y = y
        , z = 0
        , profile =
            [ ( 0, zLowTip )
            , ( rp * 0.8, zLowTip )
            , ( rp, zLowTip + 0.008 )
            ]
                ++ congeArc 6 (rp + rf) zLowFilletStart rf pi (3 * pi / 2)
                ++ [ ( rs, zLowShoulder )
                   , ( rs, 0.99 )
                   , ( rHub - 0.023, 0.99 )
                   , ( rHub, 1.013 )
                   , ( rHub, 1.23 )
                   , ( rHub - 0.02, 1.25 )
                   , ( rs, 1.25 )
                   , ( rs, zUpperShoulder )
                   ]
                ++ congeArc 6 (rp + rf) zUpFilletEnd rf (pi / 2) pi
                ++ [ ( rp, zUpTip - 0.008 )
                   , ( rp * 0.8, zUpTip )
                   , ( 0, zUpTip )
                   ]
        }


{-| Conical Diashock balance staff (315 008) with domed (bombé) pivot ends,
curved trumpet fillets, stepped safety-roller seat, impulse-roller seat,
balance riveting flange, and hairspring collet seat.
-}
balanceStaffSolid : Point -> Perturbation -> Solid
balanceStaffSolid ( x, y ) p =
    let
        rp =
            mm (balancePivotRadius p)

        zRim =
            p.balanceRimZMm

        lowerDome =
            [ ( 0, Diashock.flat False + 0.015 )
            , ( rp * 0.55, Diashock.flat False + 0.018 )
            , ( rp * 0.88, Diashock.flat False + 0.024 )
            , ( rp, Diashock.flat False + 0.032 )
            ]

        lowerTrumpet =
            [ ( rp, 0.685 )
            , ( rp + 0.015, 0.715 )
            , ( rp + 0.055, 0.755 )
            , ( 0.145, 0.81 )
            ]

        upperTrumpet =
            [ ( 0.145, 3.45 )
            , ( rp + 0.055, 3.505 )
            , ( rp + 0.015, 3.545 )
            , ( rp, 3.575 )
            ]

        upperDome =
            [ ( rp, 3.818 )
            , ( rp * 0.88, 3.826 )
            , ( rp * 0.55, 3.832 )
            , ( 0, 3.835 )
            ]
    in
    Revolve
        { x = x
        , y = y
        , z = 0
        , profile =
            lowerDome
                ++ lowerTrumpet
                ++ [ ( 0.145, 0.8 )
                   , ( 0.165, 0.8 )
                   , ( 0.165, 1.0 )
                   , ( 0.185, 1.0 )
                   , ( 0.185, 1.38 )
                   , ( 0.23, 1.38 )
                   , ( 0.23, rimTop - rimThickness + zRim )
                   , ( 0.29, rimTop - rimThickness + zRim )
                   , ( 0.29, rimTop + zRim )
                   , ( 0.2, rimTop + zRim )
                   , ( 0.2, 2.91 + zRim )
                   , ( 0.145, 2.91 + zRim )
                   ]
                ++ upperTrumpet
                ++ upperDome
        }



-- STATIC ENTRY LOCK REFERENCE POSE


entryLockSample : Lever.Sample
entryLockSample =
    Lever.sample Lever.amplitude 0



-- PART 1: MAIN PLATE (Base datum) WITH REAL MILLING & PRESSED TUBES (013 186 / 013 198)
-- Two circular sweeps meet on their common external tangent. The same
-- cutter section carries the bevel across the straight part of the lip.


trainSweep : List Solid
trainSweep =
    let
        ( x, y ) =
            backMm 410 513

        ( u, v ) =
            backMm 502 501

        big =
            82 * scaleMm / 39

        small =
            64 * scaleMm / 39

        distance =
            sqrt ((u - x) ^ 2 + (v - y) ^ 2)

        slope =
            asin ((big - small) / distance)

        section radius =
            [ ( 0, PlateDeck.forkFloor ), ( radius - 0.045, PlateDeck.forkFloor ), ( radius - 0.045, 0.95 ), ( radius, 1 ), ( radius, 1.1 ), ( 0, 1.1 ) ]

        tangent =
            Prism
                { outline = List.map (\( r, z ) -> ( -z, -r )) (section big)
                , holes = []
                , zMin = 0
                , height = distance * cos slope
                }
    in
    [ Revolve { x = x, y = y, z = 0, profile = section big }
    , Revolve { x = u, y = v, z = 0, profile = section small }
    , Transform { x = x, y = y, z = 0, rz = atan2 (v - y) (u - x) + slope, solid = AlongX 0 tangent }
    ]


mainPlatePart : Part
mainPlatePart =
    let
        ( bx, by ) =
            balXY

        ( fx, fy ) =
            forkXY

        ( ex, ey ) =
            escXY

        ( barX, barY ) =
            barrelXY

        ( s1x, s1y ) =
            palletScrew1XY

        ( s2x, s2y ) =
            palletScrew2XY

        ( sbx, sby ) =
            balanceScrewXY

        -- Real Seiko 7009A outer main-plate silhouette (with dial-pin flats & stem channel)
        platePerimeter =
            scalePath scaleMm PlateSurvey.edge

        plateBase =
            Prism { outline = platePerimeter, holes = [], zMin = 0, height = mm plateTopZ }

        -- Milled train-side pockets matching Seiko_7009A_Grundplatine.jpg (barrel well stepped to Ø 12.60 mm for 84T flange)
        barrelWell =
            Cylinder { x = barX, y = barY, zMin = 0.94, radius = 6.3, height = 1.36, bore = 0 }

        -- One turning tool cuts the flat bottom and breaks the upper edge.
        -- The centre well opens into lands at several different heights.
        well ( x, y ) floor radius =
            Revolve
                { x = x
                , y = y
                , z = 0
                , profile =
                    [ ( 0, floor )
                    , ( radius - 0.105, floor )
                    , ( radius - 0.086, floor + 0.007 )
                    , ( radius - 0.065, floor + 0.026 )
                    , ( radius - 0.065, 0.684 )
                    , ( radius, PlateDeck.forkFloor )
                    , ( radius, 0.939 )
                    , ( radius + 0.06, 1 )
                    , ( radius + 0.06, 1.1 )
                    , ( 0, 1.1 )
                    ]
                }

        centerWell =
            well ( 0, 0 ) 0.62 3.47

        thirdWell =
            well thirdXY 0.609 1.16

        thirdRelief =
            let
                ( x, y ) =
                    backMm 321 492
            in
            Revolve { x = x, y = y, z = 0, profile = [ ( 0, 0.79 ), ( 1.36, 0.79 ), ( 1.398, 0.807 ), ( 1.398, 0.842 ), ( 1.46, 0.88 ), ( 1.46, 0.963 ), ( 1.517, 1 ), ( 1.517, 1.08 ), ( 0, 1.08 ) ] }

        forkWell =
            Prism { outline = scalePath scaleMm PlateDeck.forkPocket, holes = [], zMin = mm wellFloorZ, height = 0.45 }

        -- Lower bearing seats (escapement + going train!)
        barrelBearingCut =
            Cylinder { x = barX, y = barY, zMin = 0.5, radius = 0.5, height = 0.6, bore = 0 }

        -- Keep the press seats and their jewels on a common diameter.
        centerRuby =
            0.72

        thirdRuby =
            0.41

        escapeRuby =
            0.4

        forkRuby =
            0.42

        automaticRuby =
            0.36

        rubyBore ( x, y ) radius =
            Cylinder { x = x, y = y, zMin = -0.05, radius = radius, height = 1.15, bore = 0 }

        balSeatCut =
            -- The lower Diashock is pressed in from the dial side. Its ruby
            -- sits behind the metal shoulder seen from the train side.
            Revolve
                { x = bx
                , y = by
                , z = 0
                , profile =
                    [ ( 0, -0.05 )
                    , ( 1.24, -0.05 )
                    , ( 1.24, 0.53 )
                    , ( 0.71, 0.53 )
                    , ( 0.71, 0.59 )
                    , ( 0.062, 0.59 )
                    , ( 0.062, 0.63 )
                    , ( 0.146, 0.693 )
                    , ( 0.193, 0.71 )
                    , ( 1.02, 0.71 )
                    , ( 1.055, 0.745 )
                    , ( 1.055, 0.973 )
                    , ( 1.082, 1 )
                    , ( 1.082, 1.1 )
                    , ( 0, 1.1 )
                    ]
                }

        -- Tapped screw holes (escapement + train bridge + center cock!)
        screw1Hole =
            Cylinder { x = s1x, y = s1y, zMin = 0.2, radius = mm palletScrewRadius + 0.015, height = 0.9, bore = 0 }

        screw2Hole =
            Cylinder { x = s2x, y = s2y, zMin = 0.2, radius = mm palletScrewRadius + 0.015, height = 0.9, bore = 0 }

        -- The cone leads into the pilot; the wider flat annulus is the counterbore.
        seat ( x, y ) floor top pilot mouth =
            let
                shoulder =
                    top - min 0.07 ((top - floor) * 0.25)

                taper =
                    min 0.05 ((mouth - pilot) * 0.5)
            in
            Revolve
                { x = x
                , y = y
                , z = 0
                , profile =
                    [ ( 0, floor )
                    , ( pilot, floor )
                    , ( pilot, shoulder - taper )
                    , ( pilot + taper, shoulder )
                    , ( mouth - 0.025, shoulder )
                    , ( mouth - 0.025, top - 0.025 )
                    , ( mouth, top )
                    , ( mouth, top + 0.04 )
                    , ( 0, top + 0.04 )
                    ]
                }

        -- The stem-side fixing opens into the deeper setting-lever pocket.
        bridgeBack ( x, y ) =
            let
                alongStem =
                    x * cos Layout.stemDirection + y * sin Layout.stemDirection
            in
            dialSeat ( x, y )
                (if alongStem > 8 then
                    0.54

                 else
                    0.32
                )
                0.395
                0.64

        bridgeHole (( x, y ) as position) =
            if position == TrainSubsystem.locator then
                Revolve { x = x, y = y, z = 0, profile = [ ( 0, 0.2 ), ( 0.395, 0.2 ), ( 0.395, 2.49 ), ( 0.452, 2.55 ), ( 0.452, 2.61 ), ( 0, 2.61 ) ] }

            else
                seat position 0.2 PlateDeck.bridgeSeat 0.395 0.65

        land top path =
            Prism { outline = scalePath scaleMm path, holes = [], zMin = mm plateTopZ, height = top - mm plateTopZ }

        trainPocket =
            Prism { outline = scalePath scaleMm PlateDeck.trainPocket, holes = [], zMin = 0.88, height = 0.12 }

        surveyedBore floor ( px, py, pixels ) =
            let
                ( x, y ) =
                    backMm px py
            in
            Cylinder { x = x, y = y, zMin = floor, radius = pixels * scaleMm / 39, height = 3.75 - floor, bore = 0 }

        forkPort =
            backMm 528 531

        countersink ( ( px, py ), ( drill, mouth ), top ) =
            let
                center =
                    backMm px py

                -- This pilot meets the matching counterbore on the dial side.
                floor =
                    if center == forkPort then
                        0.3

                    else
                        min 0.57 (top - 0.16)
            in
            seat center floor top (drill * scaleMm / 39) (mouth * scaleMm / 39)

        dialSeat =
            Machining.dialSeat

        clickPost =
            let
                ( x, y ) =
                    toMm Click.post

                r =
                    Click.postRadius
            in
            Revolve { x = x, y = y, z = 0, profile = [ ( 0, 0.97 ), ( r, 0.97 ), ( r, 2.208 ), ( r - 0.037, 2.24 ), ( r - 0.06, 2.248 ), ( 0, 2.248 ) ] }

        bridgeLocator =
            let
                ( x, y ) =
                    TrainSubsystem.locator

                r =
                    TrainSubsystem.locatorRadius
            in
            Revolve { x = x, y = y, z = 0, profile = [ ( 0, 2.22 ), ( r + 0.072, 2.22 ), ( r + 0.072, 2.26 ), ( r, 2.305 ), ( r, 2.506 ), ( r - 0.042, 2.55 ), ( 0, 2.55 ) ] }

        northSeat =
            Cut (land PlateDeck.bridgeSeat PlateDeck.north)
                [ Revolve { x = 0, y = 0, z = 0, profile = [ ( 11.605, 0.95 ), ( 14, 0.95 ), ( 14, 2.32 ), ( 11.505, 2.32 ), ( 11.505, 2.26 ), ( 11.605, 2.22 ) ] } ]

        scallop =
            let
                ( x, y ) =
                    backMm 629 145
            in
            Revolve { x = x, y = y, z = 0, profile = [ ( 0, PlateDeck.eastHeight ), ( 1.158, PlateDeck.eastHeight ), ( 1.158, 1.987 ), ( 1.215, 2.04 ), ( 1.215, 2.168 ), ( 1.285, 2.22 ), ( 1.285, 2.29 ), ( 0, 2.29 ) ] }

        shelfNotch =
            let
                ( x, y ) =
                    backMm 65 477
            in
            Cylinder { x = x, y = y, zMin = 1.25, radius = 0.6, height = 1.1, bore = 0 }

        blindSeat ( x, y ) radius =
            Revolve
                { x = x
                , y = y
                , z = 0
                , profile = [ ( 0, 0.588 ), ( radius - 0.07, 0.588 ), ( radius - 0.04, 0.618 ), ( radius - 0.04, 0.697 ), ( radius, 0.74 ), ( radius, 0.81 ), ( 0, 0.81 ) ]
                }

        -- The centre and escape seats straddle the circular step. Carry
        -- the cutter through both levels to leave one continuous rim.
        jewelRecess ( x, y ) ruby radius =
            Revolve
                { x = x
                , y = y
                , z = 0
                , profile =
                    [ ( 0, 0.536 )
                    , ( ruby, 0.536 )
                    , ( ruby + 0.05, 0.57 )
                    , ( max (ruby + 0.061) (radius - 0.145), 0.57 )
                    , ( max (ruby + 0.071) (radius - 0.107), 0.582 )
                    , ( radius - 0.063, 0.625 )
                    , ( radius - 0.063, 0.684 )
                    , ( radius, 0.74 )
                    , ( radius, 0.81 )
                    , ( 0, 0.81 )
                    ]
                }

        plateCut =
            Cut
                (Fuse
                    [ plateBase
                    , land 1.25 PlateDeck.clickSeat
                    , land 1.25 PlateDeck.outerShelf
                    , land 1.86 PlateDeck.stemLand
                    , TrainSubsystem.clickAbutment
                    , land PlateDeck.bridgeSeat PlateDeck.shoulder
                    , northSeat
                    , bridgeLocator
                    , land PlateDeck.eastHeight PlateDeck.east
                    , land 2.04 PlateDeck.lip
                    , clickPost
                    ]
                )
                ([ barrelWell
                 , trainPocket
                 , shelfNotch
                 , scallop
                 , let
                    ( x, y ) =
                        toMm Click.socket
                   in
                   Revolve { x = x, y = y, z = 0, profile = [ ( 0, 1.16 ), ( 0.31, 1.16 ), ( 0.39, 1.25 ), ( 0.39, 1.27 ), ( 0, 1.27 ) ] }
                 , let
                    ( x, y ) =
                        backMm 629 145
                   in
                   Revolve { x = x, y = y, z = 0, profile = [ ( 0, 1.365 ), ( 0.381, 1.365 ), ( 0.404, 1.387 ), ( 0.404, 1.498 ), ( 0.446, 1.54 ), ( 0.446, 1.6 ), ( 0, 1.6 ) ] }
                 , Machining.spotface (backMm 451 110) 0.94 0.76 0.043
                 , centerWell
                 , thirdWell
                 , thirdRelief
                 , forkWell
                 , barrelBearingCut
                 , rubyBore ( 0, 0 ) centerRuby
                 , rubyBore thirdXY thirdRuby
                 , rubyBore escXY escapeRuby
                 , rubyBore CadFrame.autoXY automaticRuby
                 , rubyBore forkXY forkRuby
                 , balSeatCut
                 , screw1Hole
                 , screw2Hole
                 , Cylinder { x = s1x, y = s1y, zMin = 0.6, radius = 0.535, height = 0.5, bore = 0 }
                 , Cylinder { x = s2x, y = s2y, zMin = 0.6, radius = 0.495, height = 0.5, bore = 0 }
                 , seat ( sbx, sby ) 0.15 PlateDeck.bridgeSeat (mm balanceScrewRadius + 0.015) 0.76
                 , seat TrainSubsystem.centerScrewPos 0.25 1 0.315 0.555
                 , Machining.spotface TrainSubsystem.centerPin1XY 1 0.55 0.055
                 , Machining.spotface TrainSubsystem.centerPin2XY 1 0.55 0.055
                 , Machining.spotface balanceSteadyXY PlateDeck.bridgeSeat 0.64 0.065
                 , Machining.spotface (backMm 235 652) PlateDeck.bridgeSeat 0.73 0.075
                 , blindSeat (backMm 518 496) 0.66
                 , blindSeat (backMm 493 434) 0.565
                 , Prism { outline = PlateSurvey.centerWindow |> sampleEvery 2 |> scalePath scaleMm, holes = [], zMin = -0.05, height = 1.4 }
                 , Prism { outline = scalePath scaleMm PlateSurvey.stemWindow, holes = [], zMin = -0.05, height = 2.4 }
                 , Revolve { x = barX, y = barY, z = 0, profile = [ ( 0.5, 0.88 ), ( 0.87, 0.88 ), ( 1.28, 0.73 ), ( 1.37, 0.73 ), ( 1.42, 0.822 ), ( 2.65, 0.822 ), ( 2.76, 0.75 ), ( 2.8, 0.75 ), ( 2.8, 0.98 ), ( 0.5, 0.98 ) ] }
                 , Cylinder { x = 0, y = 0, zMin = -0.04, radius = 3.07, bore = 2.89, height = 0.38 }
                 , dialSeat palletScrew1XY 0.21 0.365 0.77
                 , dialSeat palletScrew2XY 0.32 0.37 0.72
                 , dialSeat forkPort 0.21 0.365 0.52
                 , dialSeat balanceScrewXY 0.32 0.395 0.71
                 , dialSeat thirdXY 0.21 thirdRuby 0.59
                 , dialSeat escXY 0.21 escapeRuby 0.58
                 , dialSeat forkXY 0.21 forkRuby 0.6
                 , dialSeat CadFrame.autoXY CalendarSurvey.jumperFloor automaticRuby 0.55
                 , jewelRecess ( 0, 0 ) centerRuby 1.54
                 , jewelRecess thirdXY thirdRuby 0.945
                 , jewelRecess escXY escapeRuby 0.802
                 , jewelRecess forkXY forkRuby 0.756
                 , jewelRecess CadFrame.autoXY automaticRuby 0.535
                 ]
                    ++ trainSweep
                    ++ List.map bridgeHole TrainSubsystem.trainScrewPositions
                    ++ List.map bridgeBack TrainSubsystem.trainScrewPositions
                    ++ List.map (surveyedBore -0.06) PlateSurvey.ports
                    ++ List.map countersink PlateSurvey.rearHoles
                    ++ KeylessSubsystem.plateDialCuts
                    ++ CalendarSubsystem.plateCalendarCuts
                )

        -- Both pressed tubes carry the cock at the same height.
        palletTube ( x, y ) radius =
            let
                bore =
                    mm palletScrewRadius + 0.018
            in
            Member 0 "pallet-tube" (Paint 0x00CBC6B8 (Revolve { x = x, y = y, z = 0, profile = [ ( bore, 0.6 ), ( radius - 0.018, 0.6 ), ( radius, 0.618 ), ( radius, 1.24 ), ( 0.62, 1.24 ), ( 0.675, 1.295 ), ( 0.675, 1.342 ), ( 0.66, 1.36 ), ( bore + 0.13, 1.36 ), ( bore + 0.09, 1.345 ), ( bore, 1.295 ) ] }))

        tubeLong013186 =
            palletTube palletScrew1XY 0.52

        tubeShort013198 =
            palletTube palletScrew2XY 0.48

        steadyPin =
            Machining.bevelRing balanceSteadyXY (PlateDeck.bridgeSeat - 0.065) 0 0.43 0.445 0.018

        -- Pressed lower ruby jewels (center, third 011 540, escape 011 528, fork 011 505) + lower Diashock (014 294/295 + 011 220)
        lowerCenterJewel =
            holeJewelSolid ( 0, 0 ) 0.5 centerRuby 0.285 0.18

        lowerThirdJewel =
            holeJewelSolid thirdXY 0.5 thirdRuby 0.075 0.18

        lowerEscJewel =
            holeJewelSolid escXY 0.5 escapeRuby (mm escapeJewelBore) 0.18

        lowerAutoJewel =
            holeJewelSolid CadFrame.autoXY 0.5 automaticRuby 0.085 0.18

        lowerForkJewel =
            holeJewelSolid forkXY 0.5 forkRuby (mm forkJewelBore) 0.18

        lowerBalJewel =
            holeJewelSolid balXY (Diashock.flat False + 0.025) 0.69 (mm balanceJewelBore) 0.175

        lowerEndstone =
            capJewelSolid balXY (Diashock.flat False) 0.68 False

        bankPin side =
            let
                ( px, py ) =
                    rotatePoint axisAngle ( -0.85 * leverScale, side * 0.23 * leverScale )
            in
            Cylinder { x = fx + px, y = fy + py, zMin = mm wellFloorZ, radius = 0.11, height = 1.25 - mm wellFloorZ, bore = 0 }

        solid =
            Fuse
                ([ plateCut
                 , tubeLong013186
                 , tubeShort013198
                 , steadyPin
                 , Machining.bevelRing TrainSubsystem.centerPin1XY 0.945 0 0.3 0.495 0.018
                 , Machining.bevelRing TrainSubsystem.centerPin2XY 0.945 0 0.27 0.495 0.018
                 , lowerCenterJewel
                 , lowerThirdJewel
                 , lowerEscJewel
                 , lowerAutoJewel
                 , lowerForkJewel
                 , lowerBalJewel
                 , lowerEndstone
                 , Diashock.frame balXY False
                 , Member 0 "banking" (Fuse [ bankPin -1, bankPin 1 ])
                 ]
                    ++ KeylessSubsystem.plateDialPosts
                    ++ CalendarSubsystem.plateCalendarPosts
                )
    in
    { id = "main-plate"
    , reference = "Base datum"
    , name = "Main plate with tubes & lower jewels"
    , catalogueStep = 0
    , material = NickelSilver
    , solid = solid
    , datums =
        [ Plane "dial-face" 0
        , Plane "train-datum" (mm plateTopZ)
        , Plane "engraving-land" PlateDeck.eastHeight
        , Plane "bridge-seat" PlateDeck.bridgeSeat
        , Plane "pallet-tube-datum" 2.08
        , Axis "escape-arbor" ( ex, ey, 0 ) ( 0, 0, 1 )
        , Axis "fork-arbor" ( fx, fy, 0 ) ( 0, 0, 1 )
        , Axis "balance-arbor" ( bx, by, 0 ) ( 0, 0, 1 )
        ]
    , dimensions =
        [ ( "Outside diameter", Documented 27.4 (ServiceManual 1 "Outside diameter") )
        , ( "Casing diameter", Documented 27.0 (ServiceManual 1 "Casing diameter") )
        , ( "Train datum height", plateTopZ )
        , ( "Pallet tube seating datum (013 186/198)", Inferred 1.36 "Stand-off tubes support the pallet cock" )
        , ( "Lower escape jewel bore Ø (011 528)", Inferred (2 * mm escapeJewelBore) "0.016 mm diametral sideshake" )
        , ( "Lower fork jewel bore Ø (011 505)", Inferred (2 * mm forkJewelBore) "0.016 mm diametral sideshake" )
        , ( "Lower Diashock bore Ø (014 295)", Inferred (2 * mm balanceJewelBore) "0.013 mm diametral sideshake" )
        ]
    , color = 0x00A7ACB5
    , pivotX = 0
    , pivotY = 0
    }



-- PART 2: ESCAPE WHEEL AND PINION (Fig. 46 · 251 012)


escapeWheelPart : Perturbation -> Part
escapeWheelPart p =
    let
        ( ex, ey ) =
            escXY

        zOff =
            p.escapeWheelZMm

        toothPts i =
            let
                a =
                    tau * toFloat i / 15

                raw =
                    Contact.tooth a

                simplified =
                    case List.reverse raw of
                        h :: l :: rest ->
                            h :: l :: sampleEvery 4 rest

                        other ->
                            other
            in
            List.reverse simplified

        wheelOutline =
            List.range 0 14
                |> List.concatMap toothPts
                |> scalePath leverScale

        spokeHole i =
            let
                a =
                    tau * toFloat i / 4

                sector r half n =
                    List.range 0 n |> List.map (\k -> polar (r * leverScale) (a - half + 2 * half * toFloat k / toFloat n))
            in
            sector 0.97 (pi / 4 - 0.075) 12 ++ List.reverse (sector 0.3 (pi / 4 - 0.21) 6)

        wheelLocal =
            Prism
                { outline = wheelOutline
                , holes = List.range 0 3 |> List.map spokeHole
                , zMin = 0.82 + zOff
                , height = 0.18
                }

        -- 7-leaf escape pinion ABOVE escape wheel blade (z = 1.98..2.18 mm, matching Seiko_7009A_Raederwerk_seitlich.jpg!)
        pinionOutline =
            Cycloid.cadOutline 7 84 ((Train.pitch (Train.fourth 21600)).pinion * scaleMm)

        pinionLocal =
            Prism
                { outline = pinionOutline
                , holes = []
                , zMin = 1.98 + zOff
                , height = 0.2
                }

        lockAngle =
            axisAngle + entryLockSample.escape

        arbor =
            escapeArborSolid escXY zOff

        escLine =
            atan2 ey ex

        pinionAngle =
            escLine + pi

        solid =
            Fuse
                [ Member 46 "pivot" arbor
                , Cut (Transform { x = ex, y = ey, z = 0, rz = lockAngle, solid = wheelLocal }) [ arbor ]
                , Cut (Transform { x = ex, y = ey, z = 0, rz = pinionAngle, solid = pinionLocal }) [ arbor ]
                ]
    in
    { id = "escape-wheel"
    , reference = "251 012"
    , name = "Escape wheel and pinion"
    , catalogueStep = 46
    , material = HardenedSteel
    , solid = solid
    , datums =
        [ Axis "arbor" ( ex, ey, 0 ) ( 0, 0, 1 )
        , Plane "wheel-midplane" (0.91 + zOff)
        , Plane "pinion-midplane" (2.08 + zOff)
        ]
    , dimensions =
        [ ( "Tooth count", Documented 15 (PublishedSpec "15-tooth Swiss club-tooth lever wheel") )
        , ( "Wheel outer diameter", Measured (2 * 1.47 * leverScale) 0.08 (TeardownPhoto "17jewels.info + supplied 251 012 macro") )
        , ( "Wheel thickness", Estimated 0.18 "Steel club-tooth escape wheel blade" )
        , ( "Pinion leaf count", Inferred 7 "84:7 = 12:1 for 21,600 vph" )
        , ( "Straight pivot Ø", Estimated (2 * mm escapePivotRadius) "Straight cylindrical pivots with 0.035 mm congé fillets" )
        , ( "Arbor overall length", Estimated 1.835 "Lower tip z=0.525 to upper tip z=2.360 mm" )
        ]
    , color = 0x00E2E6EC
    , pivotX = ex
    , pivotY = ey
    }



-- PART 3: HOLLOWED JEWELLED PALLET FORK AND STAFF (Fig. 34 · 301 009)


palletForkPart : Part
palletForkPart =
    let
        ( fx, fy ) =
            forkXY

        lockAngle =
            axisAngle + entryLockSample.fork

        profile path =
            scalePath leverScale path

        blank z thickness path =
            Prism { outline = profile path, holes = [], zMin = z, height = thickness }

        rivetX =
            PalletFork.dartX * leverScale

        stamping =
            Prism
                { outline = profile PalletFork.outline
                , holes = List.map profile PalletFork.eyes
                , zMin = 1.04
                , height = 0.18
                }

        body =
            Cut (Fuse [ stamping, blank 0.8 0.24 (PalletFork.cheek 1), blank 0.8 0.24 (PalletFork.cheek -1) ])
                ([ Cylinder { x = 0, y = 0, radius = 0.21, zMin = 1, height = 0.27, bore = 0 }, Cylinder { x = rivetX, y = 0, radius = 0.091, zMin = 1, height = 0.27, bore = 0 } ]
                    ++ List.map (blank 1.136 0.114) PalletFork.channels
                )

        dart =
            blank 0.85 0.1 PalletFork.dart

        rivet =
            Revolve { x = rivetX, y = 0, z = 0, profile = [ ( 0, 0.846 ), ( 0.147, 0.846 ), ( 0.173, 0.864 ), ( 0.173, 1.006 ), ( 0.091, 1.006 ), ( 0.091, 1.22 ), ( 0.154, 1.22 ), ( 0.162, 1.236 ), ( 0.147, 1.25 ), ( 0.117, 1.255 ), ( 0.098, 1.245 ), ( 0, 1.245 ) ] }

        -- Break only the exposed edges, outside the club tooth's contact band.
        facet ( x, y ) ( u, v ) =
            let
                length =
                    sqrt ((u - x) ^ 2 + (v - y) ^ 2)
            in
            Transform
                { x = x
                , y = y
                , z = 0
                , rz = atan2 (v - y) (u - x)
                , solid =
                    AlongX 0
                        (Prism
                            { outline = [ ( -0.75, -0.05 ), ( -0.84, 0.04 ), ( -1.0, 0.04 ), ( -1.09, -0.05 ), ( -1.09, 0.08 ), ( -0.75, 0.08 ) ]
                            , holes = []
                            , zMin = -0.1
                            , height = length + 0.2
                            }
                        )
                }

        stone side =
            let
                points =
                    profile (Contact.pallet side)

                facets =
                    List.map2 facet points (List.drop 1 points ++ List.take 1 points)
            in
            Paint 0x00E84B8A (Cut (Prism { outline = points, holes = [], zMin = 0.78, height = 0.28 }) facets)

        forkLocal =
            Fuse [ body, Member 34 "guard-dart" (Cut (Fuse [ dart, rivet, blank 0.99 0.05 PalletFork.dartFoot ]) []), stone -1, stone 1 ]

        staff =
            forkStaffSolid forkXY

        solid =
            Fuse
                [ Member 34 "pivot" staff
                , Transform { x = fx, y = fy, z = 0, rz = lockAngle, solid = forkLocal }
                ]
    in
    { id = "pallet-fork"
    , reference = "301 009"
    , name = "Jewelled pallet fork with safety dart"
    , catalogueStep = 34
    , material = HardenedSteel
    , solid = solid
    , datums =
        [ Axis "staff-arbor" ( fx, fy, 0 ) ( 0, 0, 1 )
        , Plane "pallet-stone-midplane" 0.92
        , Plane "fork-slot-midplane" 1.13
        ]
    , dimensions =
        [ ( "Banking travel", Estimated 10.0 "±5° symmetric banking span" )
        , ( "Draw recoil", Estimated 0.22 "0.22° locking-face draw" )
        , ( "Pallet stone height", Estimated 0.28 "Straddles 0.18 mm escape wheel with 0.04 mm overhang" )
        , ( "Straight pivot Ø", Estimated (2 * mm forkPivotRadius) "Straight cylindrical pivots with 0.035 mm congé fillets" )
        , ( "Channel depth", Estimated 0.084 "Recessed branches and shank with a continuous reverse face" )
        ]
    , color = 0x00C6CEDB
    , pivotX = fx
    , pivotY = fy
    }



-- PART 4: SCULPTED PALLET COCK (Fig. 33 · 161 004, seated on tubes 013 186 / 013 198!)


palletCockPart : Perturbation -> Part
palletCockPart p =
    let
        ( fx, fy ) =
            forkXY

        ( s1x, s1y ) =
            palletScrew1XY

        ( s2x, s2y ) =
            palletScrew2XY

        zOff =
            p.palletCockZMm

        zBridgeBottom =
            1.36 + zOff

        bridgeH =
            0.3

        -- The screw seats are flat-bottomed. The long arm has a second shallow rim.
        counterbore ( x, y ) rim =
            let
                top =
                    zBridgeBottom + bridgeH
            in
            Revolve
                { x = x
                , y = y
                , z = top
                , profile =
                    [ ( 0.4, -0.06 ), ( 0.8, -0.06 ), ( 0.825, -0.05 ), ( 0.825, -0.037 ), ( 0.85, -0.024 ), ( rim, -0.024 ), ( rim + 0.025, 0 ), ( rim + 0.025, 0.025 ), ( 0.4, 0.025 ) ]
                }

        clearance ( x, y ) =
            Revolve { x = x, y = y, z = zBridgeBottom, profile = [ ( 0, -0.03 ), ( 0.62, -0.03 ), ( 0.62, 0 ), ( 0.555, 0.045 ), ( 0.555, bridgeH + 0.03 ), ( 0, bridgeH + 0.03 ) ] }

        ( reliefX, reliefY ) =
            backMm 488 471

        cockPlate =
            Prism
                { outline = scalePath scaleMm Plates.forkOutline
                , holes = []
                , zMin = zBridgeBottom
                , height = bridgeH
                }

        s1Clear =
            clearance ( s1x, s1y )

        s2Clear =
            clearance ( s2x, s2y )

        jewelSeatCut =
            Cylinder { x = fx, y = fy, zMin = zBridgeBottom - 0.05, radius = 0.46, height = bridgeH + 0.1, bore = 0 }

        body =
            Cut cockPlate
                [ s1Clear
                , s2Clear
                , jewelSeatCut
                , Machining.spotface forkXY (zBridgeBottom + bridgeH) 0.525 0.045
                , counterbore palletScrew1XY 0.86
                , counterbore palletScrew2XY 0.96
                , Revolve { x = reliefX, y = reliefY, z = zBridgeBottom, profile = [ ( 0, -0.05 ), ( 2.83, -0.05 ), ( 2.83, 0 ), ( 2.78, 0.03 ), ( 0, 0.03 ) ] }
                ]

        upperForkJewel =
            holeJewelSolid forkXY (zBridgeBottom + 0.03) 0.46 (mm forkJewelBore) 0.2

        solid =
            Fuse [ body, upperForkJewel ]
    in
    { id = "pallet-cock"
    , reference = "161 004"
    , name = "Pallet cock (sculpted crescent)"
    , catalogueStep = 33
    , material = NickelSilver
    , solid = solid
    , datums =
        [ Plane "seating-plane" zBridgeBottom
        , Plane "top-clamp-plane" (zBridgeBottom + bridgeH - 0.06)
        , Axis "upper-fork-jewel" ( fx, fy, 0 ) ( 0, 0, 1 )
        ]
    , dimensions =
        [ ( "Seating datum on tubes 013 186/198", Inferred zBridgeBottom "Flat crescent plate resting on main-plate stand-off tubes" )
        , ( "Bridge thickness", Estimated bridgeH "Nickel-silver pallet cock web" )
        , ( "Upper fork jewel bore Ø (011 505)", Inferred (2 * mm forkJewelBore) "Matches lower jewel bore" )
        , ( "Screw clearance bore Ø", Inferred 1.11 "Piercing beneath the 012 066 head seat" )
        ]
    , color = 0x008F96A2
    , pivotX = fx
    , pivotY = fy
    }



-- PART 5: PALLET COCK SCREWS (Fig. 32 · 012 066, 2 pcs)


palletScrewsPart : Perturbation -> Part
palletScrewsPart p =
    let
        zOff =
            p.palletCockZMm

        zClamp =
            1.66 + zOff

        rShank =
            mm palletScrewRadius

        rHead =
            mm palletScrewHeadRadius

        makeScrew ( sx, sy ) =
            let
                shankAndHead =
                    Revolve
                        { x = sx
                        , y = sy
                        , z = 0
                        , profile =
                            Machining.screwMeridian
                                { zTip = 0.35 + zOff
                                , zClamp = zClamp - 0.06
                                , zTop = zClamp + 0.19
                                , rMajor = rShank
                                , rMinor = rShank - 0.065
                                , pitch = 0.175
                                , rHead = rHead
                                , chamfer = 0.03
                                }
                        }

                slotCut =
                    Machining.driverSlot ( sx, sy ) 0 { radius = rHead, width = 0.22, face = zClamp + 0.19, floor = zClamp + 0.05 }
            in
            Cut shankAndHead [ slotCut ]

        solid =
            Fuse [ makeScrew palletScrew1XY, makeScrew palletScrew2XY ]
    in
    { id = "pallet-screws"
    , reference = "012 066"
    , name = "Pallet cock screws (2 pcs)"
    , catalogueStep = 32
    , material = HardenedSteel
    , solid = solid
    , datums =
        [ Axis "screw-1" ( Tuple.first palletScrew1XY, Tuple.second palletScrew1XY, 0 ) ( 0, 0, 1 )
        , Axis "screw-2" ( Tuple.first palletScrew2XY, Tuple.second palletScrew2XY, 0 ) ( 0, 0, 1 )
        , Plane "clamp-face" (zClamp - 0.06)
        ]
    , dimensions =
        [ ( "Nominal thread Ø", Estimated (2 * rShank) "M0.70 screw (012 066 profile on guide p. 4)" )
        , ( "Head diameter", Estimated (2 * rHead) "Wide thin flat cheese head" )
        , ( "Thread engagement", Inferred (mm plateTopZ - (0.35 + zOff)) "Engages main plate tapped bore without bottoming" )
        , ( "Head top height", Inferred (zClamp + 0.19) "Clears balance wheel rim underside" )
        ]
    , color = 0x005B78A4
    , pivotX = Tuple.first palletScrew1XY
    , pivotY = Tuple.second palletScrew1XY
    }



-- PART 6: BALANCE COMPLETE WITH CONTINUOUS SPIRAL HAIRSPRING (Fig. 31 · 310 020)


springTurns : Float
springTurns =
    13


springStart : Float
springStart =
    studAngle + springTurns * tau + 0.55


{-| Continuous Archimedean spiral hairspring ribbon opening into an outer
terminal curve passing between the 341 007 curb pins and terminating at the stud.
-}
spiralRibbonSolid : Float -> Float -> Solid
spiralRibbonSolid zMin height =
    let
        steps =
            round (springTurns * 64)

        r0 =
            0.46

        rEnd =
            coilRadius

        halfW =
            0.015

        startAngle =
            springStart

        -- The terminal bend passes between the curb pins before it reaches the stud.
        centerPoint i =
            let
                u =
                    toFloat i / toFloat steps

                remaining =
                    (1 - u) * (startAngle - studAngle)

                r =
                    if remaining < regulatorAngle - studAngle then
                        studRadiusMm - (studRadiusMm - curbRadiusMm) * remaining / (regulatorAngle - studAngle)

                    else
                        r0 + (rEnd - r0) * u + (curbRadiusMm - rEnd + (rEnd - r0) * (regulatorAngle - studAngle) / (startAngle - studAngle)) * max 0 (1 - (remaining - (regulatorAngle - studAngle)) / 0.46)

                a =
                    studAngle + remaining
            in
            polar r a

        pts =
            List.range 0 steps |> List.map centerPoint

        tangents =
            let
                seg ( ax, ay ) ( bx, by ) =
                    atan2 (by - ay) (bx - ax)

                firsts =
                    List.map2 seg pts (List.drop 1 pts)
            in
            firsts ++ List.drop (steps - 1) firsts

        side sign =
            List.map2 (\( x, y ) a -> ( x + sign * halfW * sin a, y - sign * halfW * cos a )) pts tangents

        ribbonOutline =
            side 1 ++ List.reverse (side -1)

        -- The stud passes through the holder; the screw bears on its side.
        ( sx, sy ) =
            polar studRadiusMm studAngle

        studBlock =
            Machining.bevelRing ( sx, sy ) (zMin - 0.04) 0 0.31 (4.008 - zMin + 0.04) 0.035
    in
    Fuse
        [ Member 31 "hairspring" (Prism { outline = ribbonOutline, holes = [], zMin = zMin, height = height })
        , Member 31 "stud" (Paint 0x00B0AFA7 studBlock)
        ]


balanceCompletePart : Perturbation -> Part
balanceCompletePart p =
    let
        ( bx, by ) =
            balXY

        zRim =
            p.balanceRimZMm

        lockAngle =
            axisAngle + entryLockSample.balance

        rimOuterR =
            balanceRadius

        rimInnerR =
            balanceRadius * 0.87

        rimSolid =
            let
                ri =
                    rimInnerR

                ro =
                    rimOuterR
            in
            Revolve
                { x = 0
                , y = 0
                , z = rimTop - rimThickness + zRim
                , profile =
                    [ ( ri, 0.054 )
                    , ( ri + 0.054, 0 )
                    , ( ro - 0.054, 0 )
                    , ( ro, 0.054 )
                    , ( ro, 0.345 )
                    , ( ro - 0.038, 0.391 )
                    , ( ro - 0.09, rimThickness )
                    , ( ri + 0.09, rimThickness )
                    , ( ri + 0.035, 0.385 )
                    , ( ri, 0.345 )
                    ]
                }

        armHub =
            Machining.bevelRing ( 0, 0 ) (rimTop - 0.34 + zRim) 0.27 0.62 0.34 0.04

        -- Tapered 2-arm Glucydur spoke profile with hub & rim fillets (Seiko_7009A_ohne_Rotor.jpg)
        taperedSpoke =
            let
                halfArm =
                    let
                        flank =
                            curve ( 0.35, 0.43 ) ( 0.82, 0.27 ) ( 1.65, 0.27 ) ( rimInnerR - 0.65, 0.36 )
                                ++ List.drop 1 (curve ( rimInnerR - 0.65, 0.36 ) ( rimInnerR - 0.19, 0.395 ) ( rimInnerR - 0.12, 0.49 ) ( rimInnerR + 0.04, 0.54 ))
                    in
                    flank ++ List.map (\( x, y ) -> ( x, -y )) (List.reverse flank)

                mirror =
                    List.map (\( x, y ) -> ( -x, -y )) halfArm
            in
            Fuse
                [ Prism { outline = halfArm, holes = [], zMin = spokeBottom + zRim, height = rimTop - spokeBottom }
                , Prism { outline = mirror, holes = [], zMin = spokeBottom + zRim, height = rimTop - spokeBottom }
                ]

        safetyOutline =
            PalletFork.safety
                |> sampleEvery 2
                |> scalePath leverScale

        safetyRoller =
            Prism { outline = safetyOutline, holes = [], zMin = 0.82, height = 0.16 }

        impulseTable =
            Cylinder { x = 0, y = 0, zMin = 1.26, radius = 0.44 * leverScale, height = 0.12, bore = 0.175 }

        jewelRx =
            0.057 * leverScale

        jewelRy =
            0.058 * leverScale

        jewelX =
            Lever.rollerRadius * leverScale

        -- True D-shaped impulse jewel (331 005): flat face outward (+x, facing pallet staff),
        -- rounded back inward (-x, facing balance staff).
        jewelOutline =
            let
                flatX =
                    jewelX + 0.013 * leverScale

                backArc =
                    List.range 0 12
                        |> List.map
                            (\i ->
                                let
                                    a =
                                        (pi / 2 - 0.18) + (pi + 0.36) * toFloat i / 12
                                in
                                ( jewelX + jewelRx * cos a, jewelRy * sin a )
                            )
            in
            ( flatX, jewelRy * 0.88 ) :: backArc ++ [ ( flatX, -jewelRy * 0.88 ) ]

        impulseJewel =
            Paint 0x00E84B8A (Prism { outline = jewelOutline, holes = [], zMin = 1.03, height = 0.24 })

        -- The split is opposite the inner terminal. Two shoulders capture
        -- the 0.12 mm ribbon without cutting into the staff journal.
        collet =
            let
                blank =
                    Revolve
                        { x = 0
                        , y = 0
                        , z = zRim
                        , profile =
                            [ ( 0.2, 2.74 )
                            , ( 0.49, 2.74 )
                            , ( 0.5, 2.75 )
                            , ( 0.5, 2.76 )
                            , ( 0.42, 2.76 )
                            , ( 0.42, 2.88 )
                            , ( 0.5, 2.88 )
                            , ( 0.5, 2.89 )
                            , ( 0.49, 2.9 )
                            , ( 0.2, 2.9 )
                            ]
                        }

                slit =
                    Prism { outline = [ ( -0.6, -0.056 ), ( -0.16, -0.024 ), ( -0.16, 0.024 ), ( -0.6, 0.056 ) ], holes = [], zMin = 2.72 + zRim, height = 0.2 }
            in
            Member 31 "collet" (Paint 0x00E5B65F (Transform { x = bx, y = by, z = 0, rz = springStart, solid = Cut blank [ slit ] }))

        -- True continuous blued-steel spiral hairspring ribbon lower down the balance staff (z = 2.76..2.88 mm!)
        hairspring =
            Paint 0x003D5E96 (Transform { x = bx, y = by, z = 0, rz = 0, solid = spiralRibbonSolid (2.76 + zRim) 0.12 })

        wheelAndRollers =
            Fuse [ Member 31 "rim" (Fuse [ rimSolid, armHub, taperedSpoke ]), Member 31 "roller" (Fuse [ Paint 0x00C6CEDB safetyRoller, impulseTable, impulseJewel ]) ]

        staff =
            Member 31 "staff" (Paint 0x00DCE1E8 (balanceStaffSolid balXY p))

        solid =
            Fuse
                [ staff
                , Transform { x = bx, y = by, z = 0, rz = lockAngle, solid = wheelAndRollers }
                , collet
                , hairspring
                ]
    in
    { id = "balance-complete"
    , reference = "310 020"
    , name = "Balance complete with spiral hairspring"
    , catalogueStep = 31
    , material = GlucydurBrass
    , solid = solid
    , datums =
        [ Axis "balance-staff" ( bx, by, 0 ) ( 0, 0, 1 )
        , Plane "rim-midplane" (rimTop - rimThickness / 2 + zRim)
        , Plane "roller-jewel-midplane" 1.15
        , Plane "hairspring-midplane" (2.82 + zRim)
        , PointDatum "hairspring-stud" ( Tuple.first studXY, Tuple.second studXY, 3.3 + zRim )
        ]
    , dimensions =
        [ ( "Balance outer diameter", Measured (2 * rimOuterR) 0.15 (TeardownPhoto "Two-arm smooth tapered Glucydur rim") )
        , ( "Rim thickness", Estimated rimThickness "Annular balance rim" )
        , ( "Collet bore Ø", Inferred 0.4 "Seats on the 315 008 journal; split estimated from WatchMaterial 310-020" )
        , ( "Active coil radius", Inferred coilRadius "Regular coils reach about 57% of the rim radius on the uncovered 7009A" )
        , ( "Spring turns", Estimated springTurns "Approximate from 310-020 spring-side photograph" )
        , ( "Lift angle", Documented 53.0 (PublishedSpec "Seiko 7009A 53° lift angle") )
        , ( "Conical balance pivot Ø (315 008)", Estimated (2 * mm (balancePivotRadius p)) "Domed tips + trumpet fillets" )
        , ( "Roller jewel radius (331 005)", Inferred jewelX "Derived from 53° lift and 10° banking span" )
        , ( "Hairspring outer stud radius", Inferred studRadiusMm "Terminal curve passes curb pins into 345 007 stud holder" )
        ]
    , color = 0x00E4B254
    , pivotX = bx
    , pivotY = by
    }



-- PART 7: SCULPTED BALANCE COCK WITH REGULATOR (341 007), STUD HOLDER (345 007) & 3-LOBED DIASHOCK (014 217)


balanceCockPart : Part
balanceCockPart =
    let
        ( bx, by ) =
            balXY

        ( sbx, sby ) =
            balanceScrewXY

        ( stx, sty ) =
            balanceSteadyXY

        -- Real Seiko 171 022 upper balance cock silhouette from Plates.cockOutline (Seiko_7009A_ohne_Rotor.jpg!)
        cockUpperOutline =
            Plates.cockOutline
                |> scalePath scaleMm

        upperCock =
            Fuse
                [ Prism { outline = cockUpperOutline, holes = [], zMin = 3.55, height = 0.4 }
                , Prism { outline = scalePath scaleMm PlateDeck.balanceFoot, holes = [], zMin = PlateDeck.bridgeSeat, height = 3.55 - PlateDeck.bridgeSeat }
                ]

        -- Cut upper Diashock housing bore, M1.00 screw clearance bore, and steady-pin locating bore
        diashockCut =
            Cylinder { x = bx, y = by, zMin = 3.5, radius = 1.24, height = 0.55, bore = 0 }

        screwHoleCut =
            Cylinder { x = sbx, y = sby, zMin = PlateDeck.bridgeSeat - 0.01, radius = mm balanceScrewRadius + 0.04, height = 4.05 - PlateDeck.bridgeSeat, bore = 0 }

        -- Machined circular counterbore dimple recessing the 012 420 screw head flush into 171 022!
        screwCounterbore =
            Cylinder { x = sbx, y = sby, zMin = 3.78, radius = mm balanceScrewHeadRadius + 0.08, height = 0.25, bore = 0 }

        steadyHoleCut =
            Cylinder { x = stx, y = sty, zMin = PlateDeck.bridgeSeat - 0.01, radius = 0.45, height = 4.05 - PlateDeck.bridgeSeat, bore = 0 }

        -- One cutter, indexed about the staff. Cross strokes are tangent to the scale.
        graduation radius bearing len tangent =
            let
                a =
                    Layout.orientation - pi / 2 + degrees bearing

                width =
                    0.116
            in
            Transform
                { x = bx + radius * cos a
                , y = by + radius * sin a
                , z = 0
                , rz =
                    if tangent then
                        a + pi / 2

                    else
                        a
                , solid =
                    Prism
                        { outline = roundedRect 5 len width (width / 2)
                        , holes = []
                        , zMin = 3.909
                        , height = 0.09
                        }
                }

        scaleTick angle len =
            graduation (2.88 + len / 2) angle len False

        graduations =
            [ graduation 4.66 -17 1.045 True
            , graduation 4.66 17 1.045 True
            , graduation 4.66 17 1.045 False
            , scaleTick -18 0.74
            , scaleTick 0 1.28
            , scaleTick 18 0.74
            ]

        cockBody =
            Cut upperCock ([ studHolder, diashockCut, screwHoleCut, screwCounterbore, steadyHoleCut ] ++ graduations)

        -- Pressed upper Diashock: 014 293 frame + 014 295 olive hole jewel + 011 220 domed cap jewel + 014 217 3-lobed retaining spring!
        diashockFrame =
            Diashock.frame balXY True

        upperBalJewel =
            holeJewelSolid balXY 3.63 0.69 (mm balanceJewelBore) 0.19

        upperEndstone =
            capJewelSolid balXY 3.85 0.68 True

        regulator blank =
            let
                inset =
                    if blank then
                        0

                    else
                        0.08

                outer =
                    2.14 - inset

                inner =
                    1.56 + inset

                a =
                    degrees -82

                b =
                    degrees 232

                cap angle start =
                    translatePath (polar 1.85 angle) (Geometry.arc (0.29 - inset) start (start + pi) 20)
                        |> List.drop 1
                        |> List.take 19

                ring =
                    Geometry.arc outer a b 100 ++ cap b b ++ Geometry.arc inner b a 100 ++ cap a (a + pi)

                z =
                    if blank then
                        3.95

                    else
                        4.061

                plate path =
                    Prism
                        { outline = path
                        , holes = []
                        , zMin = z
                        , height =
                            if blank then
                                0.111

                            else
                                0.014
                        }

                arm =
                    translatePath ( 2.96, 0 ) (roundedRect 5 (2.48 - 2 * inset) (1.18 - 2 * inset) (0.575 - inset))
            in
            Member 29
                (if blank then
                    "regulator-edge"

                 else
                    "regulator-face"
                )
                (Cut
                    (Fuse
                        [ Transform { x = bx, y = by, z = 0, rz = Layout.orientation, solid = plate ring }
                        , Transform { x = bx, y = by, z = 0, rz = regulatorAngle, solid = plate arm }
                        ]
                    )
                    []
                )

        regulatorBody =
            regulator True

        pointer =
            Transform { x = bx, y = by, z = 0, rz = Layout.orientation, solid = Prism { outline = [ ( 1.27, -1.6 ), ( 1.85, -1.22 ), ( 2.36, -2.09 ), ( 2.32, -2.13 ) ], holes = [], zMin = 3.95, height = 0.088 } }

        curbPin offset =
            let
                center =
                    \r -> ( bx + r * cos regulatorAngle, by + r * sin regulatorAngle )

                ( x, y ) =
                    center (curbRadiusMm + offset)
            in
            Paint 0x00DFB054
                (Fuse
                    [ Cylinder { x = x, y = y, zMin = 2.72, radius = 0.057, height = 1.23, bore = 0 }
                    , Machining.bevelRing (center (curbRadiusMm + 2.5 * offset)) 4.075 0 0.207 0.053 0.026
                    ]
                )

        studHolder =
            let
                ( sx, sy ) =
                    studXY

                arm =
                    Transform { x = bx, y = by, z = 0, rz = studAngle, solid = Prism { outline = translatePath ( 2.65, 0 ) (roundedRect 5 2.7 1.5 0.3), holes = [], zMin = 3.7, height = 0.24 } }

                boss =
                    Transform { x = sx, y = sy, z = 0, rz = studAxis, solid = Prism { outline = roundedRect 5 1.81 1.51 0.54, holes = [], zMin = 3.42, height = 0.52 } }

                socket =
                    Cylinder { x = sx, y = sy, zMin = 3.4, radius = 0.326, height = 0.6, bore = 0 }

                bore =
                    atStud (TurnedX { z = studZ, profile = [ ( 0, 0 ), ( 0.155, 0 ), ( 0.155, 1.1 ), ( 0, 1.1 ) ] })
            in
            Cut (Fuse [ arm, boss ]) [ socket, bore ]

        solid =
            Fuse
                [ cockBody
                , diashockFrame
                , upperBalJewel
                , upperEndstone
                , Paint 0x00B0AFA7 (Machining.bevelRing balXY 3.95 1.24 1.536 0.154 0.035)
                , Cut pointer [ regulatorBody ]
                , regulatorBody
                , regulator False
                , Member 29 "curb-pins" (Fuse [ curbPin 0.14, curbPin -0.14 ])
                , studHolder
                ]
    in
    { id = "balance-cock"
    , reference = "171 022"
    , name = "Balance cock, regulator & Diashock"
    , catalogueStep = 29
    , material = NickelSilver
    , solid = solid
    , datums =
        [ Plane "foot-seating-plane" PlateDeck.bridgeSeat
        , Plane "underside-plane" 3.55
        , Plane "top-plane" 4.08
        , Axis "upper-diashock" ( bx, by, 0 ) ( 0, 0, 1 )
        , Axis "stud-screw-axis" ( Tuple.first studXY, Tuple.second studXY, studZ ) ( cos studAxis, sin studAxis, 0 )
        ]
    , dimensions =
        [ ( "Movement max height", movementMaxHeight )
        , ( "Sculpted cock top height", Inferred 4.08 "Leaves 0.82 mm above cock for automatic rotor" )
        , ( "Cock underside height", Estimated 3.55 "0.40 mm over rim, 0.17 mm over spiral hairspring" )
        , ( "Upper Diashock bore Ø (014 295)", Inferred (2 * mm balanceJewelBore) "0.013 mm diametral sideshake" )
        , ( "Upper endstone plane (011 220)", Inferred 3.85 "0.015 mm axial clearance above upper balance pivot tip" )
        , ( "Regulator curb-pin gap (341 007)", Inferred 0.17 "Straddles 0.044 mm hairspring ribbon without pinching" )
        ]
    , color = 0x0099A1AE
    , pivotX = bx
    , pivotY = by
    }



-- PART 8: BALANCE COCK SCREW (Fig. 28 · 012 420, separate verified part!)


balanceScrewPart : Part
balanceScrewPart =
    let
        ( sbx, sby ) =
            balanceScrewXY

        rHead =
            mm balanceScrewHeadRadius

        body =
            Revolve
                { x = sbx
                , y = sby
                , z = 0
                , profile =
                    Machining.screwMeridian
                        { zTip = 1.51
                        , zClamp = 3.78
                        , zTop = 3.98
                        , rMajor = mm balanceScrewRadius
                        , rMinor = mm balanceScrewRadius - 0.065
                        , pitch = 0.18
                        , rHead = rHead
                        , chamfer = 0.03
                        }
                }

        slotCut =
            Machining.driverSlot balanceScrewXY (Layout.orientation + degrees 68) { radius = rHead, width = 0.22, face = 3.98, floor = 3.832 }

        solid =
            Cut body [ slotCut ]
    in
    { id = "balance-screw"
    , reference = "012 420"
    , name = "Balance cock screw"
    , catalogueStep = 28
    , material = HardenedSteel
    , solid = solid
    , datums =
        [ Axis "screw-axis" ( sbx, sby, 0 ) ( 0, 0, 1 )
        , Plane "clamp-face" 3.78
        ]
    , dimensions =
        [ ( "Nominal thread Ø", Estimated (2 * mm balanceScrewRadius) "012 420 narrow-head bridge screw" )
        , ( "Cheese head Ø", Estimated (2 * rHead) "Narrow tall slotted head matching p. 4 elevation" )
        , ( "Shank length", Estimated 2.27 "Shared 012 420 beneath the bearing face" )
        , ( "Head top height", Inferred 3.98 "Clamps the counterbore at 3.78 mm" )
        ]
    , color = 0x006680AC
    , pivotX = sbx
    , pivotY = sby
    }



-- PART 9: STUD SCREW (Fig. 30 · 012 123, separate verified part!)


studScrewPart : Part
studScrewPart =
    let
        ( sx, sy ) =
            studXY

        rMajor =
            mm studScrewRadius

        rMinor =
            rMajor - 0.042

        rHead =
            0.294

        body =
            TurnedX
                { z = studZ
                , profile =
                    [ ( 0, 0.31 ) ]
                        ++ Machining.thread 0.405 0.905 rMinor rMajor 0.094
                        ++ [ ( rHead - 0.025, 0.905 ), ( rHead, 0.93 ), ( rHead, 1.09 ), ( rHead - 0.025, 1.115 ), ( 0, 1.115 ) ]
                }

        slotCut =
            AlongX studZ (Machining.driverSlot ( 0, 0 ) 0 { radius = rHead, width = 0.1, face = 1.115, floor = 0.963 })

        solid =
            atStud (Cut body [ slotCut ])
    in
    { id = "stud-screw"
    , reference = "012 123"
    , name = "Stud screw (pointed tip)"
    , catalogueStep = 30
    , material = HardenedSteel
    , solid = solid
    , datums =
        [ Axis "stud-screw" ( sx, sy, studZ ) ( cos studAxis, sin studAxis, 0 )
        ]
    , dimensions =
        [ ( "Nominal thread Ø", Estimated (2 * rMajor) "Pointed stud screw (012 123), estimated diameter" )
        , ( "Head diameter", Estimated (2 * rHead) "Compact slotted head" )
        , ( "Head top height", Inferred (studZ + rHead) "Transverse head clears rotor" )
        ]
    , color = 0x006C88B5
    , pivotX = sx
    , pivotY = sy
    }



-- MATING RULES (complete 36-pair verification matrix across all 9 M1 parts!)


matingRules : List MatingRule
matingRules =
    [ -- Pivot bearings (running clearance, zero intersection)
      { partA = "main-plate", partB = "escape-wheel", kind = RunningClearance { minMm = 0.004, maxMm = 0.025 }, description = "Lower escape straight pivot in lower 011 528 jewel" }
    , { partA = "main-plate", partB = "pallet-fork", kind = RunningClearance { minMm = 0.004, maxMm = 0.025 }, description = "Lower pallet staff pivot in lower 011 505 jewel" }
    , { partA = "main-plate", partB = "lower-diashock-spring", kind = MustNotTouch { minClearanceMm = 0.005 }, description = "Lower spring has turning clearance beneath lip" }
    , { partA = "balance-cock", partB = "upper-diashock-spring", kind = MustNotTouch { minClearanceMm = 0.005 }, description = "Upper spring has turning clearance beneath lip" }
    , { partA = "date-dial-guard", partB = "lower-diashock-spring", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "Lower Diashock clears guard" }
    , { partA = "oscillating-weight", partB = "upper-diashock-spring", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "Upper Diashock clears rotor" }
    , { partA = "main-plate", partB = "balance-complete", kind = RunningClearance { minMm = 0.003, maxMm = 0.022 }, description = "Lower conical balance pivot in lower Diashock" }
    , { partA = "pallet-cock", partB = "pallet-fork", kind = RunningClearance { minMm = 0.004, maxMm = 0.025 }, description = "Upper pallet staff pivot in 161 004 upper jewel" }
    , { partA = "balance-cock", partB = "balance-complete", kind = RunningClearance { minMm = 0.003, maxMm = 0.022 }, description = "Upper conical balance pivot in upper Diashock" }

    -- Fixed mechanical joints (flush seating/clamping, zero overlap)
    , { partA = "main-plate", partB = "pallet-cock", kind = FixedJoint, description = "161 004 pallet cock seated on tubes 013 186 & 013 198" }
    , { partA = "main-plate", partB = "balance-cock", kind = FixedJoint, description = "171 022 balance cock foot & steady pin on main plate" }
    , { partA = "pallet-cock", partB = "pallet-screws", kind = FixedJoint, description = "012 066 screw heads clamping 161 004 pallet cock" }
    , { partA = "main-plate", partB = "pallet-screws", kind = FixedJoint, description = "012 066 threads engaged inside tubes & main plate" }
    , { partA = "balance-cock", partB = "balance-screw", kind = FixedJoint, description = "012 420 screw head clamping 171 022 balance cock" }
    , { partA = "main-plate", partB = "balance-screw", kind = FixedJoint, description = "012 420 threads engaged in main plate blind bore" }
    , { partA = "balance-cock", partB = "stud-screw", kind = FixedJoint, description = "012 123 stud screw threaded into 345 007 stud holder" }
    , { partA = "balance-complete", partB = "stud-screw", kind = FixedJoint, description = "012 123 pointed tip clamping hairspring stud" }

    -- Working escapement interfaces
    , { partA = "escape-wheel", partB = "pallet-fork", kind = SlidingContact, description = "15 club teeth locking & impulsing entry/exit ruby stones" }
    , { partA = "pallet-fork", partB = "balance-complete", kind = IntermittentContact, description = "Roller jewel & guard dart engaging fork horns and crescent" }

    -- Non-contacting pairs (MustNotTouch with explicit clearance thresholds)
    , { partA = "pallet-cock", partB = "escape-wheel", kind = MustNotTouch { minClearanceMm = 0.03 }, description = "Pallet cock must clear escape wheel & arbor" }
    , { partA = "pallet-cock", partB = "balance-complete", kind = MustNotTouch { minClearanceMm = 0.03 }, description = "Pallet cock must clear balance rim & rollers" }
    , { partA = "pallet-screws", partB = "escape-wheel", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "012 066 screws must clear escape wheel teeth" }
    , { partA = "pallet-screws", partB = "pallet-fork", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "012 066 screws must clear pallet fork branches" }
    , { partA = "pallet-screws", partB = "balance-complete", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "012 066 screw heads must clear balance rim underside" }
    , { partA = "balance-cock", partB = "escape-wheel", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "Balance cock must clear escape wheel" }
    , { partA = "balance-cock", partB = "pallet-fork", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "Balance cock must clear pallet fork" }
    , { partA = "balance-cock", partB = "pallet-cock", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "Balance cock must clear pallet cock" }
    , { partA = "balance-cock", partB = "pallet-screws", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "Balance cock must clear pallet cock screws" }
    , { partA = "escape-wheel", partB = "balance-complete", kind = MustNotTouch { minClearanceMm = 0.05 }, description = "Escape wheel must clear balance rollers & rim" }
    , { partA = "balance-screw", partB = "escape-wheel", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "012 420 screw must clear escape wheel" }
    , { partA = "balance-screw", partB = "pallet-fork", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "012 420 screw must clear pallet fork" }
    , { partA = "balance-screw", partB = "pallet-cock", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "012 420 screw must clear pallet cock" }
    , { partA = "balance-screw", partB = "pallet-screws", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "012 420 screw must clear pallet screws" }
    , { partA = "balance-screw", partB = "balance-complete", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "012 420 screw must clear balance wheel rim" }
    , { partA = "balance-screw", partB = "stud-screw", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "012 420 screw must clear 012 123 stud screw" }
    , { partA = "stud-screw", partB = "main-plate", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "012 123 stud screw stays above main plate" }
    , { partA = "stud-screw", partB = "escape-wheel", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "012 123 stud screw must clear escape wheel" }
    , { partA = "stud-screw", partB = "pallet-fork", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "012 123 stud screw must clear pallet fork" }
    , { partA = "stud-screw", partB = "pallet-cock", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "012 123 stud screw must clear pallet cock" }
    , { partA = "stud-screw", partB = "pallet-screws", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "012 123 stud screw must clear pallet screws" }
    ]



-- VERTICAL STACK VERIFICATION CONSTRAINTS


stackChecks : Perturbation -> List StackCheck
stackChecks p =
    let
        balPivotR =
            mm (balancePivotRadius p)

        balSideshake =
            mm balanceJewelBore - balPivotR

        escSideshake =
            mm escapeJewelBore - mm escapePivotRadius

        forkSideshake =
            mm forkJewelBore - mm forkPivotRadius

        balEndshake =
            (Diashock.flat True - Diashock.flat False) - (3.835 - (Diashock.flat False + 0.015))

        forkShoulderClear =
            (1.36 + p.palletCockZMm) - 1.32

        wheelToForkClear =
            1.04 - (1.0 + p.escapeWheelZMm)

        screwToRimClear =
            (spokeBottom + p.balanceRimZMm) - (1.85 + p.palletCockZMm)

        springToCockClear =
            3.55 - (2.88 + p.balanceRimZMm)

        screwEngagement =
            1.0 - (0.35 + p.palletCockZMm)

        screwBottomClear =
            (0.35 + p.palletCockZMm) - 0.2
    in
    [ { id = "balance-endshake", name = "Balance staff endshake", actualMm = balEndshake, minMm = 0.01, maxMm = 0.045, provenance = "Inferred", note = "Domed pivot tips between upper & lower cap jewels" }
    , { id = "balance-sideshake", name = "Balance pivot radial sideshake", actualMm = balSideshake, minMm = 0.003, maxMm = 0.016, provenance = "Inferred", note = "Conical Ø 0.075 mm pivot in Ø 0.088 mm Diashock bore" }
    , { id = "escape-sideshake", name = "Escape pivot radial sideshake", actualMm = escSideshake, minMm = 0.004, maxMm = 0.018, provenance = "Inferred", note = "Straight Ø 0.110 mm pivot in Ø 0.126 mm ruby bore" }
    , { id = "fork-sideshake", name = "Pallet fork radial sideshake", actualMm = forkSideshake, minMm = 0.004, maxMm = 0.018, provenance = "Inferred", note = "Straight Ø 0.110 mm pivot in Ø 0.126 mm ruby bore" }
    , { id = "fork-shoulder", name = "Fork shoulder to pallet cock", actualMm = forkShoulderClear, minMm = 0.015, maxMm = 0.15, provenance = "Estimated", note = "Upper staff shoulder clears 161 004 underside" }
    , { id = "wheel-fork-z", name = "Escape wheel to fork arm Z gap", actualMm = wheelToForkClear, minMm = 0.015, maxMm = 0.15, provenance = "Estimated", note = "Club teeth run beneath fork arm, squarely on ruby stones" }
    , { id = "fourth-rim-z", name = "Fourth wheel to balance rim Z gap", actualMm = TrainSubsystem.fourthUnderside - (rimTop + p.balanceRimZMm), minMm = 0.05, maxMm = 1, provenance = "Inferred", note = "Balance rim passes beneath the fourth wheel teeth" }
    , { id = "screw-rim-z", name = "Pallet screw heads to balance spokes", actualMm = screwToRimClear, minMm = 0.04, maxMm = 0.6, provenance = "Estimated", note = "012 066 screw heads clear swinging balance spokes" }
    , { id = "spring-cock-z", name = "Spiral hairspring to balance cock", actualMm = springToCockClear, minMm = 0.05, maxMm = 1.0, provenance = "Estimated", note = "Spiral coils clear 171 022 underside" }
    , { id = "screw-thread", name = "012 066 thread engagement", actualMm = screwEngagement, minMm = 0.4, maxMm = 0.8, provenance = "Estimated", note = "Minimum 0.40 mm engagement in main plate" }
    , { id = "screw-bottom", name = "012 066 blind-hole clearance", actualMm = screwBottomClear, minMm = 0.05, maxMm = 0.4, provenance = "Estimated", note = "Screw tip must not bottom out before clamping" }
    ]



-- DYNAMIC ESCAPEMENT CYCLE POSES


dynamicPoses : List DynamicPose
dynamicPoses =
    let
        poseFrom id name studyT expectEsc expectBal =
            let
                beats =
                    Lever.studyTime Lever.amplitude studyT

                s =
                    Lever.sample Lever.amplitude beats

                phaseStr =
                    case s.phase of
                        Lever.Free ->
                            "Free / Lock"

                        Lever.Unlock ->
                            "Unlock (draw recoil)"

                        Lever.Impulse ->
                            if (Contact.contact s.side s.stroke).onClub then
                                "Impulse (on club)"

                            else
                                "Impulse (on stone)"

                        Lever.Drop ->
                            "Drop (free)"

                        Lever.Locked ->
                            "Opposite lock"
            in
            { id = id
            , name = name
            , phase = phaseStr
            , balanceRad = s.balance - entryLockSample.balance
            , forkRad = s.fork - entryLockSample.fork
            , escapeRad = s.escape - entryLockSample.escape
            , expectEscapeForkContact = expectEsc
            , expectForkBalanceContact = expectBal
            }
    in
    [ poseFrom "entry-lock" "1 · Entry lock" 0.0 True False
    , poseFrom "entry-unlock" "2 · Unlock & draw recoil" 0.215 True True
    , poseFrom "entry-impulse-stone" "3 · Impulse on ruby face" 0.45 True True
    , poseFrom "entry-impulse-club" "4 · Impulse on club face" 0.69 True True
    , poseFrom "entry-drop" "5 · Entry drop (free)" 0.812 False True
    , poseFrom "exit-lock" "6 · Exit lock (return)" 1.0 True False
    , poseFrom "exit-impulse" "7 · Exit impulse" 1.52 True True
    , poseFrom "exit-drop" "8 · Exit drop (free)" 1.812 False True
    ]



-- COMPLETE M1 ASSEMBLY (9 verified parts)
-- Independent of the perturbation, so settle the oscillator once.


settled : Dynamics.State
settled =
    Dynamics.advance 21600 12 Dynamics.initial


steadyDeg : Float
steadyDeg =
    Dynamics.amplitude settled * 180 / pi


assembly : Perturbation -> Assembly
assembly p =
    { name = "Seiko 7009A · Mechanical Caliber"
    , maxHeightMm = mm movementMaxHeight
    , parts =
        [ mainPlatePart
        , escapeWheelPart p
        , palletForkPart
        , palletCockPart p
        , palletScrewsPart p
        , balanceCompletePart p
        , balanceCockPart
        , balanceScrewPart
        , studScrewPart
        , Diashock.spring balXY True
        , Diashock.spring balXY False
        ]
            ++ TrainSubsystem.parts
            ++ AutomaticSubsystem.parts
            ++ KeylessSubsystem.parts
            ++ CalendarSubsystem.parts
    , rules = matingRules ++ TrainSubsystem.rules ++ AutomaticSubsystem.rules ++ KeylessSubsystem.rules ++ CalendarSubsystem.rules
    , stackChecks = stackChecks p ++ TrainSubsystem.stackChecks ++ KeylessSubsystem.stackChecks
    , measuredChecks =
        { id = "height-budget", name = "Casing height ≤ 4.90 mm", measure = CasingHeight, minMm = 1.0, maxMm = 4.9, provenance = "Documented", note = "Dial seat to rotor; hand-fitting projections checked separately" }
            :: TrainSubsystem.measuredChecks
            ++ AutomaticSubsystem.measuredChecks
            ++ KeylessSubsystem.measuredChecks
            ++ CalendarSubsystem.measuredChecks
    , dynamicPoses = dynamicPoses
    , drivePoses = CadDrive.samples
    , behaviorChecks = CadDrive.behaviorChecks
    , oscillatorSustained = not settled.stalled && steadyDeg > 180
    , steadyAmplitudeDeg = steadyDeg
    }



-- MONTE CARLO SENSITIVITY ANALYSIS


sensitivity : Float -> Int -> SensitivityReport
sensitivity toleranceMm trials =
    let
        nextSeed s =
            modBy 2147483647 (s * 48271 + 1)

        gauss s =
            let
                s1 =
                    nextSeed s

                s2 =
                    nextSeed s1

                s3 =
                    nextSeed s2

                u n =
                    toFloat n / 2147483647

                val =
                    ((u s1 + u s2 + u s3) / 3 - 0.5) * 2 * toleranceMm
            in
            ( val, s3 )

        step _ acc =
            let
                ( dCock, s1 ) =
                    gauss acc.seed

                ( dEsc, s2 ) =
                    gauss s1

                ( dPivot, s3 ) =
                    gauss s2

                ( dRim, s4 ) =
                    gauss s3

                pert =
                    { palletCockZMm = dCock
                    , escapeWheelZMm = dEsc
                    , balancePivotRadiusMm = dPivot * 0.25
                    , balanceRimZMm = dRim
                    }

                checks =
                    stackChecks pert

                passed check =
                    check.actualMm >= check.minMm && check.actualMm <= check.maxMm

                allPass =
                    List.all passed checks

                valueOf id =
                    checks |> List.filter (\c -> c.id == id) |> List.head |> Maybe.map .actualMm |> Maybe.withDefault 0

                balSide =
                    valueOf "balance-sideshake"

                rimClearance =
                    min (valueOf "fourth-rim-z") (valueOf "screw-rim-z")

                bridgeClr =
                    min (valueOf "fork-shoulder") (min (valueOf "wheel-fork-z") rimClearance)

                failOf id =
                    if not (passed (List.head (List.filter (\c -> c.id == id) checks) |> Maybe.withDefault dummyCheck)) then
                        1

                    else
                        0
            in
            { seed = s4
            , passed =
                acc.passed
                    + (if allPass then
                        1

                       else
                        0
                      )
            , minSide = min acc.minSide balSide
            , minBridge = min acc.minBridge bridgeClr
            , failCock = acc.failCock + failOf "fork-shoulder"
            , failEsc = acc.failEsc + failOf "wheel-fork-z"
            , failPivot = acc.failPivot + failOf "balance-sideshake"
            , failRim = acc.failRim + max (failOf "fourth-rim-z") (failOf "screw-rim-z")
            }

        dummyCheck =
            { id = "", name = "", actualMm = 0, minMm = 0, maxMm = 1, provenance = "", note = "" }

        initAcc =
            { seed = 70091977
            , passed = 0
            , minSide = 999
            , minBridge = 999
            , failCock = 0
            , failEsc = 0
            , failPivot = 0
            , failRim = 0
            }

        final =
            List.foldl step initAcc (List.range 1 trials)

        totalFails =
            max 1 (final.failCock + final.failEsc + final.failPivot + final.failRim)

        share n =
            100 * toFloat n / toFloat totalFails
    in
    { trials = trials
    , passRatePct = 100 * toFloat final.passed / toFloat (max 1 trials)
    , minSideshakeMm = final.minSide
    , minBridgeClearanceMm = final.minBridge
    , drivers =
        [ { parameter = "Pallet cock Z datum", failureSharePct = share final.failCock }
        , { parameter = "Escape wheel Z seat", failureSharePct = share final.failEsc }
        , { parameter = "Balance pivot Ø (315 008)", failureSharePct = share final.failPivot }
        , { parameter = "Balance rim Z seat", failureSharePct = share final.failRim }
        ]
            |> List.sortBy (\d -> -d.failureSharePct)
    }
