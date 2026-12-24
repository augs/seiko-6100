module CalendarSubsystem exposing (dayLeverAngle, measuredChecks, parts, plateCalendarCuts, plateCalendarPosts, rules, weekdayLift)

{-| Dial-side calendar works. The 48:24 and 12:48 stages turn the
driving wheel once per day. Its fingers run in front of the guard;
only the hub passes through the large service aperture.
-}

import Cad exposing (..)
import CadFrame exposing (circlePath, scaleMm, toMm, translatePath)
import CalendarIndex as Index
import CalendarSurvey as Survey
import Cycloid
import DateJumper
import DialMount
import Geometry exposing (Path, Point, arc, polar, tau)
import Guard
import KeylessSubsystem
import Layout
import Machining
import Train


{-| Exact conjugate pitch radius of 271 007 Hour Wheel (`48T`) & 817 024 Intermediate Wheel (`24T`).
Both share exact module `m = 2 * R_hour / 48 = 0.1077 mm`, so exact center distance is `R_hour + R_inter = 3.8775 mm`!
-}
hourPitchRMm : Float
hourPitchRMm =
    (Train.pitch Train.hour).pinion * scaleMm


hourModMm : Float
hourModMm =
    2 * hourPitchRMm / toFloat Train.hour.pinion


interPitchRMm : Float
interPitchRMm =
    toFloat Train.calendar.pinion * hourModMm / 2


calendarXY : Point
calendarXY =
    let
        ( x0, y0 ) =
            toMm Layout.calendar

        ang =
            atan2 y0 x0

        exactDist =
            hourPitchRMm + interPitchRMm
    in
    ( exactDist * cos ang, exactDist * sin ang )


dateWheelXY : Point
dateWheelXY =
    Index.driver


calToDwDist : Float
calToDwDist =
    let
        ( cx, cy ) =
            calendarXY

        ( dx, dy ) =
            dateWheelXY
    in
    sqrt ((dx - cx) ^ 2 + (dy - cy) ^ 2)


dwSharedModMm : Float
dwSharedModMm =
    2 * calToDwDist / toFloat (Train.dateWheel.wheel + Train.dateWheel.pinion)


interPinPitchRMm : Float
interPinPitchRMm =
    toFloat Train.dateWheel.wheel * dwSharedModMm / 2


dwPitchRMm : Float
dwPitchRMm =
    toFloat Train.dateWheel.pinion * dwSharedModMm / 2


dayCorrectorPivotXY : Point
dayCorrectorPivotXY =
    Layout.dialMm 548 295


dayStar14 : Float -> Float -> Path
dayStar14 rTip rRoot =
    let
        n =
            14

        step =
            tau / toFloat n

        -- Leave the working flank straight where the finger and corrector
        -- bear. Blend the gullets below their minimum swept radius.
        toward ( x, y ) ( u, v ) t =
            ( x + t * (u - x), y + t * (v - y) )

        tooth i =
            let
                a =
                    Index.starOffset + toFloat i * step

                tip =
                    polar rTip a

                root =
                    polar rRoot (a + Index.dayFlank * step)

                next =
                    polar rTip (a + step)

                lead =
                    toward root tip 0.2

                exit =
                    toward root next 0.14

                fillet t =
                    toward (toward lead root t) (toward root exit t) t

                back from to t =
                    let
                        ( x, y ) =
                            toward from to t

                        k =
                            1 - 0.36 * t * t * (1 - t)
                    in
                    ( x * k, y * k )

                previous =
                    polar rRoot (a + (Index.dayFlank - 1) * step)
            in
            [ back (toward previous tip 0.14) tip 0.935
            , tip
            , lead
            , fillet 0.25
            , fillet 0.5
            , fillet 0.75
            , exit
            , back exit next 0.22
            , back exit next 0.42
            , back exit next 0.6
            , back exit next 0.785
            ]
    in
    List.concatMap tooth (List.range 0 (n - 1))



-- MAIN PLATE DIAL-SIDE CALENDAR RECESSES & PRESSED TUBES


jumperFace =
    0.235


plateCalendarCuts : List Solid
plateCalendarCuts =
    let
        ( cx, cy ) =
            calendarXY

        ( dx, dy ) =
            dateWheelXY

        sink =
            Machining.dialSeat

        -- Leave a bearing land under each pressed tube.
        postSeat ( x, y ) pilot rim =
            Revolve { x = x, y = y, z = 0, profile = [ ( pilot, 0.44 ), ( rim, 0.44 ), ( rim - 0.055, 0.5 ), ( pilot, 0.5 ) ] }

        -- The circular tool marks on the 24 h wheel seat stop at the tube boss.
        driverWell =
            Revolve
                { x = dx
                , y = dy
                , z = 0
                , profile =
                    [ ( 0, -0.02 )
                    , ( 3.72, -0.02 )
                    , ( 3.72, 0.32 )
                    , ( 3.65, 0.39 )
                    , ( 3.65, 0.445 )
                    , ( 3.23, 0.445 )
                    , ( 3.17, 0.49 )
                    , ( 2.84, 0.49 )
                    , ( 2.79, 0.445 )
                    , ( 0, 0.445 )
                    ]
                }

        guardSeat ( x, y ) =
            sink ( x, y )
                (if x * cos Layout.stemDirection + y * sin Layout.stemDirection > 0 then
                    0.52

                 else
                    0.21
                )
                0.253
                0.49

        ledges =
            Revolve { x = 0, y = 0, z = 0, profile = [ ( 0, -0.06 ), ( 13.52, -0.06 ), ( 13.52, 0.05 ), ( 13.486, 0.084 ), ( 12.78, 0.084 ), ( 12.74, 0.124 ), ( 12.74, 0.21 ), ( 12.54, 0.21 ), ( 12.5, 0.25 ), ( 12.5, 0.32 ), ( 8.94, 0.32 ), ( 8.94, 0.25 ), ( 8.9, 0.21 ), ( 8.83, 0.21 ), ( 8.83, 0.29 ), ( 8.79, 0.33 ), ( 8.35, 0.33 ), ( 8.31, 0.29 ), ( 8.31, 0.21 ), ( 0, 0.21 ) ] }
    in
    [ ledges
    , sink (Tuple.first Guard.jumperSeats) 0.21 0.252 0.46
    , sink (Tuple.second Guard.jumperSeats) 0.21 0.252 0.54
    , sink (toMm Layout.balance) 0.21 1.24 1.52
    , sink (Layout.dialMm 650 570) 0.54 0.34 0.62
    , sink (Layout.dialMm 378 693) 0.32 0.49 0.76
    , sink (Layout.dialMm 446 213) 0.21 0.335 0.5
    , postSeat ( dx, dy ) 0.43 0.8
    , postSeat ( cx, cy ) 0.3 0.55
    , Cylinder { x = cx, y = cy, zMin = -0.02, radius = 1.65, height = 0.465, bore = 0 }
    , driverWell
    ]
        ++ List.map guardSeat Guard.screws
        ++ DialMount.bores
        ++ List.map (\( x, y ) -> Cylinder { x = x, y = y, zMin = 0.47, radius = 0.098, height = 0.24, bore = 0 }) [ Survey.springAnchor ]
        ++ List.map (\( x, y ) -> Cylinder { x = x, y = y, zMin = 0.14, radius = 0.253, height = 0.55, bore = 0 }) Guard.screws
        ++ List.map (\( x, y ) -> Cylinder { x = x, y = y, zMin = 0.14, radius = 0.252, height = 0.57, bore = 0 }) [ Tuple.first Guard.jumperSeats, Tuple.second Guard.jumperSeats ]
        ++ List.map (\( x, y ) -> Cylinder { x = x, y = y, zMin = 0.14, radius = 0.247, height = 0.56, bore = 0 }) [ dateWheelXY, dayCorrectorPivotXY ]
        ++ List.map (\( x, y ) -> Cylinder { x = x, y = y, zMin = 0.14, radius = 0.322, height = 0.96, bore = 0 }) [ Survey.springSeat ]
        -- The smaller opening leaves a thin lip over the fixed tip.
        ++ [ Prism { outline = Survey.jumperPocket 1.6, holes = [], zMin = 0.175, height = 0.1 }
           , Prism { outline = Survey.jumperPocket 0, holes = [], zMin = jumperFace, height = Survey.jumperFloor - jumperFace }
           ]


plateCalendarPosts : List Solid
plateCalendarPosts =
    let
        ( cx, cy ) =
            calendarXY

        ( dx, dy ) =
            dateWheelXY

        ( dcx, dcy ) =
            dayCorrectorPivotXY
    in
    [ Cylinder { x = cx, y = cy, zMin = 0.195, radius = 0.22, height = 0.27, bore = 0 }
    , let
        ( jx, jy ) =
            DateJumper.pivot
      in
      Revolve { x = jx, y = jy, z = 0, profile = [ ( 0, 0.196 ), ( 0.18, 0.196 ), ( 0.208, 0.207 ), ( 0.208, 0.28 ), ( 0.34, 0.28 ), ( 0.36, 0.3 ), ( 0.36, Survey.jumperFloor ), ( 0, Survey.jumperFloor ) ] }
    , Machining.bevelRing ( dx, dy ) 0.21 0.244 0.36 0.235 0.01
    , Revolve { x = dcx, y = dcy, z = 0, profile = [ ( 0.244, 0.236 ), ( Survey.correctorBore - 0.025, 0.236 ), ( Survey.correctorBore - 0.025, 0.302 ), ( 0.94, 0.302 ), ( 0.94, 0.5 ), ( 0.244, 0.5 ) ] }
    ]



-- PART 34: INTERMEDIATE DATE WHEEL (Fig. 16 · 817 024 — EXACT CONJUGATE 24T / 12L!)


intermediateDatePart : Part
intermediateDatePart =
    let
        ( cx, cy ) =
            calendarXY

        ( dx, dy ) =
            dateWheelXY

        angToDw =
            atan2 (dy - cy) (dx - cx)

        -- 24T steel wheel sharing EXACT module m = 0.1077 mm with 48T hour wheel (tangent pitch circles!)
        wheel24 =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = Train.mesh Train.calendar (Layout.stemDirection + pi / toFloat Train.hour.pinion)
                , solid =
                    Prism
                        { outline = Cycloid.cadOutline Train.calendar.pinion Train.calendar.wheel interPitchRMm
                        , holes = [ circlePath 14 0.24 ]
                        , zMin = 0.21
                        , height = 0.085
                        }
                }

        -- 12L steel pinion sharing EXACT module dwSharedModMm with 48T date driving wheel!
        pinion12 =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = angToDw
                , solid =
                    Prism
                        { outline = Cycloid.cadOutline Train.dateWheel.wheel Train.dateWheel.pinion interPinPitchRMm
                        , holes = [ circlePath 14 0.24 ]
                        , zMin = 0.295
                        , height = 0.115
                        }
                }

        hub =
            Machining.bevelRing ( 0, 0 ) 0.295 0.24 0.42 0.115 0.015

        solid =
            Transform { x = cx, y = cy, z = 0, rz = 0, solid = Fuse [ wheel24, pinion12, hub ] }
    in
    { id = "intermediate-date"
    , reference = "817 024"
    , name = "Intermediate date wheel (24T / 12L · conjugate)"
    , catalogueStep = 16
    , material = HardenedSteel
    , solid = solid
    , datums = [ Axis "intermediate-date-post" ( cx, cy, 0 ) ( 0, 0, 1 ), Plane "mesh-midplane" 0.3525 ]
    , dimensions =
        [ ( "Driven wheel (conjugate m = 0.1077 mm)", Inferred (2 * interPitchRMm) "Exact tangent pitch mesh with 48T hour wheel (2:1)" )
        , ( "Drive pinion (12L -> 48T)", Inferred (2 * interPinPitchRMm) "Exact shared module with 802 005 date driving wheel (4:1 -> 24h)" )
        ]
    , color = 0x008A92A0
    , pivotX = cx
    , pivotY = cy
    }



-- PART 35: DATE DRIVING WHEEL (Fig. 17 · 802 005) + COPLANAR DATE FINGER (556 004) + TWIN-STEP DAY FINGER (868 003)


dateDrivingWheelPart : Part
dateDrivingWheelPart =
    let
        ( cx, cy ) =
            calendarXY

        ( dx, dy ) =
            dateWheelXY

        angToCal =
            atan2 (cy - dy) (cx - dx)

        -- 48-tooth 24-hour gear sharing EXACT conjugate module dwSharedModMm with 817 024 12L pinion!
        wheel48 =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = angToCal + 0.5 * tau / toFloat Train.dateWheel.pinion
                , solid =
                    Prism
                        { outline = Cycloid.cadOutline Train.dateWheel.pinion Train.dateWheel.wheel dwPitchRMm
                        , holes = [ circlePath 32 0.38, translatePath ( 2.32, 0 ) (circlePath 12 0.12) ]
                        , zMin = 0.295
                        , height = 0.115
                        }
                }

        finger path z height angle =
            Transform { x = 0, y = 0, z = 0, rz = angle, solid = Prism { outline = path, holes = [ circlePath 48 0.655 ], zMin = z, height = height } }

        dateFingerArm =
            finger (Survey.dateFinger Index.dateReach) 0.122 0.022 Index.dateAngle

        pinRadius =
            0.145

        ( pinX, pinY ) =
            Survey.datePin Index.dateReach pinRadius

        pinOrbit =
            sqrt (pinX * pinX + pinY * pinY)

        heel =
            tau + Index.dateAngle - Index.dayAngle + atan2 pinY pinX - asin (pinRadius / pinOrbit)

        carrier =
            Member 17 "date-carrier" (Machining.bevelRing ( 0, 0 ) 0.239 0.735 2.15 0.056 0.012)

        drivePin =
            Member 17
                "date-pin"
                (Paint 0x00D3BC87
                    (Transform
                        { x = 0
                        , y = 0
                        , z = 0
                        , rz = Index.dateAngle
                        , solid = Revolve { x = pinX, y = pinY, z = 0, profile = [ ( 0, 0.084 ), ( 0.078, 0.084 ), ( 0.126, 0.096 ), ( pinRadius, 0.11 ), ( pinRadius, 0.219 ), ( 0.17, 0.229 ), ( 0.17, 0.239 ), ( 0, 0.239 ) ] }
                        }
                    )
                )

        -- The driver screw head sits in a shallow countersink in the hub.
        dayFingerArm =
            Cut (finger (Survey.dayFinger Index.dayReach heel) 0.094 0.025 Index.dayAngle)
                [ Revolve { x = 0, y = 0, z = 0, profile = [ ( 0.5, 0.09 ), ( 0.83, 0.09 ), ( 0.83, 0.094 ), ( 0.655, 0.108 ), ( 0.5, 0.108 ) ] } ]

        hub =
            Revolve { x = 0, y = 0, z = 0, profile = [ ( 0.38, 0.228 ), ( 0.655, 0.228 ), ( 0.655, 0.144 ), ( 0.72, 0.144 ), ( 0.72, 0.283 ), ( 0.708, 0.295 ), ( 0.38, 0.295 ) ] }

        solid =
            Transform { x = dx, y = dy, z = 0, rz = 0, solid = Fuse [ wheel48, Member 15 "date-finger" dateFingerArm, Member 9 "" dayFingerArm, drivePin, carrier, hub ] }
    in
    { id = "date-driving-wheel"
    , reference = "802 005 / 556 004 / 868 003"
    , name = "Date driving wheel (48T · 24h) + date & day fingers"
    , catalogueStep = 17
    , material = HardenedSteel
    , solid = solid
    , datums =
        [ Axis "tube-013199" ( dx, dy, 0 ) ( 0, 0, 1 )
        , Plane "wheel-midplane" 0.3525
        , PointDatum "date-nib" ( dx + Index.dateReach * cos Index.dateAngle, dy + Index.dateReach * sin Index.dateAngle, 0.122 )
        , PointDatum "day-nib" ( dx + Index.dayReach * cos Index.dayAngle, dy + Index.dayReach * sin Index.dayAngle, 0.094 )
        ]
    , dimensions =
        [ ( "48T conjugate pitch Ø", Inferred (2 * dwPitchRMm) "Exact tangent mesh with 817 024 12L pinion (24h/rev)" )
        , ( "802 005 drive pin diameter", Inferred (2 * pinRadius) "Pin on the loose wheel bears on the trailing flank of 556 004" )
        , ( "556 004 midnight nib reach", Inferred Index.dateReach "Working radius from the driver axis to the 31T flange" )
        , ( "868 003 2AM day nib reach", Inferred Index.dayReach "Working radius from the driver axis to the 14T star" )
        ]
    , color = 0x00A4ACB8
    , pivotX = dx
    , pivotY = dy
    }



-- PART 36: DATE DIAL WITH 31 INTERNAL TEETH (Fig. 12 · 801 008)


dateDialPart : Part
dateDialPart =
    let
        -- The smooth printed face stops just inside the figures. The teeth
        -- stand proud of it on the underside flange, and the day disk
        -- overhangs them so no tooth gap shows in the window.
        upperPrintedRing =
            Revolve { x = 0, y = 0, z = 0, profile = [ ( 8.85, 0.08 ), ( 12.565, 0.08 ), ( 12.58, 0.095 ), ( 12.58, 0.13 ), ( 8.85, 0.13 ) ] }

        lowerToothedFlange =
            Prism
                { outline = circlePath 124 10.6
                , holes = [ DateJumper.teeth ]
                , zMin = 0.13
                , height = 0.04
                }

        solid =
            Fuse [ upperPrintedRing, lowerToothedFlange ]
    in
    { id = "date-dial"
    , reference = "801 008"
    , name = "Date dial (31 internal teeth)"
    , catalogueStep = 12
    , material = NickelSilver
    , solid = solid
    , datums = [ Axis "date-track" ( 0, 0, 0 ) ( 0, 0, 1 ), Plane "date-print-face" 0.08 ]
    , dimensions =
        [ ( "Internal indexing teeth", Documented 31 (TeardownPhoto "31 sharp internal teeth engaged by 556 004 nib and 282 003 sliding clutch") )
        , ( "Outer diameter", Measured 25.16 0.1 (TeardownPhoto "Rides smoothly inside main plate annular track") )
        ]
    , color = 0x00ECE8DF
    , pivotX = 0
    , pivotY = 0
    }



-- PART 37: U-SHAPED DATE JUMPER (Fig. 13 · 810 002)


dateJumperPart : Part
dateJumperPart =
    let
        outline =
            Survey.dateJumper DateJumper.nose

        ( x, y ) =
            DateJumper.pivot

        ( nx, ny ) =
            DateJumper.nose

        bore =
            0.24

        -- The edge of the punched hole reaches the tooth plane.
        nose =
            Revolve
                { x = nx
                , y = ny
                , z = 0
                , profile = [ ( bore, 0.164 ), ( DateJumper.radius, 0.164 ), ( DateJumper.radius, jumperFace ), ( bore, jumperFace ) ]
                }

        solid =
            Fuse
                [ Prism { outline = outline, holes = [ translatePath DateJumper.pivot (circlePath 48 0.23), translatePath DateJumper.nose (circlePath 64 bore) ], zMin = jumperFace, height = 0.025 }
                , nose
                ]
    in
    { id = "date-jumper"
    , reference = "810 002"
    , name = "Date jumper (hairpin spring)"
    , catalogueStep = 13
    , material = HardenedSteel
    , solid = solid
    , datums = [ Axis "jumper-seat" ( x, y, 0 ) ( 0, 0, 1 ), PointDatum "jumper-nose" ( nx, ny, 0.164 ), Plane "jumper-midplane" (jumperFace + 0.0125) ]
    , dimensions = [ ( "Spring thickness", Estimated 0.025 "Leaf beneath the guard" ), ( "Contact diameter", Estimated (2 * DateJumper.radius) "Raised nose bears on both flanks of the internal teeth" ) ]
    , color = 0x009FA8B4
    , pivotX = x
    , pivotY = y
    }



-- PART 38: BILINGUAL DAY STAR WITH DIAL DISK (Fig. 5 · 870 046) & 3-PRONG SNAP CLIP (Fig. 4 · 963 001)


dayDiskStarPart : Part
dayDiskStarPart =
    let
        -- Front view of the Spanish disk with LUN horizontal. The small
        -- service hole is on a different pitch circle from the other two.
        serviceHole x y radius =
            let
                scale =
                    8.9 / 262

                center =
                    polar (scale * sqrt (x * x + y * y)) (atan2 y x - pi + tau / 14)
            in
            translatePath center (circlePath 56 (scale * radius))

        -- The rim is undercut so its edge faces away from the window.
        undercut =
            Revolve { x = 0, y = 0, z = 0, profile = [ ( 8.9, 0.02 ), ( 9.0, 0.02 ), ( 9.0, 0.08 ), ( 8.84, 0.08 ) ] }

        disk =
            Cut
                (Prism
                    { outline = circlePath 168 8.95
                    , holes =
                        [ circlePath 96 1.48
                        , serviceHole -38 -99 22
                        , serviceHole 84 -31 26
                        , serviceHole -26 87 29
                        ]
                    , zMin = 0.025
                    , height = 0.045
                    }
                )
                [ undercut ]

        star14 =
            Prism
                { outline = dayStar14 Index.dayTip Index.dayRoot
                , holes = [ circlePath 96 1.21 ]
                , zMin = 0.07
                , height = 0.04
                }

        collar =
            Revolve
                { x = 0
                , y = 0
                , z = 0
                , profile =
                    [ ( 0.68, 0.033 )
                    , ( 0.71, 0.025 )
                    , ( 0.875, 0.025 )
                    , ( 0.918, 0.036 )
                    , ( 0.96, 0.039 )
                    , ( 1.38, 0.039 )
                    , ( 1.44, 0.045 )
                    , ( 1.475, 0.051 )
                    , ( 1.475, 0.07 )
                    , ( 1.208, 0.07 )
                    , ( 1.208, 0.11 )
                    , ( 1.33, 0.11 )
                    , ( 1.3, 0.121 )
                    , ( 1.23, 0.121 )
                    , ( 1.17, 0.115 )
                    , ( 1.11, 0.115 )
                    , ( 1.07, 0.104 )
                    , ( 0.93, 0.104 )
                    , ( 0.86, 0.115 )
                    , ( 0.745, 0.115 )
                    , ( 0.68, 0.096 )
                    ]
                }
    in
    { id = "day-disk-star"
    , reference = "870 046"
    , name = "Day star with dial disk (14T)"
    , catalogueStep = 5
    , material = NickelSilver
    , solid = Fuse [ disk, Paint 0x00A3A19D star14, Member 5 "star-collar" (Paint 0x00A3A19D collar) ]
    , datums = [ Axis "day-disk-axis" ( 0, 0, 0 ) ( 0, 0, 1 ), Plane "day-print-face" 0.025 ]
    , dimensions =
        [ ( "Day disk diameter", Inferred 17.8 "Overlaps the printed edge of 801 008, stops inside the date figures" )
        , ( "Service hole pattern", Inferred 3 "Unequal punches on 17jewels Spanish disk, registered to LUN" )
        , ( "Underside day star teeth", Documented 14 (TeardownPhoto "14-tooth bilingual star engaged by 868 003 finger & 719 001 push corrector") )
        ]
    , color = 0x00F2EFE6
    , pivotX = 0
    , pivotY = 0
    }



-- PART 39: DIAL HOLDING RING / SPACER (Fig. 3 · 884 283)


dialHoldingRingPart : Part
dialHoldingRingPart =
    let
        gap =
            degrees 11

        outerPts =
            List.range 0 96
                |> List.map
                    (\i ->
                        polar
                            (if modBy 32 i == 16 then
                                13.22

                             else
                                13.48
                            )
                            (Layout.stemDirection + gap + (tau - 2 * gap) * toFloat i / 96)
                    )

        innerPts =
            List.range 0 96
                |> List.reverse
                |> List.map (\i -> polar 12.8 (Layout.stemDirection + gap + (tau - 2 * gap) * toFloat i / 96))

        solid =
            Cut (Prism { outline = outerPts ++ innerPts, holes = [], zMin = 0.0, height = 0.08 }) DialMount.ringCuts
    in
    { id = "dial-holding-ring"
    , reference = "884 283"
    , name = "Holding ring for dial (notched spacer)"
    , catalogueStep = 3
    , material = NickelSilver
    , solid = solid
    , datums = [ Plane "dial-seating-datum" 0.0 ]
    , dimensions = [ ( "Outer diameter", Documented 26.96 (ServiceManual 1 "Fits cleanly inside 27.0 mm casing diameter") ) ]
    , color = 0x00C4C9D2
    , pivotX = 0
    , pivotY = 0
    }



-- The outline, slot and round punches are shared with the exploded view.


dateDialGuardPart : Part
dateDialGuardPart =
    let
        blank =
            Prism { outline = Guard.outline, holes = [ Guard.slot ], zMin = Guard.z, height = Guard.thickness }

        punch ( ( x, y ), radius ) =
            Cylinder { x = x, y = y, zMin = Guard.z - 0.01, radius = radius, height = Guard.thickness + 0.02, bore = 0 }

        solid =
            Cut blank (List.map punch Guard.holes)
    in
    { id = "date-dial-guard"
    , reference = "808 005"
    , name = "Date dial guard"
    , catalogueStep = 11
    , material = NickelSilver
    , solid = solid
    , datums = [ Plane "guard-midplane" (Guard.z + Guard.thickness / 2) ]
    , dimensions = [ ( "Guard plate thickness", Estimated Guard.thickness "Between the indexing fingers and motion works" ), ( "Round punches", Inferred 13 "Tray close-up: 13 round holes plus one diagonal slot and the open stem notch" ) ]
    , color = 0x00757880
    , pivotX = 0
    , pivotY = 0
    }



-- PART 41: DAY JUMPER (Fig. 7 · 873 004) & DAY JUMPER SCREWS (Fig. 6 · 012 736, 2 pcs)
-- The head is in the star plane; no separate nose. The lift is how far the
-- head must back off along the gap bisector to clear the turned star.


weekdayLift : Float -> Point
weekdayLift pitches =
    polar (headClearance pitches - headClearance 0) (Index.starOffset - 2.5 * tau / 14)


headClearance : Float -> Float
headClearance pitches =
    let
        a =
            -pitches * tau / 14

        star =
            dayStar14 Index.dayTip Index.dayRoot
                |> List.map (\( x, y ) -> ( x * cos a - y * sin a, x * sin a + y * cos a ))

        head =
            Survey.dayJumperHead

        ( ux, uy ) =
            polar 1 (Index.starOffset - 2.5 * tau / 14)

        depth poly dir p =
            if inside poly p then
                exitAlong poly dir p

            else
                0
    in
    List.maximum
        (List.map (depth head ( -ux, -uy )) star ++ List.map (depth star ( ux, uy )) head)
        |> Maybe.withDefault 0


edges : Path -> List ( Point, Point )
edges poly =
    List.map2 Tuple.pair poly (List.drop 1 poly ++ List.take 1 poly)


inside : Path -> Point -> Bool
inside poly ( px, py ) =
    edges poly
        |> List.filter (\( ( x1, y1 ), ( x2, y2 ) ) -> (y1 > py) /= (y2 > py) && px < x1 + (py - y1) * (x2 - x1) / (y2 - y1))
        |> List.length
        |> modBy 2
        |> (==) 1


exitAlong : Path -> Point -> Point -> Float
exitAlong poly ( dx, dy ) ( px, py ) =
    edges poly
        |> List.filterMap
            (\( ( ax, ay ), ( bx, by ) ) ->
                let
                    ex =
                        bx - ax

                    ey =
                        by - ay

                    den =
                        dx * ey - dy * ex

                    wx =
                        ax - px

                    wy =
                        ay - py

                    t =
                        (wx * ey - wy * ex) / den

                    s =
                        (wx * dy - wy * dx) / den
                in
                if abs den > 1.0e-12 && t >= 0 && s >= 0 && s <= 1 then
                    Just t

                else
                    Nothing
            )
        |> List.maximum
        |> Maybe.withDefault 0


dayJumperPart : Part
dayJumperPart =
    let
        ( left, right ) =
            Guard.jumperSeats

        mounts =
            [ left, right ]

        seat ( x, y ) =
            Cylinder { x = x, y = y, zMin = 0.08, radius = 0.435, height = 0.062, bore = 0 }

        hole p =
            translatePath p (circlePath 24 0.27)

        body =
            Cut (Prism { outline = Survey.dayJumper, holes = List.map hole (Survey.dayPost :: mounts), zMin = 0.086, height = 0.07 }) (seatRelief :: List.map seat mounts)

        seatRelief =
            let
                ( x, y ) =
                    toMm Layout.balance
            in
            Cylinder { x = x, y = y, zMin = 0.08, height = 0.09, radius = 1.236, bore = 0 }

        screwAt p =
            Machining.dialScrew p { face = 0.086, seat = 0.142, tip = 0.67, head = 0.405, major = 0.23, pitch = 0.1 }

        solid =
            Fuse [ Member 7 "weekday-leaf" body, Member 6 "" (Fuse (List.map screwAt mounts)) ]
    in
    { id = "day-jumper"
    , reference = "873 004 / 012 736"
    , name = "Day jumper & screws (2 pcs)"
    , catalogueStep = 7
    , material = HardenedSteel
    , solid = solid
    , datums = [ Plane "day-jumper-midplane" 0.121 ]
    , dimensions = [ ( "Jumper thickness", Estimated 0.07 "Rests on the guard and reaches into the star plane" ) ]
    , color = 0x00929AA8
    , pivotX = Tuple.first left
    , pivotY = Tuple.second left
    }


dayLeverAngle : Float
dayLeverAngle =
    Index.correctorStroke



-- A fixed retainer must not inherit the rotation of the wheel below it.


retainer : String -> String -> Int -> Point -> Float -> Solid -> Part
retainer id reference step ( x, y ) height solid =
    { id = id
    , reference = reference
    , catalogueStep = step
    , name = id
    , material = HardenedSteel
    , solid = solid
    , datums = [ Axis id ( x, y, 0 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Retainer height", Estimated height "Dial-side stack" ) ]
    , color = 0x00697488
    , pivotX = x
    , pivotY = y
    }


daySnap : Part
daySnap =
    let
        -- The curved slots separate the three inward-facing retaining fingers.
        sector radius start end =
            arc radius (degrees start) (degrees end) (ceiling (abs (end - start) / 3))

        notch a b =
            let
                corner angle offset =
                    polar 1.34 (degrees (angle + offset))
            in
            [ polar 1.28 (degrees a), corner a -1 ]
                ++ sector 1.39 (a - 4) (b + 4)
                ++ [ corner b 1, polar 1.28 (degrees b) ]

        snapRing =
            Prism
                { outline =
                    sector 1.955 84 418
                        ++ sector 0.68 399 349
                        ++ notch 344 287
                        ++ sector 0.68 282 225
                        ++ notch 220 156
                        ++ sector 0.68 151 101
                , holes = []
                , zMin = 0.006
                , height = 0.016
                }
    in
    retainer "day-snap" "963 001" 4 ( 0, 0 ) 0.016 snapRing


daySprings : Part
daySprings =
    let
        ( dcx, dcy ) =
            dayCorrectorPivotXY

        springA =
            let
                hook ( x, y ) z direction reach =
                    Revolve
                        { x = x
                        , y = y
                        , z = z
                        , profile =
                            List.map (\( r, h ) -> ( r, direction * h ))
                                [ ( 0, -0.028 ), ( 0.054, -0.028 ), ( 0.072, -0.014 ), ( 0.076, 0.006 ), ( 0.076, reach - 0.014 ), ( 0.062, reach ), ( 0, reach ) ]
                        }
            in
            Fuse
                [ Prism { outline = Survey.shortSpring, holes = [], zMin = 0.394, height = 0.07 }
                , hook Survey.springAnchor 0.46 1 0.147
                , hook Survey.springContact 0.402 -1 0.19
                ]

        springB =
            Fuse
                [ Member 19 "spring-b" (Prism { outline = Survey.returnSpring, holes = [ translatePath Survey.springSeat (circlePath 32 0.593), translatePath Survey.springHole (circlePath 24 0.25) ], zMin = 0.179, height = 0.018 })
                , Machining.bevelRing Survey.springSeat 0.258 0.322 0.65 0.027 0.006
                , Machining.bevelRing Survey.springSeat 0.19 0.58 0.65 0.068 0.006
                , Member 18 "" (Machining.springScrew Survey.springSeat 0.187)
                ]
    in
    retainer "day-return-springs"
        "720 001–002 / 012 354 / 012 424"
        19
        dayCorrectorPivotXY
        0.028
        (Fuse [ Member 22 "spring-a" (Paint 0x00B6B9C1 springA), Paint 0x00BCB6AB springB, Member 20 "" (Machining.calendarScrew ( dcx, dcy ) 0.111) ])


dayCorrectorPart : Part
dayCorrectorPart =
    let
        ( dcx, dcy ) =
            dayCorrectorPivotXY

        body =
            Transform
                { x = dcx
                , y = dcy
                , z = 0
                , rz = Layout.stemDirection
                , solid =
                    Fuse
                        [ Prism { outline = Survey.corrector, holes = [ circlePath 80 Survey.correctorBore ], zMin = 0.233, height = 0.047 }
                        , Prism { outline = Survey.correctorLip, holes = [], zMin = 0.082, height = 0.151 }
                        , Prism { outline = Survey.correctorFoot, holes = [], zMin = 0.28, height = 0.16 }
                        ]
                }
    in
    { id = "day-corrector"
    , reference = "719 001"
    , name = "Day corrector lever (2 o'clock · push-day)"
    , catalogueStep = 21
    , material = HardenedSteel
    , solid = body
    , datums = [ Axis "tube-013011" ( dcx, dcy, 0 ) ( 0, 0, 1 ), Plane "corrector-midplane" 0.2565 ]
    , dimensions =
        [ ( "Push travel", Estimated (abs (KeylessSubsystem.stemShiftMm PushDay)) "Setting lever lifts the short fold as the stem moves inward" )
        , ( "Pivot bore diameter", Inferred (2 * Survey.correctorBore) "Single central hole registered to the guard slot in the loose-part close-up" )
        , ( "Tube bore clearance (013 011)", Inferred 0.025 "0.025 mm running clearance at (548, 295) px" )
        ]
    , color = 0x00C8C4B5
    , pivotX = dcx
    , pivotY = dcy
    }



-- CALENDAR & DIAL SUPPORT PARTS


parts : List Part
parts =
    [ intermediateDatePart
    , dateDrivingWheelPart
    , dateDialPart
    , dateJumperPart
    , dayDiskStarPart
    , dialHoldingRingPart
    , dateDialGuardPart
    , retainer "guard-screws" "012 354" 10 ( 0, 0 ) 0.071 (Fuse (List.map (\point -> Machining.calendarScrew point (Guard.z - 0.071)) Guard.screws))
    , dayJumperPart
    , dayCorrectorPart
    , daySprings
    , daySnap
    , retainer "driver-screw" "012 354" 8 dateWheelXY 0.125 (Machining.calendarScrew dateWheelXY 0.085)
    , DialMount.cams
    , DialMount.feet
    ]



-- MATING & CLEARANCE RULES


rules : List MatingRule
rules =
    DialMount.rules
        ++ [ { partA = "main-plate", partB = "intermediate-date", kind = RunningClearance { minMm = 0.008, maxMm = 0.04 }, description = "817 024 intermediate date wheel running on main-plate stud" }
           , { partA = "main-plate", partB = "date-driving-wheel", kind = RunningClearance { minMm = 0.008, maxMm = 0.04 }, description = "802 005 date driving wheel running on pressed 013 199 tube" }
           , { partA = "hour-wheel", partB = "day-snap", kind = MustNotTouch { minClearanceMm = 0.015 }, description = "Day snap clears the hour pipe" }
           , { partA = "day-return-springs", partB = "day-disk-star", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "Fixed correction springs clear the day disk" }
           , { partA = "main-plate", partB = "driver-screw", kind = FixedJoint, description = "Driver screw engaged in 013 199 tube" }
           , { partA = "main-plate", partB = "guard-screws", kind = FixedJoint, description = "Guard screw shanks seated in the main plate" }
           , { partA = "driver-screw", partB = "date-driving-wheel", kind = MustNotTouch { minClearanceMm = 0.01 }, description = "Driver rotates beneath retaining head" }
           , { partA = "hour-wheel", partB = "day-disk-star", kind = RunningClearance { minMm = 0.008, maxMm = 0.08 }, description = "870 046 day disk coaxial around 271 007 hour pipe" }
           , { partA = "hour-wheel", partB = "intermediate-date", kind = SlidingContact, description = "48T hour wheel driving conjugate 24T intermediate date wheel (2:1, m=0.1077)" }
           , { partA = "intermediate-date", partB = "date-driving-wheel", kind = SlidingContact, description = "12L intermediate pinion driving conjugate 48T date driving wheel (4:1 -> 24h)" }
           , { partA = "date-dial", partB = "day-disk-star", kind = MustNotTouch { minClearanceMm = 0.008 }, description = "Day disk overhangs the 31 teeth of 801 008 axially" }
           , { partA = "date-dial", partB = "date-driving-wheel", kind = MustNotTouch { minClearanceMm = 0.015 }, description = "802 005 wheel & parked midnight nib clear 801 008 date dial" }
           , { partA = "date-dial", partB = "dial-holding-ring", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "801 008 date dial rotates freely inside 884 283 holding ring" }
           , { partA = "main-plate", partB = "date-jumper", kind = FixedJoint, description = "810 002 return tip bears underneath the upper pocket lip" }
           , { partA = "date-dial", partB = "date-jumper", kind = SlidingContact, description = "810 002 raised nose seats against both flanks between 801 008 teeth" }
           , { partA = "dial-holding-ring", partB = "winding-stem", kind = MustNotTouch { minClearanceMm = 0.2 }, description = "884 283 stem notch clears 354 022 winding stem" }
           , { partA = "date-dial-guard", partB = "guard-screws", kind = FixedJoint, description = "Guard screw heads bear on both mounting holes" }
           , { partA = "date-dial-guard", partB = "main-plate", kind = MustNotTouch { minClearanceMm = 0.005 }, description = "Guard clears the pressed studs and tubes" }
           , { partA = "date-dial-guard", partB = "clutch-wheel", kind = MustNotTouch { minClearanceMm = 0.02 }, description = "Open notch clears the sliding clutch" }
           , { partA = "date-dial-guard", partB = "date-dial", kind = MustNotTouch { minClearanceMm = 0.015 }, description = "Indexing teeth clear the guard perimeter" }
           , { partA = "date-dial-guard", partB = "hour-wheel", kind = MustNotTouch { minClearanceMm = 0.02 }, description = "Center aperture clears the hour wheel" }
           , { partA = "date-dial-guard", partB = "minute-wheel", kind = MustNotTouch { minClearanceMm = 0.02 }, description = "Minute pinion clears the guard" }
           , { partA = "date-dial-guard", partB = "intermediate-date", kind = MustNotTouch { minClearanceMm = 0.02 }, description = "Intermediate wheel turns inside the service opening" }
           , { partA = "date-dial-guard", partB = "day-disk-star", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "808 005 date dial guard sits cleanly behind 870 046 day disk" }
           , { partA = "date-dial-guard", partB = "date-driving-wheel", kind = MustNotTouch { minClearanceMm = 0.01 }, description = "808 005 guard retains 802 005 without rubbing" }
           , { partA = "day-jumper", partB = "day-disk-star", kind = SlidingContact, description = "873 004 jumper nose seats between 14T weekday star teeth" }
           , { partA = "main-plate", partB = "day-corrector", kind = RunningClearance { minMm = 0.01, maxMm = 0.04 }, description = "719 001 day corrector pivoting cleanly on pressed 013 011 tube" }
           , { partA = "day-corrector", partB = "day-disk-star", kind = IntermittentContact, description = "719 001 finger shares the star plane; approach checked on push" }
           , { partA = "eccentric-dial-pins", partB = "date-dial", kind = MustNotTouch { minClearanceMm = 0.1 }, description = "013 975 eccentric dial pins clear 801 008 date dial outer rim" }
           ]


measuredChecks : List MeasuredCheck
measuredChecks =
    [ { id = "calendar-date-to-driver-z", name = "Date dial to date driving wheel clearance", measure = Gap "date-dial" "date-driving-wheel", minMm = 0.02, maxMm = 0.25, provenance = "Inferred", note = "801 008 ring turns freely above 802 005 48T gear while 556 004 nib engages its 31T plane" }
    , { id = "day-star-to-hour-z", name = "Day star to hour wheel clearance", measure = Gap "day-disk-star" "hour-wheel", minMm = 0.008, maxMm = 0.15, provenance = "Inferred", note = "14T underside day star clears 271 007 hour wheel teeth while engaged by 868 003 nib" }
    , { id = "day-disk-dial-flush", name = "Day disk & 963 001 snap flush behind dial", measure = Floor "day-snap", minMm = 0.002, maxMm = 0.15, provenance = "Inferred", note = "963 001 snap sits safely behind z = 0.00 mm dial seating datum" }
    ]
