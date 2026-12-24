module KeylessSubsystem exposing (axisZ, camMotion, clutchInnerR, measuredChecks, parts, plateDialCuts, plateDialPosts, rules, settingLeverAngle, stackChecks, stemShiftMm, yokeAngle)

{-| Stem coordinates run outwards along the four o'clock axis. Plate
stud coordinates are registered to the 800 × 800 dial-side photograph;
the carrier offset and detent travel are fitted estimates.
-}

import Cad exposing (..)
import CadFrame exposing (circlePath, scaleMm, toMm, translatePath)
import Cycloid
import Geometry exposing (Path, Point, tau)
import HandFit
import Layout
import Machining
import StemProfile
import Train


pxScale : Float
pxScale =
    13.7 / 385.0


minuteXY : Point
minuteXY =
    toMm Layout.minute


{-| Convert pixel (px, py) on Seiko\_7009A\_Zifferblattseite\_leer.jpg (800×800)
to stem-local (r, t) in mm where +r is along Layout.stemDirection and +t is below the stem (4–5 o'clock).
-}
photoLocal : Float -> Float -> Point
photoLocal px py =
    ( (px - 395.0) * pxScale, (py - 398.0) * pxScale )


stemPt : Float -> Float -> Point
stemPt r t =
    ( r * cos Layout.stemDirection - t * sin Layout.stemDirection
    , r * sin Layout.stemDirection + t * cos Layout.stemDirection
    )



-- PHOTO-EXACT KEYLESS PIVOT & SCREW CENTERS (Seiko_7009A_Zifferblattseite_leer.jpg)


yokePivotLocal : Point
yokePivotLocal =
    springBossLocal


settingAxleLocal : Point
settingAxleLocal =
    photoLocal 718 468


springScrewLocal : Point
springScrewLocal =
    photoLocal 650 570


springBossLocal : Point
springBossLocal =
    photoLocal 552 628


springTopPinLocal : Point
springTopPinLocal =
    photoLocal 718 468


axisZ : Float
axisZ =
    -- The pitch plane of the 18-tooth crown intersects the 48T
    -- minute wheel halfway through its web.
    0.36 + (Train.pitch Train.cannon).pinion * scaleMm * 18 / 48



-- 4-STATE CROWN KINEMATICS


stemShiftMm : CrownState -> Float
stemShiftMm state =
    case state of
        PushDay ->
            -0.25

        RunPos ->
            0.0

        QuickDate ->
            0.48

        SetTime ->
            0.96



-- Work in the stem frame. The spring holds the yoke outwards against
-- the more restrictive of the two faces of its V.


camTip =
    ( 7.8, 3.35 )


tipRadius =
    0.09


groove =
    { center = 0.785, halfWidth = 0.405 }


shoeCenter =
    ( 7.085, 0.43 )


rotateAbout ( x, y ) angle ( u, v ) =
    ( x + (u - x) * cos angle - (v - y) * sin angle, y + (u - x) * sin angle + (v - y) * cos angle )



-- Locate the tip in the yoke frame at each required groove position.
-- The shoe moves 0.55 mm out for the date, then 1.09 mm in for the time.


camSeat angle travel =
    let
        ( x, y ) =
            shoeCenter

        ( px, py ) =
            yokePivotLocal

        radius =
            sqrt ((x - px) ^ 2 + (y - py) ^ 2)

        toYoke =
            atan2 (y - py) (x - px) + acos ((x + travel - px) / radius)
    in
    rotateAbout settingAxleLocal angle camTip |> rotateAbout yokePivotLocal toYoke


dateSeat =
    camSeat (settingLeverAngle QuickDate) 0.55


faceNormal ( x, y ) ( u, v ) =
    atan2 (x - u) (v - y)


returnFace =
    faceNormal dateSeat camTip


driveFace =
    faceNormal (camSeat (settingLeverAngle SetTime) -0.54) dateSeat



-- The tip centre lies one nose radius off the active face.


camMotion : Float -> ( Float, Float )
camMotion angle =
    let
        ( x, y ) =
            rotateAbout settingAxleLocal angle camTip

        ( px, py ) =
            yokePivotLocal

        ( u, v ) =
            dateSeat

        r =
            sqrt ((x - px) ^ 2 + (y - py) ^ 2)

        limit normal =
            let
                reach =
                    (u - px) * cos normal + (v - py) * sin normal
            in
            atan2 (y - py) (x - px) - normal + acos (reach / r)

        swing =
            if angle <= 0 then
                0

            else
                min (limit returnFace) (limit driveFace)

        ( shoeX, _ ) =
            rotateAbout yokePivotLocal swing shoeCenter
    in
    ( swing, shoeX - groove.center )


clutchInnerR : CrownState -> Float
clutchInnerR state =
    camMotion (settingLeverAngle state) |> Tuple.second


settingLeverAngle : CrownState -> Float
settingLeverAngle state =
    case state of
        PushDay ->
            degrees -6

        RunPos ->
            0

        QuickDate ->
            degrees 10

        SetTime ->
            degrees 20


yokeAngle : CrownState -> Float
yokeAngle state =
    camMotion (settingLeverAngle state) |> Tuple.first



-- GEOMETRY HELPERS


rotatePathAbout : Point -> Float -> Path -> Path
rotatePathAbout center angle =
    List.map (rotateAbout center angle)



-- MAIN PLATE DIAL-SIDE MILLED POCKETS & FIXED POSTS


plateDialCuts : List Solid
plateDialCuts =
    let
        ( mx, my ) =
            minuteXY

        ( scx, scy ) =
            stemPt (Tuple.first springScrewLocal) (Tuple.second springScrewLocal)

        centerMotionWell =
            Cylinder { x = 0, y = 0, zMin = -0.02, radius = 2.85, height = 0.46, bore = 0 }

        minuteMotionWell =
            Cylinder { x = mx, y = my, zMin = -0.02, radius = 2.68, height = 0.46, bore = 0 }

        stemChannel =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = Layout.stemDirection
                , solid =
                    Prism
                        { outline = [ ( 5.1, -1.2 ), ( 14.3, -1.2 ), ( 14.3, 1.2 ), ( 5.1, 1.2 ) ]
                        , holes = []
                        , zMin = -0.02
                        , height = 0.62
                        }
                }

        edge a b c d =
            Geometry.curve a b c d |> List.take 20

        pocket depth path =
            Prism { outline = List.map (\( x, y ) -> Layout.dialMm x y) path, holes = [], zMin = -0.02, height = depth + 0.02 }

        -- Walls follow the shoulders either side of the winding stem.
        lowerKeylessPocket =
            pocket 0.54
                (edge ( 521, 398 ) ( 515, 449 ) ( 515, 512 ) ( 544, 548 )
                    ++ edge ( 544, 548 ) ( 580, 578 ) ( 483, 604 ) ( 510, 645 )
                    ++ edge ( 510, 645 ) ( 553, 718 ) ( 673, 615 ) ( 704, 576 )
                    ++ edge ( 704, 576 ) ( 746, 528 ) ( 765, 480 ) ( 771, 398 )
                    ++ [ ( 771, 398 ) ]
                )

        upperKeylessPocket =
            pocket 0.52
                (edge ( 438, 286 ) ( 441, 231 ) ( 535, 211 ) ( 607, 225 )
                    ++ edge ( 607, 225 ) ( 697, 228 ) ( 758, 281 ) ( 766, 402 )
                    ++ [ ( 766, 402 ), ( 472, 402 ) ]
                    ++ edge ( 460, 387 ) ( 445, 360 ) ( 431, 324 ) ( 438, 286 )
                )

        -- Room at the plate rim for the setting lever across all four stops.
        settingLeverSweep =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = Layout.stemDirection
                , solid =
                    Fuse
                        (List.map (\outline -> Prism { outline = outline, holes = [], zMin = leverZ - 0.08, height = 0.24 })
                            [ [ ( 11.315, 4.604 ), ( 11.086, 4.593 ), ( 11.248, 4.181 ), ( 11.417, 3.694 ), ( 11.545, 3.271 ), ( 11.675, 2.773 ), ( 11.769, 2.341 ), ( 11.859, 1.834 ), ( 11.927, 1.323 ), ( 11.972, 0.824 ), ( 12.34, 1.992 ), ( 12.431, 2.088 ), ( 12.469, 2.192 ), ( 12.478, 2.254 ), ( 12.493, 2.282 ), ( 12.495, 2.34 ), ( 12.507, 2.37 ), ( 12.504, 2.428 ), ( 12.514, 2.459 ), ( 12.506, 2.516 ), ( 12.513, 2.544 ), ( 12.509, 2.579 ), ( 12.382, 2.911 ), ( 12.36, 2.94 ), ( 12.224, 3.052 ), ( 11.624, 4.368 ), ( 11.601, 4.395 ), ( 11.368, 4.59 ) ]
                            , [ ( 12.238, 0.097 ), ( 11.986, 0.576 ), ( 12.0, 0.074 ), ( 11.992, -0.442 ), ( 11.967, -0.883 ), ( 11.919, -1.396 ), ( 11.848, -1.906 ), ( 11.755, -2.413 ), ( 11.64, -2.916 ), ( 11.512, -3.387 ), ( 11.62, -3.351 ), ( 11.657, -3.309 ), ( 11.976, -2.488 ), ( 12.007, -2.498 ), ( 12.176, -2.5 ), ( 12.216, -2.49 ), ( 12.255, -2.452 ), ( 12.267, -2.387 ), ( 12.437, -2.434 ), ( 12.616, -2.42 ), ( 12.654, -2.404 ), ( 12.68, -2.374 ), ( 12.69, -2.338 ), ( 12.689, -2.301 ), ( 12.862, -2.333 ), ( 13.036, -2.305 ), ( 13.074, -2.287 ), ( 13.098, -2.255 ), ( 13.106, -2.215 ), ( 13.102, -2.179 ), ( 13.284, -2.194 ), ( 13.452, -2.151 ), ( 13.487, -2.128 ), ( 13.508, -2.09 ), ( 13.51, -2.053 ), ( 13.461, -1.843 ), ( 13.415, -1.525 ), ( 13.429, -1.49 ), ( 13.592, -1.316 ), ( 13.613, -1.274 ), ( 13.614, -1.241 ), ( 13.564, -0.896 ), ( 13.553, -0.863 ), ( 13.516, -0.828 ), ( 13.223, -0.676 ), ( 12.48, -0.725 ), ( 12.453, -0.721 ), ( 12.433, -0.709 ), ( 12.414, -0.669 ), ( 12.425, -0.631 ), ( 12.449, -0.611 ), ( 12.538, -0.577 ), ( 12.589, -0.548 ), ( 12.642, -0.5 ), ( 12.678, -0.446 ), ( 12.704, -0.378 ), ( 12.711, -0.325 ), ( 12.707, -0.265 ), ( 12.694, -0.213 ), ( 12.669, -0.161 ), ( 12.634, -0.115 ), ( 12.586, -0.073 ), ( 12.536, -0.045 ), ( 12.478, -0.027 ), ( 12.422, -0.022 ), ( 12.323, -0.038 ), ( 12.283, -0.029 ), ( 12.256, 0.01 ) ]
                            ]
                        )
                }

        -- The return leaf travels outside the two circular lands, not
        -- through the fixing below the centre wheel.
        springRace =
            pocket 0.54
                (edge ( 166, 652 ) ( 166, 634 ) ( 187, 629 ) ( 201, 642 )
                    ++ edge ( 201, 642 ) ( 236, 666 ) ( 308, 688 ) ( 348, 689 )
                    ++ edge ( 348, 689 ) ( 360, 689 ) ( 351, 715.6 ) ( 378, 715.6 )
                    ++ edge ( 378, 715.6 ) ( 403, 715.6 ) ( 397, 695 ) ( 409, 693 )
                    ++ edge ( 409, 693 ) ( 451, 684 ) ( 471, 676 ) ( 478, 672 )
                    ++ edge ( 478, 672 ) ( 489, 666 ) ( 488, 691 ) ( 507, 688 )
                    ++ edge ( 507, 688 ) ( 538, 686 ) ( 519, 646 ) ( 526, 612 )
                    ++ [ ( 526, 612 ), ( 588, 609 ) ]
                    ++ edge ( 584, 640 ) ( 556, 723 ) ( 467, 743 ) ( 385, 743 )
                    ++ edge ( 385, 743 ) ( 292, 742 ) ( 232, 715 ) ( 179, 673 )
                    ++ edge ( 179, 673 ) ( 169, 666 ) ( 166, 661 ) ( 166, 652 )
                )

        springScrewTap =
            Cylinder { x = scx, y = scy, zMin = 0.45, radius = 0.34, height = 0.64, bore = 0 }
    in
    [ centerMotionWell
    , minuteMotionWell
    , stemChannel
    , Transform { x = 0, y = 0, z = 0, rz = Layout.stemDirection, solid = TurnedX { z = axisZ, profile = [ ( 0, 5.55 ), ( 1.108, 5.55 ), ( 1.108, 6.32 ), ( 0, 6.32 ) ] } }
    , Transform { x = 0, y = 0, z = 0, rz = Layout.stemDirection, solid = Prism { outline = [ ( 10, -0.42 ), ( 11.81, -0.42 ), ( 11.81, 0.52 ), ( 10, 0.52 ) ], holes = [], zMin = 0.56, height = axisZ - 0.7 } }
    , Transform { x = 0, y = 0, z = 0, rz = Layout.stemDirection, solid = TurnedX { z = axisZ, profile = [ ( 0, 3.02 ), ( 0.178, 3.02 ), ( 0.178, 4.92 ), ( 0.322, 4.92 ), ( 0.322, 8.1 ), ( 0.421, 8.1 ), ( 0.421, 14.3 ), ( 0, 14.3 ) ] } }
    , lowerKeylessPocket
    , springRace
    , upperKeylessPocket
    , settingLeverSweep
    , springScrewTap
    ]


plateDialPosts : List Solid
plateDialPosts =
    let
        ( mx, my ) =
            minuteXY

        ( sx, sy ) =
            Layout.dialMm 718 468

        ( bx, by ) =
            Layout.dialMm 552 628
    in
    [ Cylinder { x = mx, y = my, zMin = 0.195, radius = 0.24, height = 0.305, bore = 0 }
    , Cylinder { x = sx, y = sy, zMin = 0.2, radius = 0.28, height = 0.38, bore = 0 }
    , Revolve { x = bx, y = by, z = 0, profile = [ ( 0, 0.213 ), ( 0.436, 0.213 ), ( 0.47, 0.241 ), ( 0.47, 0.56 ), ( 0, 0.56 ) ] }
    ]



-- PART 26: WINDING STEM WITH SQUARE DRIVE & GROOVE (Fig. 55 · 354 022)


windingStemPart : Part
windingStemPart =
    let
        dx =
            stemShiftMm RunPos

        turned profile =
            TurnedX { z = axisZ, profile = List.map (\( r, distance ) -> ( r, distance + dx )) profile }

        pilotTip =
            turned StemProfile.pilot

        squareDrive =
            Prism
                { outline = [ ( StemProfile.squareStart + dx, -0.18 ), ( StemProfile.squareEnd + dx, -0.18 ), ( StemProfile.squareEnd + dx, 0.18 ), ( StemProfile.squareStart + dx, 0.18 ) ]
                , holes = []
                , zMin = axisZ - 0.18
                , height = 0.36
                }

        outerStem =
            turned StemProfile.shaft

        solid =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = Layout.stemDirection
                , solid = Fuse [ pilotTip, squareDrive, outerStem ]
                }
    in
    { id = "winding-stem"
    , reference = "354 022"
    , name = "Winding stem (square drive & groove)"
    , catalogueStep = 55
    , material = HardenedSteel
    , solid = solid
    , datums = [ Axis "stem-axis" ( 0, 0, axisZ ) ( cos Layout.stemDirection, sin Layout.stemDirection, 0 ) ]
    , dimensions =
        [ ( "Square drive section", Estimated 0.36 "0.36 × 0.36 mm square positively rotating 282 003 clutch" )
        , ( "Axial crown shift", Inferred dx "Push -0.25 / Run 0.00 / Click 1 +0.48 / Click 2 +0.96 mm" )
        ]
    , color = 0x00D0D4DC
    , pivotX = Tuple.first (stemPt (9.5 + dx) 0)
    , pivotY = Tuple.second (stemPt (9.5 + dx) 0)
    }


crownFitting : Bool -> Part
crownFitting seal =
    let
        dx =
            stemShiftMm RunPos

        ( x, y ) =
            stemPt dx 0

        ( px, py ) =
            stemPt (16.7 + dx) 0

        turned profile =
            TurnedX { z = axisZ, profile = profile }

        grip =
            AlongX axisZ (Prism { outline = StemProfile.flutes, holes = [], zMin = StemProfile.gripStart, height = StemProfile.gripLength })
    in
    { id =
        if seal then
            "crown-gasket"

        else
            "crown-cap"
    , reference = "Case fitting"
    , catalogueStep = 55
    , name =
        if seal then
            "Crown tube gasket"

        else
            "Fluted crown and tube"
    , material =
        if seal then
            Rubber

        else
            HardenedSteel
    , solid =
        Transform
            { x = x
            , y = y
            , z = 0
            , rz = Layout.stemDirection
            , solid =
                if seal then
                    turned StemProfile.gasket

                else
                    Fuse [ turned StemProfile.tube, grip, turned StemProfile.cap ]
            }
    , datums = [ Axis "stem-axis" ( 0, 0, axisZ ) ( cos Layout.stemDirection, sin Layout.stemDirection, 0 ) ]
    , dimensions =
        if seal then
            [ ( "Outer diameter", Estimated 1.38 "Slim black crown seal" ), ( "Seal width", Estimated StemProfile.gasketWidth "Narrow section; not a factory dimension" ), ( "Seal land diameter", Estimated 0.98 "Free fit; compression against case tube not specified" ) ]

        else
            [ ( "Crown diameter", Estimated StemProfile.gripDiameter "Case-specific crown enlarged for grip" ), ( "Grip length", Estimated StemProfile.gripLength "Excludes domed ends" ) ]
    , color =
        if seal then
            0x001A1B1F

        else
            0x00D2D3D4
    , pivotX = px
    , pivotY = py
    }



-- PART 27: SLIDING CLUTCH WHEEL WITH SQUARE BORE, SETTING TEETH & YOKE GROOVE (Fig. 56 · 282 003)


clutchWheelPart : Part
clutchWheelPart =
    let
        r0 =
            clutchInnerR RunPos

        -- The yoke runs between the narrow face-wheel flange and the thicker date collar.
        spool =
            TurnedX
                { z = axisZ
                , profile =
                    [ ( 0, r0 + 0.21 )
                    , ( 1.03, r0 + 0.21 )
                    , ( 1.07, r0 + 0.26 )
                    , ( 1.07, r0 + 0.34 )
                    , ( 1.03, r0 + (groove.center - groove.halfWidth) )
                    , ( 0.65, r0 + (groove.center - groove.halfWidth) )
                    , ( 0.6, r0 + 0.42 )
                    , ( 0.6, r0 + 1.15 )
                    , ( 0.65, r0 + (groove.center + groove.halfWidth) )
                    , ( 1.06, r0 + (groove.center + groove.halfWidth) )
                    , ( 1.09, r0 + 1.22 )
                    , ( 1.09, r0 + 1.74 )
                    , ( 1.06, r0 + 1.76 )
                    , ( 0, r0 + 1.76 )
                    ]
                }

        -- Axial face teeth taper to narrow lands. Their pitch runs around
        -- the stem, not along the circumference of a spur gear.
        tooth i =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = toFloat i * tau / 18
                , solid = AlongX 0 (Prism { outline = [ ( -0.21, -0.098 ), ( 0.11, -0.062 ), ( 0.16, -0.039 ), ( 0.16, 0.039 ), ( 0.11, 0.062 ), ( -0.21, 0.098 ) ], holes = [], zMin = 0.572, height = 0.418 })
                }

        faceTeeth =
            AlongX axisZ (Transform { x = 0, y = 0, z = r0, rz = 0, solid = Fuse (List.map tooth (List.range 0 17)) })

        -- Cut each quarter of the annulus on the bias, leaving the
        -- radial driving face proud of the adjoining ramp.
        ramp i =
            let
                sector =
                    Prism { outline = Geometry.section 0.695 1.133 (pi / 4) (pi / 2), holes = [], zMin = 1.31, height = 0.25 }

                -- The bias rises with angle, so each driving step faces back
                -- against the turning direction.
                mill =
                    Transform { x = 0, y = 0, z = 0, rz = pi / 2, solid = AlongX 0 (Prism { outline = [ ( -1.523, 0.001 ), ( -1.308, -1.27 ), ( -1.6, -1.27 ), ( -1.6, 0.001 ) ], holes = [], zMin = -0.01, height = 1.2 }) }
            in
            Transform { x = 0, y = 0, z = 0, rz = toFloat i * pi / 2, solid = Cut sector [ mill ] }

        dogs =
            AlongX axisZ (Transform { x = 0, y = 0, z = r0 + 0.45, rz = 0, solid = Fuse (List.map ramp (List.range 0 3)) })

        squareBore =
            Prism
                { outline = [ ( r0 - 0.08, -0.2 ), ( r0 + 2.1, -0.2 ), ( r0 + 2.1, 0.2 ), ( r0 - 0.08, 0.2 ) ]
                , holes = []
                , zMin = axisZ - 0.2
                , height = 0.4
                }

        solid =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = Layout.stemDirection
                , solid = Fuse [ Cut spool [ squareBore ], faceTeeth, dogs ]
                }
    in
    { id = "clutch-wheel"
    , reference = "282 003"
    , name = "Clutch wheel (18 face teeth / 4 date ramps)"
    , catalogueStep = 56
    , material = HardenedSteel
    , solid = solid
    , datums = [ Axis "clutch-axis" ( 0, 0, axisZ ) ( cos Layout.stemDirection, sin Layout.stemDirection, 0 ) ]
    , dimensions =
        [ ( "Square bore width", Inferred 0.4 "0.020 mm sliding clearance on 0.36 mm square winding stem" )
        , ( "Setting teeth", Inferred 18 "Radial lands counted on the square-bore face of the loose clutch" )
        , ( "Date ramps", Inferred 4 "Four radial steps on the opposite face" )
        , ( "Collar diameter", Estimated 2.18 "Stepped sliding pinion in the 17jewels stem window" )
        , ( "Clutch radial position", Inferred r0 "Run 6.30 / Click 1 Date 6.85 / Click 2 Time 5.76 mm (tooth tips 5.60 mm)" )
        ]
    , color = 0x00B8C0CC
    , pivotX = Tuple.first (stemPt (r0 + 0.8) 0)
    , pivotY = Tuple.second (stemPt (r0 + 0.8) 0)
    }



-- PART 28: TRUE SEIKO 384 007 INTEGRAL-SPRING YOKE (Fig. 52 on manual p. 2 & photo-keyless-zoom.jpg!)
-- The cover sits between the calendar and the two levers.


coverZ : Float
coverZ =
    0.23


coverThickness : Float
coverThickness =
    0.055


leverZ : Float
leverZ =
    0.31


yokePart : Part
yokePart =
    let
        ( px, py ) =
            yokePivotLocal

        -- The shoe slides in the spool groove. The opposite end bends
        -- around the plate to a round head locked in a plate pocket.
        -- Include the loaded tangent in each discretised shoe cheek.
        shoe a stop =
            let
                tangent =
                    a - yokeAngle stop
            in
            (Geometry.arc groove.halfWidth (a - degrees 15) tangent 6
                ++ List.drop 1 (Geometry.arc groove.halfWidth tangent (a + degrees 15) 6)
            )
                |> translatePath shoeCenter

        ramp normal distance =
            let
                ( x, y ) =
                    dateSeat
            in
            ( x - tipRadius * cos normal + distance * sin normal, y - tipRadius * sin normal - distance * cos normal )

        corner =
            tipRadius * tan ((driveFace - returnFace) / 2)

        -- A concentric dwell lets the lever press the day corrector
        -- without moving the clutch.
        dwell =
            List.range 0 14 |> List.map (\i -> rotateAbout settingAxleLocal (degrees (-6 * toFloat i / 14)) (ramp returnFace -0.916))

        blend points =
            Machining.roundCorners 0.125 points |> List.drop 8 |> List.take (8 * (List.length points - 2))

        wing =
            blend [ ( 7.47, 0.54 ), ( 7.4, 1.06 ), ( 7.5, 1.33 ), ( 8.2, 1.67 ), ramp driveFace 1.03, ramp driveFace 0.78 ]
                ++ (Machining.roundCorners 0.05 [ ramp driveFace 0.78, ramp driveFace -corner, ramp returnFace -0.78 ] |> List.drop 8 |> List.take 8)
                ++ dwell
                ++ blend [ ( 7.83, 3.78 ), ( 7.74, 4.14 ), ( 7.08, 5.06 ), ( 6.54, 6.67 ), ( 6.48, 8.28 ), ( 6.14, 8.86 ), ( 5.58, 9.03 ) ]

        tail =
            let
                edge a b c d =
                    Geometry.curve a b c d |> List.take 20

                head =
                    Geometry.arc 14.3 (degrees 53) (degrees 351) 60
                        |> Geometry.shift 183 652

                aroundFixing r a b =
                    Geometry.arc r (degrees a) (degrees b) 32 |> Geometry.shift 507 667
            in
            (edge ( 552, 652 ) ( 547, 655 ) ( 545, 660 ) ( 544, 667 )
                ++ aroundFixing 37 0 68
                ++ List.drop 1 (edge ( 521, 701 ) ( 418, 740.5 ) ( 296, 742.5 ) ( 207, 675 ))
                ++ edge ( 207, 675 ) ( 198, 668 ) ( 196, 666 ) ( 192, 664 )
                ++ head
                ++ edge ( 198, 651 ) ( 203, 656 ) ( 206, 662 ) ( 215, 668 )
                ++ edge ( 215, 668 ) ( 299, 736 ) ( 417, 734 ) ( 517, 692 )
                ++ aroundFixing 27 68 0
                ++ List.drop 1 (edge ( 534, 667 ) ( 534, 656 ) ( 529, 649 ) ( 531, 636 ))
            )
                |> List.map (\( x, y ) -> photoLocal x y)

        cheek =
            Machining.roundCorners 0.24
                [ ( 4.84, 8.48 ), ( 4.83, 7.78 ), ( 5.03, 7.36 ), ( 5.9, 6.91 ), ( 6.1, 6.4 ), ( 6.2, 5.44 ), ( 5.42, 3.55 ), ( 5.42, 3.15 ), ( 5.6, 2.84 ), ( 6.47, 2.1 ), ( 6.63, 1.93 ), ( 6.71, 1.41 ), ( 6.76, 0.32 ) ]

        rawOutline =
            shoe 0 QuickDate ++ wing ++ tail ++ (List.drop 8 cheek |> List.take (List.length cheek - 16)) ++ shoe pi SetTime

        rotated =
            rotatePathAbout yokePivotLocal (yokeAngle RunPos) rawOutline

        body =
            Prism { outline = rotated, holes = [], zMin = leverZ, height = 0.14 }

        pivotBore =
            Cylinder { x = px, y = py, zMin = leverZ - 0.02, radius = 0.495, height = 0.18, bore = 0 }

        ( wx, wy ) =
            stemPt px py

        solid =
            Transform { x = 0, y = 0, z = 0, rz = Layout.stemDirection, solid = Cut body [ pivotBore ] }
    in
    { id = "yoke"
    , reference = "384 007"
    , name = "Yoke with integral spring tail (Fig. 52)"
    , catalogueStep = 52
    , material = HardenedSteel
    , solid = solid
    , datums = [ Axis "yoke-pivot" ( wx, wy, 0 ) ( 0, 0, 1 ) ]
    , dimensions =
        [ ( "Shoe width", Inferred (2 * groove.halfWidth) "Between the shoulders of the clutch groove" )
        , ( "Pivot location (photo)", Inferred (sqrt (wx * wx + wy * wy)) "Shared guide post of the yoke and 388 003 cover" )
        ]
    , color = 0x00C6CEDB
    , pivotX = wx
    , pivotY = wy
    }



-- PART 29: TRUE 3-ARM SEIKO 383 005 SETTING LEVER (Fig. 53 on manual p. 2 & photo-keyless-zoom.jpg!)


settingLeverPart : Part
settingLeverPart =
    let
        ( px, py ) =
            settingAxleLocal

        -- The same radiused point rides the return face and then drives
        -- the longer ramp all the way to the time stop.
        tangent face stop =
            face + pi + yokeAngle stop - settingLeverAngle stop

        point =
            let
                start =
                    tangent returnFace QuickDate

                middle =
                    tangent driveFace SetTime

                finish =
                    tangent driveFace QuickDate
            in
            (Geometry.arc tipRadius (degrees 137) start 2
                ++ List.drop 1 (Geometry.arc tipRadius start middle 22)
                ++ List.drop 1 (Geometry.arc tipRadius middle finish 5)
                ++ List.drop 1 (Geometry.arc tipRadius finish (degrees 249) 3)
            )
                |> translatePath camTip

        stamping =
            [ ( 9.21, 2.712 )
            , ( 9.3, 2.66 )
            , ( 10.355, 1.442 )
            , ( 10.378, 1.42 )
            , ( 10.554, 1.189 )
            , ( 10.568, 1.165 )
            , ( 10.574, 1.136 )
            , ( 10.572, 1.105 )
            , ( 10.394, 0.314 )
            , ( 10.353, 0.231 )
            , ( 10.34, 0.172 )
            , ( 10.344, 0.122 )
            , ( 10.362, 0.055 )
            , ( 10.442, -0.826 )
            , ( 10.424, -1.084 )
            , ( 10.416, -1.116 )
            , ( 10.4, -1.142 )
            , ( 10.119, -1.473 )
            , ( 10.097, -1.493 )
            , ( 10.07, -1.505 )
            , ( 8.023, -1.7 )
            , ( 7.94, -1.715 )
            , ( 7.858, -1.746 )
            , ( 7.766, -1.802 )
            , ( 7.695, -1.87 )
            , ( 7.638, -1.95 )
            , ( 7.598, -2.04 )
            , ( 7.577, -2.135 )
            , ( 7.574, -2.235 )
            , ( 7.594, -2.341 )
            , ( 7.632, -2.432 )
            , ( 7.672, -2.495 )
            , ( 7.995, -2.911 )
            , ( 8.022, -2.936 )
            , ( 8.055, -2.951 )
            , ( 8.089, -2.955 )
            , ( 9.608, -3.002 )
            , ( 9.637, -2.985 )
            , ( 10.632, -1.85 )
            , ( 10.651, -1.836 )
            , ( 10.677, -1.825 )
            , ( 10.873, -1.779 )
            , ( 10.9, -1.777 )
            , ( 10.931, -1.783 )
            , ( 10.963, -1.802 )
            , ( 11.071, -1.937 )
            , ( 11.204, -2.291 )
            , ( 11.219, -2.313 )
            , ( 11.578, -2.484 )
            , ( 11.743, -2.501 )
            , ( 11.768, -2.496 )
            , ( 11.786, -2.481 )
            , ( 11.795, -2.46 )
            , ( 11.821, -2.248 )
            , ( 11.888, -1.926 )
            , ( 11.903, -1.9 )
            , ( 11.928, -1.878 )
            , ( 12.145, -1.768 )
            , ( 12.164, -1.751 )
            , ( 12.171, -1.733 )
            , ( 12.242, -1.392 )
            , ( 12.242, -1.372 )
            , ( 12.23, -1.346 )
            , ( 12.018, -1.112 )
            , ( 11.306, -0.906 )
            , ( 11.27, -0.887 )
            , ( 11.246, -0.857 )
            , ( 11.235, -0.822 )
            , ( 11.238, -0.783 )
            , ( 11.252, -0.754 )
            , ( 11.28, -0.726 )
            , ( 11.323, -0.711 )
            , ( 11.423, -0.709 )
            , ( 11.473, -0.701 )
            , ( 11.531, -0.677 )
            , ( 11.579, -0.642 )
            , ( 11.614, -0.6 )
            , ( 11.638, -0.557 )
            , ( 11.652, -0.509 )
            , ( 11.657, -0.461 )
            , ( 11.652, -0.411 )
            , ( 11.638, -0.363 )
            , ( 11.611, -0.315 )
            , ( 11.579, -0.278 )
            , ( 11.54, -0.248 )
            , ( 11.496, -0.226 )
            , ( 11.455, -0.215 )
            , ( 11.398, -0.208 )
            , ( 11.371, -0.197 )
            , ( 11.342, -0.172 )
            , ( 11.327, -0.145 )
            , ( 11.321, -0.101 )
            , ( 11.335, -0.018 )
            , ( 11.248, 0.615 )
            , ( 11.249, 0.644 )
            , ( 11.254, 0.666 )
            , ( 11.269, 0.691 )
            , ( 12.432, 2.206 )
            , ( 12.439, 2.233 )
            , ( 12.433, 2.572 )
            , ( 12.427, 2.597 )
            , ( 11.394, 4.348 )
            , ( 11.379, 4.363 )
            , ( 11.127, 4.532 )
            , ( 11.101, 4.534 )
            ]

        rawOutline =
            [ ( 8.63, 4.16 ) ] ++ point ++ stamping

        -- Folded lip on the outer ear, standing proud on the dial side.
        lip =
            [ ( 11.798, -2.276 ), ( 11.801, -2.162 ), ( 11.146, -2.08 ), ( 11.222, -2.282 ), ( 11.233, -2.297 ), ( 11.583, -2.465 ), ( 11.742, -2.481 ), ( 11.759, -2.477 ), ( 11.77, -2.468 ), ( 11.776, -2.454 ) ]

        rotated =
            rotatePathAbout settingAxleLocal (settingLeverAngle RunPos) rawOutline

        body =
            Fuse
                [ Prism { outline = rotated, holes = [], zMin = leverZ, height = 0.14 }
                , Prism { outline = rotatePathAbout settingAxleLocal (settingLeverAngle RunPos) lip, holes = [], zMin = leverZ - 0.06, height = 0.07 }
                , Transform { x = px, y = py, z = 0, rz = settingLeverAngle RunPos, solid = Cylinder { x = 11.407 - px, y = -0.46 - py, zMin = 0.181, radius = 0.15, height = leverZ - 0.181, bore = 0 } }
                , Transform { x = px, y = py, z = 0, rz = settingLeverAngle RunPos, solid = Cylinder { x = 10.54 - px, y = 0.16 - py, zMin = leverZ + 0.14, radius = 0.125, height = axisZ - 0.646, bore = 0 } }
                ]

        axleBore =
            Cylinder { x = px, y = py, zMin = leverZ - 0.02, radius = 0.305, height = 0.18, bore = 0 }

        ( wx, wy ) =
            Layout.dialMm 718 468

        solid =
            Transform { x = 0, y = 0, z = 0, rz = Layout.stemDirection, solid = Cut body [ axleBore, Machining.spotface settingAxleLocal (leverZ + 0.14) 0.44 0.028 ] }
    in
    { id = "setting-lever"
    , reference = "383 005"
    , name = "Setting lever (3-arm cam · Fig. 53)"
    , catalogueStep = 53
    , material = HardenedSteel
    , solid = solid
    , datums = [ Axis "setting-lever-axle" ( wx, wy, 0 ) ( 0, 0, 1 ) ]
    , dimensions =
        [ ( "Cam nose radius", Estimated tipRadius "Rounded corner of the triangular driving arm" )
        , ( "Fixed axle bore Ø", Inferred 0.61 "0.025 mm running clearance on non-removable setting lever axle (718, 468)" )
        ]
    , color = 0x00D0D6E0
    , pivotX = wx
    , pivotY = wy
    }



-- PART 30: PHOTO-EXACT WIDE STAMPED SETTING LEVER SPRING PLATE (Fig. 51 · 388 003) & SCREW (Fig. 50 · 012 424)


settingLeverSpringPart : Part
settingLeverSpringPart =
    let
        ( scx, scy ) =
            springScrewLocal

        ( bsx, bsy ) =
            springBossLocal

        ( tpx, tpy ) =
            springTopPinLocal

        -- Both ends register on posts; the middle screw supplies retention.
        plateOutline =
            Machining.roundCorners 0.3
                [ ( 4.67, 8.61 ), ( 4.68, 7.8 ), ( 5.23, 7.14 ), ( 5.8, 6.48 ), ( 5.91, 5.95 ), ( 5.65, 5.56 ), ( 4.94, 4.83 ), ( 4.88, 2.19 ), ( 5.04, 1.71 ), ( 6.63, 1.7 ), ( 8.19, 4.13 ), ( 8.56, 4.39 ), ( 9.02, 4.32 ), ( 9.5, 3.89 ), ( 10.14, 2.28 ), ( 10.54, 1.5 ), ( 11.31, 1.19 ), ( 12.1, 1.68 ), ( 12.23, 2.66 ), ( 11.52, 3.83 ), ( 10.1, 6.81 ), ( 8.81, 7.29 ), ( 8.06, 7.38 ), ( 6.22, 9.04 ), ( 5.35, 9.13 ) ]

        springPlate =
            Prism { outline = plateOutline, holes = [], zMin = coverZ, height = coverThickness }

        bore ( x, y ) radius =
            Cylinder { x = x, y = y, zMin = coverZ - 0.01, radius = radius, height = coverThickness + 0.02, bore = 0 }

        bores =
            [ bore springScrewLocal 0.36, bore ( bsx, bsy ) 0.5, bore ( tpx, tpy ) 0.305 ]

        screw012424 =
            Machining.springScrew ( scx, scy ) (coverZ - 0.04)

        ( wx, wy ) =
            Layout.dialMm 650 570

        solid =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = Layout.stemDirection
                , solid = Fuse [ Cut springPlate (Cylinder { x = scx, y = scy, zMin = coverZ - 0.01, radius = 0.66, height = 0.041, bore = 0 } :: bores), Member 50 "" screw012424 ]
                }
    in
    { id = "setting-lever-spring"
    , reference = "388 003 / 012 424"
    , name = "Setting lever spring plate (photo-exact)"
    , catalogueStep = 51
    , material = NickelSilver
    , solid = solid
    , datums = [ Plane "spring-dial-face" coverZ, Axis "spring-screw" ( wx, wy, 0 ) ( 0, 0, 1 ) ]
    , dimensions =
        [ ( "Stamped cover plate thickness", Estimated coverThickness "Fits between the calendar and lever planes" )
        ]
    , color = 0x00B4BCC8
    , pivotX = wx
    , pivotY = wy
    }



-- PART 31: CANNON PINION (Fig. 24 · 225 005 — 16T hollow crimped steel sleeve)


cannonPinionPart : Part
cannonPinionPart =
    let
        pCan =
            Train.pitch Train.cannon

        pitchR =
            pCan.wheel * scaleMm

        pinion =
            Prism
                { outline = Cycloid.cadOutline Train.cannon.wheel Train.cannon.pinion pitchR
                , holes = [ circlePath 16 0.15 ]
                , zMin = 0.306
                , height = 0.114
                }

        sleeve =
            Revolve
                { x = 0
                , y = 0
                , z = 0
                , profile =
                    [ ( 0.15, HandFit.minute.tip )
                    , ( 0.417, HandFit.minute.tip )
                    , ( HandFit.minute.radius, HandFit.minute.tip + 0.03 )
                    , ( HandFit.minute.radius, -0.88 )
                    , ( 0.34, -0.84 )
                    , ( 0.34, -0.48 )
                    , ( 0.285, -0.44 )
                    , ( 0.285, -0.35 )
                    , ( 0.34, -0.31 )
                    , ( 0.34, 0.4 )
                    , ( 0.32, 0.42 )
                    , ( 0.15, 0.42 )
                    ]
                }

        solid =
            Transform { x = 0, y = 0, z = 0, rz = Layout.stemDirection, solid = Fuse [ pinion, sleeve ] }
    in
    { id = "cannon-pinion"
    , reference = "225 005"
    , name = "Cannon pinion (16T hollow sleeve)"
    , catalogueStep = 24
    , material = HardenedSteel
    , solid = solid
    , datums = [ Axis "cannon-axis" ( 0, 0, 0 ) ( 0, 0, 1 ), Plane "cannon-mesh-midplane" 0.363 ]
    , dimensions =
        [ ( "Pinion tooth count", Documented 16 (TeardownPhoto "16T steel cannon pinion driving 48T minute wheel (3:1)") )
        , ( "Hollow inner bore Ø", Inferred 0.3 "Clears Ø 0.19 mm fourth wheel sweep-seconds shaft by 0.055 mm" )
        ]
    , color = 0x008A929E
    , pivotX = 0
    , pivotY = 0
    }



-- PART 32: MINUTE WHEEL (Fig. 23 · 261 006 — 48T solid-web dark steel + 12T pinion)


minuteWheelPart : Part
minuteWheelPart =
    let
        ( mx, my ) =
            minuteXY

        pCan =
            Train.pitch Train.cannon

        wheelPitchR =
            pCan.pinion * scaleMm

        pHour =
            Train.pitch Train.hour

        pinPitchR =
            pHour.wheel * scaleMm

        wheel =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = Layout.stemDirection + pi + 0.5 * tau / toFloat Train.cannon.pinion
                , solid =
                    Prism
                        { outline = Cycloid.cadOutline Train.cannon.pinion Train.cannon.wheel wheelPitchR
                        , holes = [ circlePath 32 0.26, translatePath ( 1.86, 0 ) (circlePath 12 0.105) ]
                        , zMin = 0.3
                        , height = 0.12
                        }
                }

        pinion =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = Layout.stemDirection + pi
                , solid =
                    Prism
                        { outline = Cycloid.cadOutline Train.hour.wheel Train.hour.pinion pinPitchR
                        , holes = [ circlePath 16 0.26 ]
                        , zMin = 0.21
                        , height = 0.09
                        }
                }

        solid =
            Transform { x = mx, y = my, z = 0, rz = 0, solid = Fuse [ wheel, pinion ] }
    in
    { id = "minute-wheel"
    , reference = "261 006"
    , name = "Minute wheel (48T solid-web / 12L)"
    , catalogueStep = 23
    , material = HardenedSteel
    , solid = solid
    , datums = [ Axis "minute-stud" ( mx, my, 0 ) ( 0, 0, 1 ), Plane "minute-wheel-midplane" 0.36 ]
    , dimensions =
        [ ( "Wheel tooth count", Documented 48 (TeardownPhoto "Solid-web grey steel 48T wheel at (485, 398) px") )
        , ( "Pinion leaf count", Documented 12 (TeardownPhoto "12L steel pinion driving 48T hour wheel (4:1)") )
        ]
    , color = 0x007E8794
    , pivotX = mx
    , pivotY = my
    }



-- PART 33: HOUR WHEEL (Fig. 14 · 271 007 — 48T solid-web steel wheel coaxial around cannon pinion)


hourWheelPart : Part
hourWheelPart =
    let
        pHour =
            Train.pitch Train.hour

        pitchR =
            pHour.pinion * scaleMm

        wheel =
            Prism
                { outline = Cycloid.cadOutline Train.hour.pinion Train.hour.wheel pitchR
                , holes = [ circlePath 20 0.375 ]
                , zMin = 0.21
                , height = 0.075
                }

        pipe =
            Revolve
                { x = 0
                , y = 0
                , z = 0
                , profile =
                    [ ( 0.385, HandFit.hour.tip )
                    , ( 0.72, HandFit.hour.tip )
                    , ( HandFit.hour.radius, HandFit.hour.tip + 0.025 )
                    , ( HandFit.hour.radius, -0.095 )
                    , ( 0.62, -0.055 )
                    , ( 0.62, 0.074 )
                    , ( 0.64, 0.1 )
                    , ( 0.64, 0.12 )
                    , ( 0.62, 0.12 )
                    , ( 0.62, 0.285 )
                    , ( 0.375, 0.285 )
                    , ( 0.375, HandFit.hour.tip + 0.015 )
                    ]
                }

        solid =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = Layout.stemDirection + 0.5 * tau / toFloat Train.hour.pinion
                , solid = Fuse [ wheel, pipe ]
                }
    in
    { id = "hour-wheel"
    , reference = "271 007"
    , name = "Hour wheel (48T solid-web + pipe)"
    , catalogueStep = 14
    , material = HardenedSteel
    , solid = solid
    , datums = [ Axis "hour-axis" ( 0, 0, 0 ) ( 0, 0, 1 ), Plane "hour-mesh-midplane" 0.2475 ]
    , dimensions =
        [ ( "Wheel tooth count", Documented 48 (TeardownPhoto "48T solid-web steel hour wheel (12:1 total reduction, m = 0.1077 mm)") )
        , ( "Cannon bore clearance", Inferred 0.035 "0.035 mm radial clearance around 225 005 cannon pinion sleeve" )
        ]
    , color = 0x00929BA8
    , pivotX = 0
    , pivotY = 0
    }



-- KEYLESS & MOTION WORKS PARTS


parts : List Part
parts =
    [ windingStemPart
    , crownFitting False
    , crownFitting True
    , clutchWheelPart
    , yokePart
    , settingLeverPart
    , settingLeverSpringPart
    , cannonPinionPart
    , minuteWheelPart
    , hourWheelPart
    ]



-- MATING & CLEARANCE RULES


rules : List MatingRule
rules =
    [ { partA = "winding-stem", partB = "crown-cap", kind = FixedJoint, description = "Crown tube seats on stem shoulder" }
    , { partA = "crown-cap", partB = "crown-gasket", kind = FixedJoint, description = "Rubber seal seated on the tube land" }
    , { partA = "main-plate", partB = "crown-cap", kind = MustNotTouch { minClearanceMm = 0.25 }, description = "External crown clears movement rim" }
    , { partA = "main-plate", partB = "crown-gasket", kind = MustNotTouch { minClearanceMm = 1.5 }, description = "Seal remains outside the caliber" }
    , { partA = "winding-stem", partB = "clutch-wheel", kind = RunningClearance { minMm = 0.01, maxMm = 0.04 }, description = "282 003 square bore sliding smoothly on 354 022 square drive" }
    , { partA = "main-plate", partB = "yoke", kind = RunningClearance { minMm = 0.01, maxMm = 0.05 }, description = "384 007 yoke pivoting on main-plate stud under 388 003 wing" }
    , { partA = "main-plate", partB = "setting-lever", kind = RunningClearance { minMm = 0.01, maxMm = 0.05 }, description = "383 005 setting lever pivoting on fixed main-plate axle" }
    , { partA = "main-plate", partB = "clutch-wheel", kind = MustNotTouch { minClearanceMm = 0.015 }, description = "Sliding clutch clears the stem window" }
    , { partA = "main-plate", partB = "winding-stem", kind = MustNotTouch { minClearanceMm = 0.015 }, description = "Stem turns freely in the channel" }
    , { partA = "main-plate", partB = "minute-wheel", kind = RunningClearance { minMm = 0.01, maxMm = 0.04 }, description = "261 006 minute wheel running on main-plate dial-side stud" }
    , { partA = "cannon-pinion", partB = "fourth-wheel", kind = RunningClearance { minMm = 0.02, maxMm = 0.08 }, description = "241 010 fourth wheel sweep-seconds shaft coaxial inside 225 005 cannon bore" }
    , { partA = "cannon-pinion", partB = "hour-wheel", kind = RunningClearance { minMm = 0.015, maxMm = 0.06 }, description = "271 007 hour wheel running concentrically around 225 005 cannon sleeve" }
    , { partA = "main-plate", partB = "setting-lever-spring", kind = FixedJoint, description = "388 003 C/boomerang spring plate clamped to main plate by 012 424 screw" }
    , { partA = "cannon-pinion", partB = "minute-wheel", kind = SlidingContact, description = "16T cannon pinion driving 48T minute wheel (3:1)" }
    , { partA = "minute-wheel", partB = "hour-wheel", kind = SlidingContact, description = "12L minute pinion driving 48T hour wheel (4:1 -> 12:1)" }
    , { partA = "setting-lever", partB = "yoke", kind = SlidingContact, description = "383 005 cam bears on the sprung 384 007 follower" }
    , { partA = "yoke", partB = "clutch-wheel", kind = SlidingContact, description = "384 007 shoe bears on the cheeks of the 282 003 groove" }
    , { partA = "setting-lever", partB = "winding-stem", kind = MustNotTouch { minClearanceMm = 0.02 }, description = "383 005 arm engages 354 022 setting neck cleanly" }
    , { partA = "main-plate", partB = "date-dial", kind = MustNotTouch { minClearanceMm = 0.01 }, description = "Date ring clears dial-side posts" }
    , { partA = "main-plate", partB = "day-disk-star", kind = MustNotTouch { minClearanceMm = 0.01 }, description = "Day disk clears dial-side posts" }
    , { partA = "setting-lever-spring", partB = "date-dial-guard", kind = MustNotTouch { minClearanceMm = 0.02 }, description = "Guard clears the setting spring" }
    , { partA = "setting-lever-spring", partB = "date-dial", kind = MustNotTouch { minClearanceMm = 0.015 }, description = "Date ring runs above the spring and screw head" }
    , { partA = "setting-lever-spring", partB = "day-disk-star", kind = MustNotTouch { minClearanceMm = 0.02 }, description = "Day disk clears the setting spring" }
    , { partA = "setting-lever-spring", partB = "day-jumper", kind = MustNotTouch { minClearanceMm = 0.02 }, description = "Day jumper clears the setting spring" }
    , { partA = "setting-lever-spring", partB = "yoke", kind = MustNotTouch { minClearanceMm = 0.02 }, description = "388 003 cover plate retains 384 007 yoke with axial freedom" }
    , { partA = "setting-lever-spring", partB = "setting-lever", kind = MustNotTouch { minClearanceMm = 0.02 }, description = "388 003 cover plate retains 383 005 setting lever with axial freedom" }
    , { partA = "clutch-wheel", partB = "minute-wheel", kind = MustNotTouch { minClearanceMm = 0.2 }, description = "In Run/Date/Push, 282 003 clutch clears 261 006 minute wheel" }
    , { partA = "cannon-pinion", partB = "center-wheel", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "225 005 cannon pinion sits cleanly on dial side below 224 007 center wheel" }
    ]


stackChecks : List StackCheck
stackChecks =
    [ { id = "spring-to-levers-z", name = "388 003 plate to yoke/setting lever Z clearance", actualMm = leverZ - (coverZ + coverThickness), minMm = 0.015, maxMm = 0.15, provenance = "Estimated", note = "Levers pivot freely beneath 388 003 cover plate" }
    ]


measuredChecks : List MeasuredCheck
measuredChecks =
    [ { id = "keyless-dial-flush", name = "Setting screw clearance behind the dial seat", measure = Floor "setting-lever-spring", minMm = 0.01, maxMm = 0.2, provenance = "Inferred", note = "012 424 screw head clears the dial underside" }
    , { id = "motion-web-clearance", name = "Cannon pinion to center wheel clearance", measure = Gap "cannon-pinion" "center-wheel", minMm = 0.03, maxMm = 0.3, provenance = "Inferred", note = "Solid plate web separates dial-side motion works from train side" }
    ]
