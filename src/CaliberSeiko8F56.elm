module CaliberSeiko8F56 exposing
    ( assembly
    , catalogue
    , disassemblyPhases
    , disassemblySteps
    , layers
    , lubricationPoints
    , pigment
    , reassemblyPhases
    , reassemblySteps
    )

{-| Seiko Cal. 8F56A (High-Accuracy 196,608 Hz Quartz · Perpetual Calendar to 2100 · True GMT · 4 Jewels)

Grounded in the official Seiko Parts Catalogue / Technical Guide for Cal. 4F56A, 8F56A, 8F58A:

  - Size: Ø26.4 × 25.6 mm outside (24.8 mm casing Ø), 4.80 mm height incl. battery, 4 Jewels
  - Oscillator: 196,608 Hz high-frequency quartz (±20 sec/year), logical pattern-cutting regulation
  - Dual Motors:
    1.  2-pole step motor (4002 115 coil, 4239 115 stator, 4146 116 rotor) for 1 Hz time + 24H GMT
    2.  Piezoelectric ultrasonic motor (4234 115 stator, 4062 117 rotor) for perpetual calendar
  - Power: BR2412 / CR2412 3.0 V lithium battery (~10-year life, < 1.3 µA whole-movement draw)
  - Programming: AC reset (> 3 s) + Ø / Y / M / D perpetual calendar terminal input

-}

import Cad exposing (..)
import Catalogue
import Cycloid
import Dial
import Disassembly exposing (Action(..), Beacon, Risk(..))
import Geometry exposing (Node, Point, arc, polar, tau)
import Json.Encode as E
import Lubrication exposing (Oil(..), Point3D, Side(..), Spot)
import Reassembly exposing (Checkpoint(..))


ultraXY : Point
ultraXY =
    ( -5.4, 3.8 )


rotorXY : Point
rotorXY =
    ( 4.6, 4.8 )


fifthXY : Point
fifthXY =
    ( 2.2, 3.2 )


thirdXY : Point
thirdXY =
    ( -2.2, 2.2 )


coilXY : Point
coilXY =
    ( 1.2, 8.2 )


gmtWheelXY : Point
gmtWheelXY =
    ( 4.6, -4.4 )


dateDrvXY : Point
dateDrvXY =
    ( -5.8, -3.6 )


minXY : Point
minXY =
    ( 4.8, -1.6 )



-- =============================================================================
-- OPEN CASCADE 3D SCULPTED CAD (SEIKO 8F56A PERPETUAL CALENDAR GMT · 27 PARTS)
-- =============================================================================


gearSolid : Int -> Float -> Float -> Float -> Solid
gearSolid teeth pitchR zMin h =
    Prism { outline = Cycloid.cadOutline teeth 10 pitchR, holes = [], zMin = zMin, height = h }


spokedWheelSolid : Int -> Float -> Float -> Float -> Int -> Float -> Float -> Solid
spokedWheelSolid teeth pitchR rimInnerR hubR spokes zMin h =
    let
        stepAngle =
            tau / toFloat spokes

        halfGap =
            stepAngle * 0.34

        windowAt i =
            let
                a0 =
                    toFloat i * stepAngle - halfGap

                a1 =
                    toFloat i * stepAngle + halfGap
            in
            ringOutline hubR rimInnerR a0 a1 10

        windows =
            List.map windowAt (List.range 0 (spokes - 1))
    in
    Prism
        { outline = Cycloid.cadOutline teeth 10 pitchR
        , holes = windows
        , zMin = zMin
        , height = h
        }


ringOutline : Float -> Float -> Float -> Float -> Int -> List Point
ringOutline rInner rOuter aStart aEnd steps =
    let
        outer =
            arc rOuter aStart aEnd steps

        inner =
            List.reverse (arc rInner aStart aEnd steps)
    in
    outer ++ inner


roundedRectOutline : Float -> Float -> Float -> Float -> Float -> List Point
roundedRectOutline x0 y0 x1 y1 rRaw =
    let
        r =
            min rRaw (min ((x1 - x0) * 0.45) ((y1 - y0) * 0.45))

        corner cx cy a0 a1 =
            arc r a0 a1 6 |> List.map (\( x, y ) -> ( cx + x, cy + y ))
    in
    corner (x1 - r) (y0 + r) (-pi / 2) 0
        ++ corner (x1 - r) (y1 - r) 0 (pi / 2)
        ++ corner (x0 + r) (y1 - r) (pi / 2) pi
        ++ corner (x0 + r) (y0 + r) pi (1.5 * pi)


capsuleOutline : Point -> Point -> Float -> List Point
capsuleOutline ( x0, y0 ) ( x1, y1 ) r =
    let
        ang =
            atan2 (y1 - y0) (x1 - x0)

        end1 =
            arc r (ang - pi / 2) (ang + pi / 2) 10 |> List.map (\( x, y ) -> ( x1 + x, y1 + y ))

        end0 =
            arc r (ang + pi / 2) (ang + 1.5 * pi) 10 |> List.map (\( x, y ) -> ( x0 + x, y0 + y ))
    in
    end1 ++ end0


traceSegment : Point -> Point -> Float -> Float -> Float -> Solid
traceSegment p0 p1 halfW zMin h =
    Paint 0x002C8C5E
        (Prism
            { outline = capsuleOutline p0 p1 halfW
            , holes = []
            , zMin = zMin
            , height = h
            }
        )


enigPad : Point -> Float -> Float -> Float -> Float -> Solid
enigPad ( x, y ) outerR boreR zMin h =
    Paint 0x00F0C24B
        (Cylinder { x = x, y = y, zMin = zMin, radius = outerR, height = h, bore = boreR })


smdCapacitor : Point -> Float -> Float -> Float -> Solid
smdCapacitor ( x, y ) rz zMin h =
    Transform
        { x = x
        , y = y
        , z = 0
        , rz = rz
        , solid =
            Fuse
                [ Paint 0x009C7648
                    (Prism
                        { outline = roundedRectOutline -0.45 -0.28 0.45 0.28 0.06
                        , holes = []
                        , zMin = zMin
                        , height = h
                        }
                    )
                , Paint 0x00D8DDE5
                    (Prism
                        { outline = roundedRectOutline -0.64 -0.3 -0.4 0.3 0.05
                        , holes = []
                        , zMin = zMin
                        , height = h + 0.01
                        }
                    )
                , Paint 0x00D8DDE5
                    (Prism
                        { outline = roundedRectOutline 0.4 -0.3 0.64 0.3 0.05
                        , holes = []
                        , zMin = zMin
                        , height = h + 0.01
                        }
                    )
                ]
        }


screwSolid : Point -> Float -> Float -> Float -> Solid
screwSolid ( x, y ) zMin headR h =
    Fuse
        [ Cylinder { x = x, y = y, zMin = zMin - 0.04, radius = headR * 0.48, height = 0.08, bore = 0 }
        , Cut
            (Cylinder { x = x, y = y, zMin = zMin, radius = headR, height = h, bore = 0 })
            [ Transform
                { x = x
                , y = y
                , z = 0
                , rz = 0.45
                , solid =
                    Prism
                        { outline =
                            [ ( -headR * 1.05, -0.045 )
                            , ( headR * 1.05, -0.045 )
                            , ( headR * 1.05, 0.045 )
                            , ( -headR * 1.05, 0.045 )
                            ]
                        , holes = []
                        , zMin = zMin + h * 0.56
                        , height = h * 0.52
                        }
                }
            ]
        ]


rubyJewel : Point -> Float -> Float -> Float -> Solid
rubyJewel ( x, y ) zMin outerR h =
    Fuse
        [ Paint 0x00D8BD74 (Cylinder { x = x, y = y, zMin = zMin, radius = outerR * 1.28, height = h * 0.85, bore = outerR * 0.96 })
        , Paint 0x00E84B8A (Cylinder { x = x, y = y, zMin = zMin + 0.01, radius = outerR, height = h, bore = outerR * 0.32 })
        ]


platePart : Part
platePart =
    let
        ( ux, uy ) =
            ultraXY

        ( rx, ry ) =
            rotorXY

        ( fx, fy ) =
            fifthXY

        ( tx, ty ) =
            thirdXY

        ( cx, cy ) =
            coilXY

        chassis =
            Cut
                (Fuse
                    [ Cylinder { x = 0, y = 0, zMin = 0.78, radius = 12.8, height = 0.36, bore = 1.05 }
                    , Cylinder { x = 0, y = 0, zMin = 1.08, radius = 12.35, height = 0.58, bore = 1.05 }
                    ]
                )
                [ -- Milled circular pockets for ultrasonic motor, step rotor, fifth, third, center & coil
                  Cylinder { x = ux, y = uy, zMin = 1.18, radius = 2.65, height = 0.54, bore = 0 }
                , Cylinder { x = rx, y = ry, zMin = 1.24, radius = 1.62, height = 0.46, bore = 0 }
                , Cylinder { x = fx, y = fy, zMin = 1.38, radius = 2.15, height = 0.32, bore = 0 }
                , Cylinder { x = tx, y = ty, zMin = 1.38, radius = 2.35, height = 0.32, bore = 0 }
                , Cylinder { x = 0, y = 0, zMin = 1.34, radius = 3.55, height = 0.36, bore = 0 }
                , Prism
                    { outline = roundedRectOutline (cx - 4.4) (cy - 1.5) (cx + 4.4) (cy + 1.5) 0.7
                    , holes = []
                    , zMin = 1.38
                    , height = 0.32
                    }
                , -- Setting stem channel at 3 o'clock
                  Prism
                    { outline = roundedRectOutline 5.0 -0.95 13.0 0.95 0.35
                    , holes = []
                    , zMin = 1.0
                    , height = 0.7
                    }
                , -- Dial-side calendar & GMT relief pocket
                  Cylinder { x = 0, y = 0, zMin = 0.74, radius = 9.2, height = 0.16, bore = 2.1 }
                ]

        pins =
            [ Paint 0x00D8BD74 (Cylinder { x = -6.8, y = -7.8, zMin = 1.56, radius = 0.34, height = 0.24, bore = 0 })
            , Paint 0x00D8BD74 (Cylinder { x = 7.6, y = -6.6, zMin = 1.56, radius = 0.34, height = 0.24, bore = 0 })
            , Paint 0x00D8BD74 (Cylinder { x = -8.4, y = 6.2, zMin = 1.56, radius = 0.34, height = 0.24, bore = 0 })
            , rubyJewel rotorXY 1.18 0.38 0.14
            , rubyJewel fifthXY 1.3 0.36 0.14
            , rubyJewel thirdXY 1.3 0.36 0.14
            ]
    in
    { id = "s8f56-plate"
    , reference = "0100 138"
    , name = "Main plate (8F56A)"
    , catalogueStep = 0
    , material = NickelSilver
    , solid = Fuse (chassis :: pins)
    , datums = [ Plane "s8f56-plate-top" 1.66 ]
    , dimensions =
        [ ( "Outside diameter", Documented 26.4 (ServiceManual 1 "Ø26.4 × 25.6 mm outside, 24.8 mm casing Ø") )
        , ( "Movement height", Documented 4.8 (ServiceManual 1 "4.80 mm total height including BR2412 battery") )
        ]
    , color = 0x00B8BEC8
    , pivotX = 0
    , pivotY = 0
    }


dialFeetPart : Part
dialFeetPart =
    let
        foot1 =
            Cylinder { x = -11.0, y = 4.4, zMin = -0.35, radius = 0.35, height = 0.42, bore = 0 }

        foot2 =
            Cylinder { x = 11.0, y = -4.4, zMin = -0.35, radius = 0.35, height = 0.42, bore = 0 }
    in
    { id = "s8f56-dial"
    , reference = "Dial"
    , name = "GMT dial & feet"
    , catalogueStep = 2
    , material = Brass
    , solid = Fuse [ foot1, foot2 ]
    , datums = [ Plane "s8f56-dial-face" -0.35 ]
    , dimensions = [ ( "Date aperture", Documented 3.0 (ServiceManual 7 "3 o'clock calendar window for 0878 356 date dial") ) ]
    , color = 0x00D8D6CF
    , pivotX = 0
    , pivotY = 0
    }


dialHoldingRingPart : Part
dialHoldingRingPart =
    let
        ring =
            Fuse
                [ Cylinder { x = 0, y = 0, zMin = -0.26, radius = 12.6, height = 0.14, bore = 11.45 }
                , Cylinder { x = 0, y = 0, zMin = -0.2, radius = 12.6, height = 0.08, bore = 12.1 }
                ]
    in
    { id = "s8f56-dial-ring"
    , reference = "0884 166"
    , name = "Holding ring for dial"
    , catalogueStep = 3
    , material = Rubber
    , solid = ring
    , datums = [ Plane "s8f56-dial-ring-face" -0.26 ]
    , dimensions = [ ( "Outer diameter", Documented 25.2 (ServiceManual 2 "0884 166 dial holding ring (8F56A/8F58A)") ) ]
    , color = 0x00525965
    , pivotX = 0
    , pivotY = 0
    }


dateGuardPart : Part
dateGuardPart =
    let
        body =
            Cut
                (Prism
                    { outline = ringOutline 6.4 11.2 (degrees -40) (degrees 200) 64
                    , holes = []
                    , zMin = -0.06
                    , height = 0.08
                    }
                )
                [ -- Guide pin locating holes A & B
                  Cylinder { x = 8.8, y = -2.2, zMin = -0.1, radius = 0.42, height = 0.16, bore = 0 }
                , Cylinder { x = -8.6, y = 2.6, zMin = -0.1, radius = 0.42, height = 0.16, bore = 0 }
                ]

        -- Three screwless bayonet locking protrusions (C, D, E) per Tech Guide p.18-19
        tabD =
            Prism
                { outline = ringOutline 10.9 12.25 (degrees 76) (degrees 104) 12
                , holes = []
                , zMin = -0.06
                , height = 0.08
                }

        tabC =
            Prism
                { outline = ringOutline 10.9 12.25 (degrees -30) (degrees -10) 10
                , holes = []
                , zMin = -0.06
                , height = 0.08
                }

        tabE =
            Prism
                { outline = ringOutline 10.9 12.25 (degrees 172) (degrees 192) 10
                , holes = []
                , zMin = -0.06
                , height = 0.08
                }
    in
    { id = "s8f56-date-guard"
    , reference = "0808 127"
    , name = "Date dial guard (screwless bayonet)"
    , catalogueStep = 14
    , material = NickelSilver
    , solid = Fuse [ body, tabD, tabC, tabE ]
    , datums = [ Plane "s8f56-date-guard-face" -0.06 ]
    , dimensions = [ ( "Retention", Documented 3.0 (ServiceManual 18 "3 bayonet protrusions (C/D/E) + 2 guide pins (A/B); zero screws") ) ]
    , color = 0x00C6CBD4
    , pivotX = 0
    , pivotY = 0
    }


gmtClutchPart : Part
gmtClutchPart =
    let
        wheel =
            Cut
                (spokedWheelSolid 36 2.75 2.15 1.35 4 -0.14 0.14)
                [ Cylinder { x = 0, y = 0, zMin = -0.18, radius = 1.05, height = 0.24, bore = 0 } ]
    in
    { id = "s8f56-24h-clutch"
    , reference = "0273 113"
    , name = "24-hour clutch wheel"
    , catalogueStep = 15
    , material = Brass
    , solid = wheel
    , datums = [ Axis "s8f56-24h-axis" ( 0, 0, -0.14 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Role", Documented 24.0 (ServiceManual 4 "Drives central 24-hour GMT hand") ) ]
    , color = 0x00E0BA58
    , pivotX = 0
    , pivotY = 0
    }


dialWasherPart : Part
dialWasherPart =
    let
        washer =
            Cylinder { x = 0, y = 0, zMin = -0.22, radius = 1.48, height = 0.05, bore = 1.05 }
    in
    { id = "s8f56-dial-washer"
    , reference = "0491 016"
    , name = "Dial washer"
    , catalogueStep = 16
    , material = Brass
    , solid = washer
    , datums = [ Axis "s8f56-washer-axis" ( 0, 0, -0.22 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Tension", Documented 1.0 (ServiceManual 4 "Curved brass dial washer holding 0273 113 axial play") ) ]
    , color = 0x00D8BD74
    , pivotX = 0
    , pivotY = 0
    }


dateDialPart : Part
dateDialPart =
    let
        ring =
            Fuse
                [ Cylinder { x = 0, y = 0, zMin = 0.08, radius = 12.05, height = 0.14, bore = 8.9 }
                , Cylinder { x = 0, y = 0, zMin = 0.1, radius = 8.95, height = 0.1, bore = 8.55 }
                ]
    in
    { id = "s8f56-date-dial"
    , reference = "0878 356"
    , name = "Date dial (1–31 perpetual calendar ring)"
    , catalogueStep = 17
    , material = NickelSilver
    , solid = ring
    , datums = [ Plane "s8f56-date-dial-face" 0.08 ]
    , dimensions = [ ( "Outer diameter", Inferred 24.1 "3 o'clock black-on-white 1–31 perpetual calendar ring" ) ]
    , color = 0x00EFECE4
    , pivotX = 0
    , pivotY = 0
    }


hourWheelPart : Part
hourWheelPart =
    let
        gear =
            Fuse
                [ Cut
                    (spokedWheelSolid 36 2.9 2.3 1.42 5 0.06 0.14)
                    [ Cylinder { x = 0, y = 0, zMin = 0.02, radius = 0.9, height = 0.24, bore = 0 } ]
                , Cylinder { x = 0, y = 0, zMin = -0.02, radius = 1.18, height = 0.28, bore = 0.9 }
                ]
    in
    { id = "s8f56-hour-wheel"
    , reference = "0273 114"
    , name = "Hour wheel (with dedicated lube hole)"
    , catalogueStep = 18
    , material = Brass
    , solid = gear
    , datums = [ Axis "s8f56-hour-axis" ( 0, 0, 0.06 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Hand height code", Documented 2.0 (ServiceManual 6 "Discrimination code 2 — pairs with 0221 122 / 0241 167") ) ]
    , color = 0x00E4C368
    , pivotX = 0
    , pivotY = 0
    }


inter24hWheelPart : Part
inter24hWheelPart =
    let
        inter24 =
            Transform
                { x = 2.6
                , y = -3.0
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ spokedWheelSolid 22 1.85 1.38 0.65 4 0.14 0.14
                        , Paint 0x00C8CED8 (Cylinder { x = 0, y = 0, zMin = 0.1, radius = 0.42, height = 0.22, bore = 0.18 })
                        ]
                }
    in
    { id = "s8f56-inter-24h"
    , reference = "0817 117"
    , name = "Intermediate 24-hour wheel"
    , catalogueStep = 19
    , material = Brass
    , solid = inter24
    , datums = [ Axis "s8f56-inter-24h-axis" ( 2.6, -3.0, 0.14 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Function", Documented 1.0 (ServiceManual 4 "Couples 1019 114 24-hour wheel to 0273 113 24-hour clutch") ) ]
    , color = 0x00D8B85C
    , pivotX = 2.6
    , pivotY = -3.0
    }


hourCorrector3Part : Part
hourCorrector3Part =
    let
        corr3 =
            Transform
                { x = 3.2
                , y = 1.8
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ spokedWheelSolid 20 1.65 1.2 0.58 4 0.14 0.14
                        , Paint 0x00C8CED8 (Cylinder { x = 0, y = 0, zMin = 0.1, radius = 0.38, height = 0.22, bore = 0.18 })
                        ]
                }
    in
    { id = "s8f56-corr-3"
    , reference = "0168 014"
    , name = "3rd hour corrector wheel"
    , catalogueStep = 20
    , material = Brass
    , solid = corr3
    , datums = [ Axis "s8f56-corr3-axis" ( 3.2, 1.8, 0.14 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Function", Documented 1.0 (ServiceManual 4 "Final stage of Click-1 independent jumping-hour corrector") ) ]
    , color = 0x00E4C368
    , pivotX = 3.2
    , pivotY = 1.8
    }


dateJumperPart : Part
dateJumperPart =
    let
        jumper =
            Prism
                { outline = ringOutline 7.35 8.25 (degrees 12) (degrees 164) 44
                , holes = []
                , zMin = 0.24
                , height = 0.09
                }

        beak =
            Prism
                { outline = capsuleOutline ( 0.0, 8.0 ) ( 0.4, 8.7 ) 0.32
                , holes = []
                , zMin = 0.24
                , height = 0.09
                }

        s1 =
            polar 7.8 (degrees 20)

        s2 =
            polar 7.8 (degrees 75)

        s3 =
            polar 7.8 (degrees 125)

        s4 =
            polar 7.8 (degrees 158)
    in
    { id = "s8f56-date-jumper"
    , reference = "0810 116 / 0012 354 (×4)"
    , name = "Date jumper & 4 screws"
    , catalogueStep = 22
    , material = HardenedSteel
    , solid =
        Fuse
            [ jumper
            , beak
            , screwSolid s1 0.24 0.42 0.08
            , screwSolid s2 0.24 0.42 0.08
            , screwSolid s3 0.24 0.42 0.08
            , screwSolid s4 0.24 0.42 0.08
            ]
    , datums = [ Plane "s8f56-jumper-plane" 0.24 ]
    , dimensions = [ ( "Fasteners", Documented 4.0 (ServiceManual 4 "Four 0012 354 date jumper screws") ) ]
    , color = 0x00A8B0BC
    , pivotX = 0
    , pivotY = 0
    }


calendarPlatePart : Part
calendarPlatePart =
    let
        ( ux, uy ) =
            ultraXY

        plate =
            Cut
                (Cylinder { x = 0, y = 0, zMin = 0.36, radius = 9.3, height = 0.14, bore = 1.65 })
                [ Cylinder { x = ux, y = uy, zMin = 0.32, radius = 2.6, height = 0.22, bore = 0 }
                , Cylinder { x = -3.8, y = -4.2, zMin = 0.32, radius = 1.9, height = 0.22, bore = 0 }
                , Cylinder { x = 4.6, y = -4.4, zMin = 0.32, radius = 1.5, height = 0.22, bore = 0 }
                ]
    in
    { id = "s8f56-cal-plate"
    , reference = "0195 014"
    , name = "Calendar plate"
    , catalogueStep = 23
    , material = NickelSilver
    , solid = plate
    , datums = [ Plane "s8f56-cal-plate-top" 0.5 ]
    , dimensions = [ ( "Sub-chassis", Documented 1.0 (ServiceManual 4 "0195 014 calendar plate bridging GMT & ultrasonic trains") ) ]
    , color = 0x00C2C7D0
    , pivotX = 0
    , pivotY = 0
    }


hourCorrector2Part : Part
hourCorrector2Part =
    let
        corr2 =
            Transform
                { x = 2.8
                , y = 2.6
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ spokedWheelSolid 22 1.8 1.32 0.72 4 0.54 0.14
                        , Paint 0x009AA4B2 (Cylinder { x = 0, y = 0, zMin = 0.52, radius = 0.72, height = 0.18, bore = 0.35 })
                        ]
                }
    in
    { id = "s8f56-corr-2"
    , reference = "0168 013 / 4247 018"
    , name = "2nd hour corrector wheel & guide bush"
    , catalogueStep = 24
    , material = Brass
    , solid = corr2
    , datums = [ Axis "s8f56-corr2-axis" ( 2.8, 2.6, 0.54 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "GMT Jumping Hour", Documented 1.0 (ServiceManual 4 "0168 013 2nd corrector wheel with 4247 018 guide bush") ) ]
    , color = 0x00DEB958
    , pivotX = 2.8
    , pivotY = 2.6
    }


interDateDrivingPart : Part
interDateDrivingPart =
    let
        interDate =
            Transform
                { x = -3.8
                , y = -0.2
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ spokedWheelSolid 24 2.0 1.5 0.65 4 0.54 0.16
                        , Paint 0x00F2F4F8 (Cylinder { x = 0, y = 0, zMin = 0.52, radius = 0.48, height = 0.2, bore = 0.2 })
                        ]
                }
    in
    { id = "s8f56-inter-date"
    , reference = "0817 118"
    , name = "Intermediate date driving wheel"
    , catalogueStep = 25
    , material = Brass
    , solid = interDate
    , datums = [ Axis "s8f56-inter-date-axis" ( -3.8, -0.2, 0.54 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Perpetual drive", Documented 1.0 (ServiceManual 4 "Meshes 4062 117 ultrasonic rotor pinion to 0802 116 date driving wheel") ) ]
    , color = 0x00E0BA58
    , pivotX = -3.8
    , pivotY = -0.2
    }


hourCorrector1Part : Part
hourCorrector1Part =
    let
        corr1 =
            Transform
                { x = 5.4
                , y = 1.2
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ gearSolid 18 1.5 0.54 0.16
                        , Paint 0x00C8CED8 (Cylinder { x = 0, y = 0, zMin = 0.52, radius = 0.42, height = 0.2, bore = 0.18 })
                        ]
                }
    in
    { id = "s8f56-corr-1"
    , reference = "0168 011"
    , name = "1st hour corrector wheel"
    , catalogueStep = 45
    , material = Brass
    , solid = corr1
    , datums = [ Axis "s8f56-corr1-axis" ( 5.4, 1.2, 0.54 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "GMT Jumping Hour", Documented 1.0 (ServiceManual 4 "1st local-hour corrector wheel driven by setting stem Click 1") ) ]
    , color = 0x00D8B454
    , pivotX = 5.4
    , pivotY = 1.2
    }


ultrasonicRotorPart : Part
ultrasonicRotorPart =
    let
        ( ux, uy ) =
            ultraXY

        -- Stepped beveled ceramic-coated rotor ring per Tech Guide p.20
        frictionRing =
            Paint 0x004A5568
                (Fuse
                    [ Cylinder { x = ux, y = uy, zMin = 0.56, radius = 2.48, height = 0.1, bore = 1.0 }
                    , Cylinder { x = ux, y = uy, zMin = 0.64, radius = 2.15, height = 0.08, bore = 1.0 }
                    ]
                )

        plasticPinion =
            Paint 0x00F2F4F8
                (Transform
                    { x = ux
                    , y = uy
                    , z = 0
                    , rz = 0
                    , solid =
                        Fuse
                            [ gearSolid 10 0.92 0.42 0.3
                            , Cylinder { x = 0, y = 0, zMin = 0.42, radius = 0.56, height = 0.32, bore = 0.26 }
                            ]
                    }
                )
    in
    { id = "s8f56-ultra-rotor"
    , reference = "4062 117"
    , name = "Ultrasonic rotor (piezo drive ring & plastic pinion)"
    , catalogueStep = 27
    , material = Rubber
    , solid = Fuse [ frictionRing, plasticPinion ]
    , datums = [ Axis "s8f56-ultra-axis" ( ux, uy, 0.56 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Drive principle", Documented 1.0 (ServiceManual 20 "Dry ultrasonic friction rotor with fragile plastic pinion — never oil!") ) ]
    , color = 0x004A5568
    , pivotX = ux
    , pivotY = uy
    }


wheel24hPart : Part
wheel24hPart =
    let
        ( gx, gy ) =
            gmtWheelXY

        wheel24 =
            Transform
                { x = gx
                , y = gy
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ spokedWheelSolid 30 2.55 2.0 0.82 5 0.54 0.16
                        , Paint 0x00F0C24B (Cylinder { x = 0, y = 0, zMin = 0.52, radius = 0.62, height = 0.2, bore = 0.25 })
                        ]
                }
    in
    { id = "s8f56-24h-wheel"
    , reference = "1019 114"
    , name = "24-hour wheel (with contact cam)"
    , catalogueStep = 28
    , material = Brass
    , solid = wheel24
    , datums = [ Axis "s8f56-24h-drv-axis" ( gx, gy, 0.54 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Contact", Documented 1.0 (ServiceManual 4 "Engages 4281 119 24-hour contact spring from train side") ) ]
    , color = 0x00D8B454
    , pivotX = gx
    , pivotY = gy
    }


dateDrivingWheelPart : Part
dateDrivingWheelPart =
    let
        ( dx, dy ) =
            dateDrvXY

        dateDrv =
            Transform
                { x = dx
                , y = dy
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ spokedWheelSolid 28 2.45 1.9 0.8 4 0.54 0.16
                        , Paint 0x00F0C24B (Cylinder { x = 0, y = 0, zMin = 0.52, radius = 0.65, height = 0.2, bore = 0.25 })
                        ]
                }
    in
    { id = "s8f56-date-driving"
    , reference = "0802 116"
    , name = "Date driving wheel (with contact cam)"
    , catalogueStep = 29
    , material = Rubber
    , solid = dateDrv
    , datums = [ Axis "s8f56-date-drv-axis" ( dx, dy, 0.54 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Contact", Documented 1.0 (ServiceManual 4 "Engages 4281 115 date-driving contact spring; plastic pinion") ) ]
    , color = 0x00F2F4F8
    , pivotX = dx
    , pivotY = dy
    }


ultrasonicStatorPart : Part
ultrasonicStatorPart =
    let
        ( ux, uy ) =
            ultraXY

        -- Gold-plated brass piezo vibrating comb ring with radial standing-wave teeth
        piezoRing =
            Paint 0x00D8A63A
                (Fuse
                    [ Cylinder { x = ux, y = uy, zMin = 1.68, radius = 2.48, height = 0.18, bore = 1.15 }
                    , Transform
                        { x = ux
                        , y = uy
                        , z = 0
                        , rz = 0
                        , solid =
                            Cut
                                (gearSolid 16 2.38 1.66 0.1)
                                [ Cylinder { x = 0, y = 0, zMin = 1.62, radius = 1.25, height = 0.2, bore = 0 } ]
                        }
                    ]
                )

        -- Curved carrier frame with 2 rounded mounting ears (Tech Guide p.20)
        carrier =
            Paint 0x008A96A8
                (Fuse
                    [ Cylinder { x = ux, y = uy, zMin = 1.84, radius = 2.52, height = 0.12, bore = 1.4 }
                    , Prism
                        { outline = capsuleOutline ( ux - 2.6, uy - 2.1 ) ( ux + 2.4, uy + 2.0 ) 0.85
                        , holes = []
                        , zMin = 1.86
                        , height = 0.1
                        }
                    ]
                )
    in
    { id = "s8f56-ultra-stator"
    , reference = "4234 115 / 0016 705 (×2)"
    , name = "Ultrasonic stator unit (piezo comb & 2 screws)"
    , catalogueStep = 48
    , material = Brass
    , solid =
        Fuse
            [ piezoRing
            , carrier
            , screwSolid ( ux - 2.5, uy - 2.0 ) 1.96 0.44 0.08
            , screwSolid ( ux + 2.3, uy + 1.95 ) 1.96 0.44 0.08
            ]
    , datums = [ Axis "s8f56-ultra-stator-axis" ( ux, uy, 1.68 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Fasteners", Documented 2.0 (ServiceManual 3 "Two 0016 705 ultrasonic motor screws; keep piezo surface DRY & dust-free") ) ]
    , color = 0x00D8A63A
    , pivotX = ux
    , pivotY = uy
    }


centerWheelPart : Part
centerWheelPart =
    let
        wheel =
            Fuse
                [ spokedWheelSolid 44 3.4 2.75 0.95 5 1.72 0.18
                , Paint 0x00D2D7E0 (Cylinder { x = 0, y = 0, zMin = 0.56, radius = 0.58, height = 1.48, bore = 0.28 })
                ]
    in
    { id = "s8f56-center"
    , reference = "0221 122"
    , name = "Center wheel and pinion"
    , catalogueStep = 46
    , material = Brass
    , solid = wheel
    , datums = [ Axis "s8f56-center-axis" ( 0, 0, 0.56 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Discrimination code", Documented 2.0 (ServiceManual 6 "0221 122 center wheel (height code 2)") ) ]
    , color = 0x00E0BA58
    , pivotX = 0
    , pivotY = 0
    }


stemPart : Part
stemPart =
    let
        stemShaft =
            Prism
                { outline = roundedRectOutline 5.3 -0.28 13.7 0.28 0.18
                , holes = []
                , zMin = 1.16
                , height = 0.34
                }

        crownHead =
            Paint 0x00D8DDE5
                (Fuse
                    [ Prism
                        { outline = roundedRectOutline 13.5 -1.65 15.0 1.65 0.45
                        , holes = []
                        , zMin = 0.78
                        , height = 1.24
                        }
                    , Prism
                        { outline = roundedRectOutline 13.1 -0.75 13.6 0.75 0.2
                        , holes = []
                        , zMin = 1.02
                        , height = 0.68
                        }
                    ]
                )
    in
    { id = "s8f56-stem"
    , reference = "0351 196"
    , name = "Setting stem & crown"
    , catalogueStep = 43
    , material = HardenedSteel
    , solid = Fuse [ stemShaft, crownHead ]
    , datums = [ Axis "s8f56-stem-axis" ( 5.4, 0, 1.33 ) ( 1, 0, 0 ) ]
    , dimensions = [ ( "Crown positions", Documented 3.0 (ServiceManual 5 "Run / Click 1 Jumping Hour & Calendar Check / Click 2 Time Set & Hack") ) ]
    , color = 0x00B8C0CC
    , pivotX = 9.4
    , pivotY = 0
    }


clutchWheelPart : Part
clutchWheelPart =
    let
        clutch =
            Fuse
                [ Prism
                    { outline = roundedRectOutline 6.8 -0.88 8.35 0.88 0.22
                    , holes = []
                    , zMin = 1.08
                    , height = 0.5
                    }
                , Prism
                    { outline = roundedRectOutline 7.25 -0.62 7.85 0.62 0.12
                    , holes = []
                    , zMin = 1.04
                    , height = 0.58
                    }
                ]
    in
    { id = "s8f56-clutch-wheel"
    , reference = "0282 117"
    , name = "Clutch wheel"
    , catalogueStep = 44
    , material = HardenedSteel
    , solid = clutch
    , datums = [ Axis "s8f56-clutch-axis" ( 7.55, 0, 1.33 ) ( 1, 0, 0 ) ]
    , dimensions = [ ( "Orientation", Documented 1.0 (ServiceManual 21 "Mount smaller face width toward 0281 115 setting wheel") ) ]
    , color = 0x00A8B0BC
    , pivotX = 7.55
    , pivotY = 0
    }


settingLeverPart : Part
settingLeverPart =
    let
        settingLever =
            Fuse
                [ Prism
                    { outline = capsuleOutline ( 7.1, -0.85 ) ( 10.2, -0.75 ) 0.46
                    , holes = []
                    , zMin = 1.68
                    , height = 0.18
                    }
                , Cylinder { x = 8.9, y = -1.25, zMin = 1.68, radius = 0.62, height = 0.18, bore = 0.24 }
                ]
    in
    { id = "s8f56-setting-lever"
    , reference = "0383 116"
    , name = "Setting lever"
    , catalogueStep = 41
    , material = HardenedSteel
    , solid = settingLever
    , datums = [ Plane "s8f56-keyless-plane" 1.68 ]
    , dimensions = [ ( "Assembly state", Documented 1.0 (ServiceManual 21 "Pull crown to Click 1 before installing/removing keyless") ) ]
    , color = 0x00AEB6C4
    , pivotX = 8.9
    , pivotY = -1.0
    }


yokePart : Part
yokePart =
    let
        yoke =
            Fuse
                [ Prism
                    { outline = capsuleOutline ( 5.8, -2.5 ) ( 8.4, -2.95 ) 0.42
                    , holes = []
                    , zMin = 1.68
                    , height = 0.18
                    }
                , Prism
                    { outline = capsuleOutline ( 5.8, -2.5 ) ( 7.4, -1.2 ) 0.28
                    , holes = []
                    , zMin = 1.68
                    , height = 0.18
                    }
                ]
    in
    { id = "s8f56-yoke"
    , reference = "0384 116"
    , name = "Yoke (with integral return spring)"
    , catalogueStep = 42
    , material = HardenedSteel
    , solid = yoke
    , datums = [ Plane "s8f56-yoke-plane" 1.68 ]
    , dimensions = [ ( "Spring tip", Documented 1.0 (ServiceManual 21 "Seat integral yoke spring fully inside main plate frame") ) ]
    , color = 0x009AA4B2
    , pivotX = 7.0
    , pivotY = -2.2
    }


yokeGuardPart : Part
yokeGuardPart =
    let
        yokeGuard =
            Prism
                { outline = capsuleOutline ( 6.5, -2.8 ) ( 9.8, -1.7 ) 0.85
                , holes = []
                , zMin = 1.88
                , height = 0.11
                }
    in
    { id = "s8f56-yoke-guard"
    , reference = "0388 116"
    , name = "Yoke guard (setting lever jumper)"
    , catalogueStep = 37
    , material = HardenedSteel
    , solid = yokeGuard
    , datums = [ Plane "s8f56-yoke-guard-plane" 1.88 ]
    , dimensions = [ ( "Retention", Documented 1.0 (ServiceManual 21 "Secures setting lever, yoke & hack lever detents") ) ]
    , color = 0x00C6CCD6
    , pivotX = 8.1
    , pivotY = -2.25
    }


minuteWheelPart : Part
minuteWheelPart =
    let
        ( mx, my ) =
            minXY

        minuteWheel =
            Transform
                { x = mx
                , y = my
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ spokedWheelSolid 28 2.2 1.68 0.72 4 1.72 0.18
                        , Paint 0x00D2D7E0 (Cylinder { x = 0, y = 0, zMin = 1.68, radius = 0.45, height = 0.26, bore = 0.2 })
                        ]
                }
    in
    { id = "s8f56-minute-wheel"
    , reference = "0261 048"
    , name = "Minute wheel"
    , catalogueStep = 40
    , material = Brass
    , solid = minuteWheel
    , datums = [ Axis "s8f56-minute-axis" ( mx, my, 1.72 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Teeth", Inferred 28.0 "Couples center wheel to hour wheel & setting wheel" ) ]
    , color = 0x00DFBA58
    , pivotX = mx
    , pivotY = my
    }


settingWheelPart : Part
settingWheelPart =
    let
        settingWheel =
            Transform
                { x = 5.4
                , y = 2.0
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ spokedWheelSolid 20 1.6 1.15 0.56 4 1.74 0.16
                        , Paint 0x00D2D7E0 (Cylinder { x = 0, y = 0, zMin = 1.7, radius = 0.36, height = 0.22, bore = 0.16 })
                        ]
                }
    in
    { id = "s8f56-setting-wheel"
    , reference = "0281 115"
    , name = "Setting wheel"
    , catalogueStep = 36
    , material = Brass
    , solid = settingWheel
    , datums = [ Axis "s8f56-setting-axis" ( 5.4, 2.0, 1.74 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Orientation", Documented 1.0 (ServiceManual 21 "Install top face up meshing 0282 117 clutch & 0261 048 minute wheel") ) ]
    , color = 0x00C49A3E
    , pivotX = 5.4
    , pivotY = 2.0
    }


hackLeverPart : Part
hackLeverPart =
    let
        hackLever =
            Prism
                { outline = capsuleOutline ( 2.2, -2.4 ) ( 5.9, -2.2 ) 0.22
                , holes = []
                , zMin = 1.92
                , height = 0.09
                }
    in
    { id = "s8f56-hack-lever"
    , reference = "0391 115"
    , name = "Train wheel setting (hack) lever"
    , catalogueStep = 38
    , material = HardenedSteel
    , solid = hackLever
    , datums = [ Plane "s8f56-hack-plane" 1.92 ]
    , dimensions = [ ( "Hacking", Documented 1.0 (ServiceManual 21 "Stops train and triggers reset contact at Click 2") ) ]
    , color = 0x009AA4B2
    , pivotX = 4.0
    , pivotY = -2.3
    }


statorPart : Part
statorPart =
    let
        ( rx, ry ) =
            rotorXY

        ( cx, cy ) =
            coilXY

        -- Curved horological C-yoke permalloy stator with rotor bore & saturation notches
        yoke =
            Cut
                (Fuse
                    [ Cylinder { x = rx, y = ry, zMin = 1.7, radius = 2.35, height = 0.24, bore = 0 }
                    , Prism
                        { outline = capsuleOutline ( cx - 3.6, cy ) ( rx - 0.8, ry + 1.2 ) 0.95
                        , holes = []
                        , zMin = 1.7
                        , height = 0.24
                        }
                    , Prism
                        { outline = capsuleOutline ( cx + 3.6, cy ) ( rx + 1.1, ry + 0.9 ) 0.95
                        , holes = []
                        , zMin = 1.7
                        , height = 0.24
                        }
                    ]
                )
                [ Cylinder { x = rx, y = ry, zMin = 1.66, radius = 1.48, height = 0.34, bore = 0 }
                , -- Twin permalloy saturation notches at 45° / 225°
                  Cylinder { x = rx + 1.55, y = ry - 1.55, zMin = 1.66, radius = 0.52, height = 0.34, bore = 0 }
                , Cylinder { x = rx - 1.55, y = ry + 1.55, zMin = 1.66, radius = 0.52, height = 0.34, bore = 0 }
                ]
    in
    { id = "s8f56-stator"
    , reference = "4239 115"
    , name = "Step-motor stator (permalloy yoke)"
    , catalogueStep = 39
    , material = HardenedSteel
    , solid = yoke
    , datums = [ Axis "s8f56-stator-bore" ( rx, ry, 1.7 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Material", Documented 1.0 (ServiceManual 5 "High-permeability permalloy stator — strictly DRY") ) ]
    , color = 0x008A96A8
    , pivotX = rx
    , pivotY = ry
    }


rotorPart : Part
rotorPart =
    let
        ( rx, ry ) =
            rotorXY

        magnet =
            Paint 0x002B303A
                (Cylinder { x = rx, y = ry, zMin = 1.72, radius = 1.12, height = 0.22, bore = 0.38 })

        pinion =
            Paint 0x00D8DDE5
                (Transform
                    { x = rx
                    , y = ry
                    , z = 0
                    , rz = 0
                    , solid =
                        Fuse
                            [ gearSolid 8 0.56 1.7 0.36
                            , Cylinder { x = 0, y = 0, zMin = 1.68, radius = 0.2, height = 0.44, bore = 0 }
                            ]
                    }
                )
    in
    { id = "s8f56-rotor"
    , reference = "4146 116"
    , name = "Step-motor rotor (2-pole magnetic)"
    , catalogueStep = 35
    , material = HardenedSteel
    , solid = Fuse [ magnet, pinion ]
    , datums = [ Axis "s8f56-rotor-axis" ( rx, ry, 1.72 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Step angle", Documented 180.0 (PublishedSpec "180° per 1 Hz stepping pulse") ) ]
    , color = 0x00445060
    , pivotX = rx
    , pivotY = ry
    }


fifthWheelPart : Part
fifthWheelPart =
    let
        ( x, y ) =
            fifthXY

        wheel =
            Transform
                { x = x
                , y = y
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ spokedWheelSolid 30 2.0 1.54 0.65 5 1.76 0.16
                        , Paint 0x00D2D7E0 (Cylinder { x = 0, y = 0, zMin = 1.72, radius = 0.36, height = 0.34, bore = 0 })
                        ]
                }
    in
    { id = "s8f56-fifth"
    , reference = "0701 116"
    , name = "Fifth wheel and pinion"
    , catalogueStep = 34
    , material = Brass
    , solid = wheel
    , datums = [ Axis "s8f56-fifth-axis" ( x, y, 1.76 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Train stage", Documented 1.0 (ServiceManual 5 "First step-down reduction from 4146 116 rotor") ) ]
    , color = 0x00E4C368
    , pivotX = x
    , pivotY = y
    }


thirdWheelPart : Part
thirdWheelPart =
    let
        ( x, y ) =
            thirdXY

        wheel =
            Transform
                { x = x
                , y = y
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ spokedWheelSolid 32 2.2 1.72 0.68 5 1.76 0.18
                        , Paint 0x00D2D7E0 (Cylinder { x = 0, y = 0, zMin = 1.72, radius = 0.38, height = 0.34, bore = 0 })
                        ]
                }
    in
    { id = "s8f56-third"
    , reference = "0231 116"
    , name = "Third wheel and pinion"
    , catalogueStep = 33
    , material = Brass
    , solid = wheel
    , datums = [ Axis "s8f56-third-axis" ( x, y, 1.76 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Train stage", Documented 1.0 (ServiceManual 5 "Couples 0241 167 fourth wheel to 0221 122 center wheel") ) ]
    , color = 0x00DFBA58
    , pivotX = x
    , pivotY = y
    }


fourthWheelPart : Part
fourthWheelPart =
    let
        wheel =
            Fuse
                [ spokedWheelSolid 38 2.65 2.08 0.72 5 1.94 0.16
                , Paint 0x00D8DDE5 (Cylinder { x = 0, y = 0, zMin = 1.88, radius = 0.34, height = 0.24, bore = 0 })
                ]
    in
    { id = "s8f56-fourth"
    , reference = "0241 167"
    , name = "Fourth wheel and pinion (1 Hz center seconds)"
    , catalogueStep = 32
    , material = Brass
    , solid = wheel
    , datums = [ Axis "s8f56-fourth-axis" ( 0, 0, 1.94 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Period", Documented 60.0 (ServiceManual 6 "1 rev/min; leaps in 5 s intervals during calendar check") ) ]
    , color = 0x00E8C86E
    , pivotX = 0
    , pivotY = 0
    }


trainBridgePart : Part
trainBridgePart =
    let
        -- Sculpted curved horological train wheel bridge (0125 254) wrapping pivots cleanly
        body =
            Cut
                (Fuse
                    [ Prism { outline = capsuleOutline ( -2.8, 3.0 ) ( 4.8, 4.8 ) 1.75, holes = [], zMin = 2.2, height = 0.22 }
                    , Prism { outline = capsuleOutline ( -2.2, 2.2 ) ( 0.0, 0.0 ) 1.45, holes = [], zMin = 2.2, height = 0.22 }
                    , Prism { outline = capsuleOutline ( 0.0, 0.0 ) ( 5.6, 0.8 ) 1.25, holes = [], zMin = 2.2, height = 0.22 }
                    , Prism { outline = capsuleOutline ( 4.6, 4.8 ) ( 5.6, 0.8 ) 1.15, holes = [], zMin = 2.2, height = 0.22 }
                    , Cylinder { x = 0, y = 0, zMin = 2.2, radius = 1.65, height = 0.22, bore = 0 }
                    , Cylinder { x = -3.0, y = 4.6, zMin = 2.2, radius = 1.2, height = 0.22, bore = 0 }
                    ]
                )
                [ Cylinder { x = 0, y = 0, zMin = 2.16, radius = 0.72, height = 0.3, bore = 0 } ]
    in
    { id = "s8f56-train-bridge"
    , reference = "0125 254 / 0016 704 (×2)"
    , name = "Train wheel bridge (4J) & 2 screws"
    , catalogueStep = 31
    , material = NickelSilver
    , solid =
        Fuse
            [ body
            , rubyJewel rotorXY 2.24 0.42 0.2
            , rubyJewel fifthXY 2.24 0.42 0.2
            , rubyJewel thirdXY 2.24 0.42 0.2
            , screwSolid ( -3.0, 4.6 ) 2.38 0.46 0.08
            , screwSolid ( 5.6, 0.8 ) 2.38 0.46 0.08
            ]
    , datums = [ Plane "s8f56-train-bridge-top" 2.46 ]
    , dimensions = [ ( "Fasteners", Documented 2.0 (ServiceManual 3 "Two 0016 704 train wheel bridge screws") ) ]
    , color = 0x00C8CDD6
    , pivotX = 1.5
    , pivotY = 3.0
    }


coilBlockPart : Part
coilBlockPart =
    let
        ( cx, cy ) =
            coilXY

        -- Permalloy core bar with rounded screw-hole end ears
        core =
            Paint 0x00929CA8
                (Cut
                    (Fuse
                        [ Prism { outline = capsuleOutline ( cx - 4.3, cy ) ( cx + 4.3, cy ) 0.65, holes = [], zMin = 2.12, height = 0.22 }
                        , Cylinder { x = cx - 4.1, y = cy, zMin = 2.1, radius = 0.92, height = 0.26, bore = 0 }
                        , Cylinder { x = cx + 4.1, y = cy, zMin = 2.1, radius = 0.92, height = 0.26, bore = 0 }
                        ]
                    )
                    [ Cylinder { x = cx - 4.1, y = cy, zMin = 2.04, radius = 0.36, height = 0.36, bore = 0 }
                    , Cylinder { x = cx + 4.1, y = cy, zMin = 2.04, radius = 0.36, height = 0.36, bore = 0 }
                    ]
                )

        -- Molded dark polymer bobbin end-flanges
        flangeL =
            Paint 0x002B303A
                (Prism { outline = roundedRectOutline (cx - 3.35) (cy - 1.25) (cx - 2.95) (cy + 1.25) 0.16, holes = [], zMin = 2.04, height = 0.42 })

        flangeR =
            Paint 0x002B303A
                (Prism { outline = roundedRectOutline (cx + 2.95) (cy - 1.25) (cx + 3.35) (cy + 1.25) 0.16, holes = [], zMin = 2.04, height = 0.42 })

        -- Enamelled copper wire winding drum with stepped rounded profile
        winding =
            Paint 0x00C86E34
                (Fuse
                    [ Prism { outline = roundedRectOutline (cx - 2.98) (cy - 1.12) (cx + 2.98) (cy + 1.12) 0.35, holes = [], zMin = 2.08, height = 0.34 }
                    , Prism { outline = roundedRectOutline (cx - 2.92) (cy - 0.85) (cx + 2.92) (cy + 0.85) 0.25, holes = [], zMin = 2.04, height = 0.42 }
                    ]
                )

        -- Tiny solder lead board tab with two gold output pads
        leadTab =
            Fuse
                [ Paint 0x00165B3E (Prism { outline = roundedRectOutline (cx + 1.5) (cy - 1.65) (cx + 3.4) (cy - 1.05) 0.15, holes = [], zMin = 2.34, height = 0.1 })
                , enigPad ( cx + 2.05, cy - 1.38 ) 0.3 0.08 2.42 0.04
                , enigPad ( cx + 2.85, cy - 1.38 ) 0.3 0.08 2.42 0.04
                ]
    in
    { id = "s8f56-coil"
    , reference = "4002 115"
    , name = "Coil block (3.6–4.0 kΩ stepping coil)"
    , catalogueStep = 13
    , material = Brass
    , solid = Fuse [ core, flangeL, flangeR, winding, leadTab ]
    , datums = [ Plane "s8f56-coil-top" 2.46 ]
    , dimensions = [ ( "Resistance", Documented 3.8 (ServiceManual 22 "3.6 – 4.0 kΩ measured across coil board patterns") ) ]
    , color = 0x00C86E34
    , pivotX = cx
    , pivotY = cy
    }


circuitBlockPart : Part
circuitBlockPart =
    let
        -- Contoured 8F56A PCB silhouette traced from Technical Guide p.8:
        -- curved green FR-4 board wrapping around the central gear train & coil with screw relief notches.
        pcbSubstrate =
            Cut
                (Fuse
                    [ -- Main crescent board body
                      Prism
                        { outline = ringOutline 3.4 11.2 (degrees 55) (degrees 315) 72
                        , holes = []
                        , zMin = 2.54
                        , height = 0.14
                        }
                    , -- Upper-right lobe carrying Y pad & coil output terminal
                      Prism
                        { outline = ringOutline 5.8 11.0 (degrees -25) (degrees 62) 28
                        , holes = []
                        , zMin = 2.54
                        , height = 0.14
                        }
                    , -- Central IC island bridge
                      Prism
                        { outline = capsuleOutline ( -4.2, 5.2 ) ( 3.2, 5.0 ) 2.35
                        , holes = []
                        , zMin = 2.54
                        , height = 0.14
                        }
                    ]
                )
                [ -- Central train & 4th wheel clearance aperture
                  Cylinder { x = 0.6, y = 0.4, zMin = 2.5, radius = 3.6, height = 0.22, bore = 0 }
                , -- Guide pin A & B locating holes + cover screw clearance notches
                  Cylinder { x = 9.0, y = 5.2, zMin = 2.5, radius = 0.72, height = 0.22, bore = 0 }
                , Cylinder { x = -6.0, y = 8.5, zMin = 2.5, radius = 0.72, height = 0.22, bore = 0 }
                , Cylinder { x = -8.0, y = -6.7, zMin = 2.5, radius = 0.72, height = 0.22, bore = 0 }
                , Cylinder { x = 8.0, y = -6.7, zMin = 2.5, radius = 0.72, height = 0.22, bore = 0 }
                ]

        -- Raised copper bus traces under emerald solder mask (z = 2.68..2.705)
        traces =
            [ traceSegment ( -1.8, 5.6 ) ( -7.2, 6.2 ) 0.22 2.68 0.024
            , traceSegment ( -0.4, 6.2 ) ( -2.2, 8.4 ) 0.22 2.68 0.024
            , traceSegment ( 1.6, 5.2 ) ( 6.2, 5.4 ) 0.22 2.68 0.024
            , traceSegment ( -2.2, 4.4 ) ( -6.6, -0.4 ) 0.22 2.68 0.024
            , traceSegment ( -6.6, -0.4 ) ( -8.4, -3.2 ) 0.22 2.68 0.024
            , traceSegment ( -5.2, -3.4 ) ( -3.0, -9.0 ) 0.22 2.68 0.024
            , traceSegment ( 1.4, 6.4 ) ( 3.2, 7.2 ) 0.2 2.68 0.024
            , traceSegment ( -2.4, 3.8 ) ( -4.8, -2.6 ) 0.18 2.68 0.024
            , traceSegment ( 2.2, 4.2 ) ( 7.8, 1.8 ) 0.18 2.68 0.024
            , traceSegment ( 7.8, 1.8 ) ( 6.2, -3.8 ) 0.18 2.68 0.024
            ]

        -- Matte-black chamfered CMOS IC chip with fine silver gull-wing pins & pin-1 dot (z = 2.68..2.80)
        icPackage =
            Fuse
                [ Paint 0x001A1E26
                    (Prism
                        { outline = roundedRectOutline -2.2 3.8 2.0 6.8 0.35
                        , holes = []
                        , zMin = 2.68
                        , height = 0.12
                        }
                    )
                , Paint 0x00D8DDE5 (Cylinder { x = -1.55, y = 6.2, zMin = 2.79, radius = 0.22, height = 0.02, bore = 0 })
                , -- Silver leadframe pads along top & bottom of IC
                  Paint 0x00D8DDE5 (Prism { outline = roundedRectOutline -1.8 6.75 -1.45 7.1 0.06, holes = [], zMin = 2.68, height = 0.04 })
                , Paint 0x00D8DDE5 (Prism { outline = roundedRectOutline -1.0 6.75 -0.65 7.1 0.06, holes = [], zMin = 2.68, height = 0.04 })
                , Paint 0x00D8DDE5 (Prism { outline = roundedRectOutline -0.2 6.75 0.15 7.1 0.06, holes = [], zMin = 2.68, height = 0.04 })
                , Paint 0x00D8DDE5 (Prism { outline = roundedRectOutline 0.6 6.75 0.95 7.1 0.06, holes = [], zMin = 2.68, height = 0.04 })
                , Paint 0x00D8DDE5 (Prism { outline = roundedRectOutline 1.35 6.75 1.7 7.1 0.06, holes = [], zMin = 2.68, height = 0.04 })
                , Paint 0x00D8DDE5 (Prism { outline = roundedRectOutline -1.8 3.5 -1.45 3.85 0.06, holes = [], zMin = 2.68, height = 0.04 })
                , Paint 0x00D8DDE5 (Prism { outline = roundedRectOutline -1.0 3.5 -0.65 3.85 0.06, holes = [], zMin = 2.68, height = 0.04 })
                , Paint 0x00D8DDE5 (Prism { outline = roundedRectOutline -0.2 3.5 0.15 3.85 0.06, holes = [], zMin = 2.68, height = 0.04 })
                , Paint 0x00D8DDE5 (Prism { outline = roundedRectOutline 0.6 3.5 0.95 3.85 0.06, holes = [], zMin = 2.68, height = 0.04 })
                , Paint 0x00D8DDE5 (Prism { outline = roundedRectOutline 1.35 3.5 1.7 3.85 0.06, holes = [], zMin = 2.68, height = 0.04 })
                ]

        -- Tubular metallic 196,608 Hz tuning-fork quartz crystal can + twin silver lead legs
        crystal196k =
            Transform
                { x = -5.4
                , y = -5.4
                , z = 0
                , rz = degrees 32
                , solid =
                    Fuse
                        [ Paint 0x00D8DDE5
                            (Prism
                                { outline = capsuleOutline ( -1.85, 0.0 ) ( 1.85, 0.0 ) 0.82
                                , holes = []
                                , zMin = 2.68
                                , height = 0.12
                                }
                            )
                        , Paint 0x009AA4B2
                            (Prism
                                { outline = roundedRectOutline -2.2 -0.52 -1.75 0.52 0.12
                                , holes = []
                                , zMin = 2.68
                                , height = 0.1
                                }
                            )
                        , Paint 0x00D8DDE5 (Prism { outline = capsuleOutline ( -2.1, 0.28 ) ( -2.95, 0.35 ) 0.1, holes = [], zMin = 2.68, height = 0.05 })
                        , Paint 0x00D8DDE5 (Prism { outline = capsuleOutline ( -2.1, -0.28 ) ( -2.95, -0.35 ) 0.1, holes = [], zMin = 2.68, height = 0.05 })
                        ]
                }

        -- SMD ceramic decoupling capacitors
        caps =
            [ smdCapacitor ( -5.2, 2.8 ) (degrees 15) 2.68 0.1
            , smdCapacitor ( 4.4, 3.6 ) (degrees -35) 2.68 0.1
            , smdCapacitor ( 0.6, -7.8 ) (degrees 8) 2.68 0.1
            ]

        -- Five drilled ENIG gold ring programming pads (AC, Ø, Y, M, D) + coil & battery pads
        pads =
            [ enigPad ( -3.0, -9.0 ) 0.72 0.26 2.68 0.045
            , enigPad ( -7.2, 6.2 ) 0.64 0.22 2.68 0.045
            , enigPad ( 6.2, 5.4 ) 0.64 0.22 2.68 0.045
            , enigPad ( -2.2, 8.4 ) 0.64 0.22 2.68 0.045
            , enigPad ( -8.4, -3.2 ) 0.64 0.22 2.68 0.045
            , enigPad ( 3.2, 7.2 ) 0.52 0.18 2.68 0.045
            , enigPad ( 4.3, 6.8 ) 0.52 0.18 2.68 0.045
            , enigPad ( 6.2, -3.8 ) 0.62 0.22 2.68 0.045
            , enigPad ( 8.4, -0.2 ) 0.56 0.2 2.68 0.045
            ]
    in
    { id = "s8f56-circuit"
    , reference = "4003 091 / 4281 115 / 4281 119 / 4270 415 / 4216 116"
    , name = "Circuit block (196,608 Hz HAQ), contact springs & battery (–) lead"
    , catalogueStep = 8
    , material = Rubber
    , solid = Fuse ([ pcbSubstrate, icPackage, crystal196k ] ++ traces ++ caps ++ pads)
    , datums = [ Plane "s8f56-circuit-top" 2.8 ]
    , dimensions =
        [ ( "Oscillator", Documented 196608.0 (ServiceManual 1 "196,608 Hz high-frequency quartz (±20 s/year)") )
        , ( "Circuit current", Documented 0.9 (ServiceManual 22 "< 0.9 µA circuit alone; < 1.3 µA whole movement at 3.0 V") )
        ]
    , color = 0x00165B3E
    , pivotX = 0
    , pivotY = 0
    }


circuitCoverPart : Part
circuitCoverPart =
    let
        cover =
            Cut
                (Cylinder { x = 0, y = 0, zMin = 2.88, radius = 11.85, height = 0.15, bore = 3.2 })
                [ -- Five programming pad access windows (AC, Ø, Y, M, D)
                  Cylinder { x = -3.0, y = -9.0, zMin = 2.84, radius = 1.1, height = 0.26, bore = 0 }
                , Cylinder { x = -7.2, y = 6.2, zMin = 2.84, radius = 1.0, height = 0.26, bore = 0 }
                , Cylinder { x = 6.2, y = 5.4, zMin = 2.84, radius = 1.0, height = 0.26, bore = 0 }
                , Cylinder { x = -2.2, y = 8.4, zMin = 2.84, radius = 1.0, height = 0.26, bore = 0 }
                , Cylinder { x = -8.4, y = -3.2, zMin = 2.84, radius = 1.0, height = 0.26, bore = 0 }
                , -- Weight-relief & IC/crystal inspection cutouts matching 4461 026 cover
                  Cylinder { x = 0.0, y = 5.3, zMin = 2.84, radius = 2.25, height = 0.26, bore = 0 }
                , Cylinder { x = -5.4, y = -5.4, zMin = 2.84, radius = 2.0, height = 0.26, bore = 0 }
                , Cylinder { x = 6.8, y = -1.2, zMin = 2.84, radius = 2.3, height = 0.26, bore = 0 }
                ]

        -- Four integral perimeter battery-retention hooking clips (Tech Guide p.12)
        hookAt deg =
            Prism
                { outline = ringOutline 11.4 12.25 (degrees (deg - 7)) (degrees (deg + 7)) 8
                , holes = []
                , zMin = 2.88
                , height = 0.19
                }

        s1 =
            ( 9.0, 5.2 )

        s2 =
            ( -6.0, 8.5 )

        s3 =
            ( -8.0, -6.7 )

        s4 =
            ( 8.0, -6.7 )
    in
    { id = "s8f56-circuit-cover"
    , reference = "4461 026 / 0016 704 (×4)"
    , name = "Circuit block cover (code 2) & 4 screws"
    , catalogueStep = 7
    , material = NickelSilver
    , solid =
        Fuse
            [ cover
            , hookAt 55
            , hookAt 145
            , hookAt 235
            , hookAt 325
            , screwSolid s1 2.98 0.46 0.08
            , screwSolid s2 2.98 0.46 0.08
            , screwSolid s3 2.98 0.46 0.08
            , screwSolid s4 2.98 0.46 0.08
            ]
    , datums = [ Plane "s8f56-cover-top" 3.07 ]
    , dimensions = [ ( "Battery hooks", Documented 4.0 (ServiceManual 12 "4 integral hooking clips retain BR2412 / CR2412 lithium cell") ) ]
    , color = 0x00CFD4DC
    , pivotX = 0
    , pivotY = 0
    }


batteryPart : Part
batteryPart =
    let
        insulator =
            Paint 0x00F4F6F9
                (Cylinder { x = 0, y = 0, zMin = 3.16, radius = 12.15, height = 0.08, bore = 0 })

        -- Chamfered brushed-nickel BR2412 coin cell with rolled crimp shoulder
        cell =
            Fuse
                [ Cylinder { x = 0, y = 0, zMin = 3.24, radius = 11.95, height = 0.96, bore = 0 }
                , Cylinder { x = 0, y = 0, zMin = 4.18, radius = 11.45, height = 0.16, bore = 0 }
                ]

        -- Crown-direction arrow indicator pointing to 3 o'clock stem (Tech Guide p.3)
        crownArrow =
            Paint 0x00E04F44
                (Fuse
                    [ Prism { outline = capsuleOutline ( 5.2, 0.0 ) ( 9.6, 0.0 ) 0.34, holes = [], zMin = 4.32, height = 0.04 }
                    , Prism { outline = [ ( 9.1, -0.85 ), ( 10.6, 0.0 ), ( 9.1, 0.85 ) ], holes = [], zMin = 4.32, height = 0.04 }
                    ]
                )
    in
    { id = "s8f56-battery"
    , reference = "BR2412 / CR2412 + White Insulator (A)"
    , name = "3.0 V Lithium Battery (BR2412 / CR2412) & white insulator"
    , catalogueStep = 4
    , material = HardenedSteel
    , solid = Fuse [ insulator, cell, crownArrow ]
    , datums = [ Axis "s8f56-battery-axis" ( 0, 0, 3.24 ) ( 0, 0, 1 ) ]
    , dimensions =
        [ ( "Cell size", Documented 24.5 (ServiceManual 1 "Ø24.5 × 1.2 mm 3.0 V lithium cell (approx. 10-year life)") )
        , ( "Insulator", Documented 1.0 (ServiceManual 3 "Discard legacy red insulator; use white insulator with crown-arrow seal") )
        ]
    , color = 0x00DCE1E8
    , pivotX = 0
    , pivotY = 0
    }


allParts : List Part
allParts =
    [ platePart
    , dialFeetPart
    , dialHoldingRingPart
    , dateGuardPart
    , gmtClutchPart
    , dialWasherPart
    , dateDialPart
    , hourWheelPart
    , inter24hWheelPart
    , hourCorrector3Part
    , dateJumperPart
    , calendarPlatePart
    , hourCorrector2Part
    , interDateDrivingPart
    , hourCorrector1Part
    , ultrasonicRotorPart
    , wheel24hPart
    , dateDrivingWheelPart
    , ultrasonicStatorPart
    , centerWheelPart
    , stemPart
    , clutchWheelPart
    , settingLeverPart
    , yokePart
    , yokeGuardPart
    , minuteWheelPart
    , settingWheelPart
    , hackLeverPart
    , statorPart
    , rotorPart
    , fifthWheelPart
    , thirdWheelPart
    , fourthWheelPart
    , trainBridgePart
    , coilBlockPart
    , circuitBlockPart
    , circuitCoverPart
    , batteryPart
    ]


rules : List MatingRule
rules =
    [ { partA = "s8f56-battery", partB = "s8f56-circuit-cover", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "BR2412 / CR2412 lithium cell clears 4461 026 circuit block cover screws" }
    , { partA = "s8f56-circuit-cover", partB = "s8f56-circuit", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "4461 026 shield cover clears 4003 091 PCB IC & 196 kHz crystal" }
    , { partA = "s8f56-circuit", partB = "s8f56-train-bridge", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "4003 091 circuit block clears 0125 254 train wheel bridge" }
    , { partA = "s8f56-circuit", partB = "s8f56-coil", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "4003 091 circuit block clears 4002 115 stepping coil top" }
    , { partA = "s8f56-train-bridge", partB = "s8f56-fourth", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "0125 254 train wheel bridge clears 0241 167 fourth wheel rim" }
    , { partA = "s8f56-date-guard", partB = "s8f56-date-dial", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "0808 127 bayonet date dial guard clears 0878 356 date dial" }
    ]


assembly : Cad.Assembly
assembly =
    { name = "Seiko 8F56A · 196 kHz Perpetual Calendar GMT"
    , maxHeightMm = 4.8
    , parts = allParts
    , rules = rules
    , stackChecks =
        [ { id = "s8f56-total-height", name = "Full stack including BR2412 battery ≤ 4.80 mm", actualMm = 4.71, minMm = 2.5, maxMm = 4.8, provenance = "Documented", note = "Dial feet (-0.35 mm) to BR2412 battery top (+4.36 mm)" }
        , { id = "s8f56-rotor-airgap", name = "Step-motor rotor to 4239 115 stator radial gap", actualMm = 0.36, minMm = 0.1, maxMm = 0.6, provenance = "Inferred", note = "4146 116 magnetic rotor centered inside permalloy stator bore" }
        ]
    , measuredChecks =
        [ { id = "s8f56-height-budget", name = "Casing height ≤ 4.80 mm", measure = CasingHeight, minMm = 1.0, maxMm = 4.8, provenance = "Documented", note = "Seiko 8F56A official thickness including 3.0 V lithium cell" } ]
    , dynamicPoses = []
    , drivePoses = []
    , behaviorChecks = []
    , oscillatorSustained = True
    , steadyAmplitudeDeg = 180.0
    }



-- =============================================================================
-- OFFICIAL SEIKO 8F56A PARTS CATALOGUE (4F56A / 8F56A / 8F58A TECHNICAL GUIDE)
-- =============================================================================


catalogue : List Catalogue.Entry
catalogue =
    [ Catalogue.Entry 1 830 503 "pointers" "" "24-hour GMT, hour, minute & 1 Hz second hands"
    , Catalogue.Entry 2 830 555 "dial" "" "GMT dial (3 o'clock calendar window)"
    , Catalogue.Entry 3 830 610 "dial" "0884 166" "Holding ring for dial"
    , Catalogue.Entry 4 833 500 "power" "BR2412 / CR2412" "3.0 V lithium battery & white insulator (A)"
    , Catalogue.Entry 7 833 560 "electronics" "4461 026 / 0016 704" "Circuit block cover (code 2) & 4 screws"
    , Catalogue.Entry 8 833 620 "electronics" "4003 091 / 4281 115 / 119" "196 kHz circuit block, contact springs & (–) lead"
    , Catalogue.Entry 13 184 960 "motor" "4002 115" "Coil block (3.6–4.0 kΩ stepping coil)"
    , Catalogue.Entry 14 830 675 "calendar" "0808 127" "Date dial guard (screwless bayonet)"
    , Catalogue.Entry 15 830 720 "gmt" "0273 113" "24-hour clutch wheel"
    , Catalogue.Entry 16 830 742 "gmt" "0491 016" "Dial washer"
    , Catalogue.Entry 17 830 765 "calendar" "0878 356" "Date dial (1–31 perpetual calendar)"
    , Catalogue.Entry 18 121 900 "gmt" "0273 114" "Hour wheel (with dedicated lubricating hole)"
    , Catalogue.Entry 19 121 960 "gmt" "0817 117" "Intermediate 24-hour wheel"
    , Catalogue.Entry 20 121 990 "gmt" "0168 014" "3rd hour corrector wheel"
    , Catalogue.Entry 22 121 1020 "calendar" "0810 116 / 0012 354" "Date jumper & 4 screws"
    , Catalogue.Entry 23 121 1080 "calendar" "0195 014" "Calendar plate"
    , Catalogue.Entry 24 121 1140 "gmt" "0168 013 / 4247 018" "2nd hour corrector wheel & guide bush"
    , Catalogue.Entry 25 121 1170 "calendar" "0817 118" "Intermediate date driving wheel"
    , Catalogue.Entry 27 184 1020 "ultrasonic" "4062 117" "Ultrasonic rotor (piezo ring & plastic pinion)"
    , Catalogue.Entry 28 121 1200 "gmt" "1019 114" "24-hour wheel (with contact cam)"
    , Catalogue.Entry 29 121 1230 "calendar" "0802 116" "Date driving wheel (with contact cam)"
    , Catalogue.Entry 31 831 780 "train" "0125 254 / 0016 704" "Train wheel bridge (4J) & 2 screws"
    , Catalogue.Entry 32 833 840 "train" "0241 167" "Fourth wheel and pinion (center seconds)"
    , Catalogue.Entry 33 833 900 "train" "0231 116" "Third wheel and pinion"
    , Catalogue.Entry 34 833 960 "train" "0701 116" "Fifth wheel and pinion"
    , Catalogue.Entry 35 184 1100 "motor" "4146 116" "Step-motor rotor (2-pole magnetic)"
    , Catalogue.Entry 36 834 860 "stem" "0281 115" "Setting wheel"
    , Catalogue.Entry 37 834 890 "stem" "0388 116" "Yoke guard (setting lever jumper)"
    , Catalogue.Entry 38 834 920 "stem" "0391 115" "Train wheel setting (hack) lever"
    , Catalogue.Entry 39 184 1160 "motor" "4239 115" "Step-motor stator (permalloy yoke)"
    , Catalogue.Entry 40 834 945 "stem" "0261 048" "Minute wheel"
    , Catalogue.Entry 41 834 970 "stem" "0383 116" "Setting lever"
    , Catalogue.Entry 42 834 995 "stem" "0384 116" "Yoke (with integral return spring)"
    , Catalogue.Entry 43 840 1200 "stem" "0351 196" "Setting stem & crown"
    , Catalogue.Entry 44 840 1230 "stem" "0282 117" "Clutch wheel"
    , Catalogue.Entry 45 121 1110 "gmt" "0168 011" "1st hour corrector wheel"
    , Catalogue.Entry 46 833 1040 "train" "0221 122" "Center wheel and pinion (height code 2)"
    , Catalogue.Entry 48 184 1220 "ultrasonic" "4234 115 / 0016 705" "Ultrasonic stator unit (piezo comb) & 2 screws"
    ]


pigment : Int -> Int
pigment n =
    if List.member n [ 1, 3, 7, 14, 22, 23, 31, 37, 38, 41, 42 ] then
        0x00797D84

    else if List.member n [ 8 ] then
        0x001D6B4A

    else if List.member n [ 4 ] then
        0x0056C1B4

    else if List.member n [ 13 ] then
        0x00C86E34

    else if List.member n [ 27, 48 ] then
        0x00C788CE

    else if List.member n [ 35, 39 ] then
        0x00529EE3

    else if List.member n [ 15, 16, 18, 19, 20, 24, 28, 32, 33, 34, 36, 40, 45, 46 ] then
        0x00E6BB4F

    else if List.member n [ 17, 25, 29 ] then
        0x0097BD54

    else
        0x00CACACB


layers : List ( Int, Float, List Node )
layers =
    let
        step n =
            E.object [ ( "cadStep", E.int n ) ]

        contents n =
            case n of
                1 ->
                    Dial.hands

                2 ->
                    step 2 :: Dial.faceFor "seiko-8f56a"

                _ ->
                    [ step n ]

        zFor n =
            case n of
                0 ->
                    -1.2

                1 ->
                    -6.0

                2 ->
                    -5.5

                3 ->
                    -5.0

                14 ->
                    -4.4

                16 ->
                    -4.1

                15 ->
                    -3.85

                17 ->
                    -3.4

                18 ->
                    -2.95

                19 ->
                    -2.65

                20 ->
                    -2.45

                22 ->
                    -2.1

                23 ->
                    -1.75

                24 ->
                    -1.45

                25 ->
                    -1.35

                45 ->
                    -1.25

                27 ->
                    -0.95

                28 ->
                    -0.65

                29 ->
                    -0.5

                4 ->
                    4.2

                7 ->
                    3.4

                8 ->
                    2.6

                13 ->
                    1.9

                31 ->
                    1.4

                32 ->
                    0.95

                33 ->
                    0.8

                34 ->
                    0.68

                35 ->
                    0.56

                39 ->
                    0.44

                38 ->
                    0.34

                37 ->
                    0.28

                36 ->
                    0.22

                40 ->
                    0.18

                41 ->
                    0.14

                42 ->
                    0.1

                43 ->
                    0.06

                44 ->
                    0.04

                46 ->
                    0.02

                48 ->
                    0.2

                _ ->
                    0
    in
    ( 0, zFor 0, [ step 0 ] )
        :: List.map (\e -> ( e.number, zFor e.number, contents e.number )) catalogue



-- =============================================================================
-- LUBRICATION & STRICT DRY-ZONE MAP (OFFICIAL SEIKO MOEBIUS A / V / F SPEC)
-- =============================================================================


lubricationPoints : List Spot
lubricationPoints =
    -- STRICT DRY ZONES (Ultrasonic piezo motor, coil, 196 kHz PCB, contact springs, stator, battery)
    [ Spot "8f56-dry-ultra-stator" "Ultrasonic Stator Unit (4234 115)" Dry TrainSide 48 (Point3D -5.4 3.8 1.98) "NONE — strictly dry" "MUST REMAIN ABSOLUTELY DRY & DUST-FREE. Never submerge in ultrasonic cleaner, never touch the driving face with tweezers or oil — any residue kills calendar torque."
    , Spot "8f56-dry-ultra-rotor" "Ultrasonic Rotor (4062 117)" Dry DialSide 27 (Point3D -5.4 3.8 0.56) "NONE — strictly dry" "MUST REMAIN DRY. Grip only on the beveled outer rim per Tech Guide p.20; keep friction ring spotless and protect the fragile plastic pinion."
    , Spot "8f56-dry-coil" "Step-Motor Coil Block (4002 115)" Dry TrainSide 13 (Point3D 1.2 8.2 2.46) "NONE — strictly dry" "MUST REMAIN DRY. Never clean with solvent or ultrasonic bath; probe only the solder board patterns when verifying 3.6–4.0 kΩ resistance."
    , Spot "8f56-dry-pcb" "196,608 Hz Circuit Block (4003 091)" Dry TrainSide 8 (Point3D 0.0 5.2 2.8) "NONE — ESD & dry" "MUST REMAIN DRY & ESD-SAFE. Keep programming pads (AC, Ø, Y, M, D) spotless; cover PCB with black cloth when measuring < 0.9 µA circuit current."
    , Spot "8f56-dry-contacts" "Calendar & 24H Contact Springs (4281 115 / 119)" Dry TrainSide 8 (Point3D -3.2 -2.0 2.54) "NONE — dry & unbent" "MUST REMAIN DRY & UNBENT. Seiko recommends installing brand-new 4281 115 & 4281 119 contact springs during overhaul to prevent intermittent calendar readout."
    , Spot "8f56-dry-stator" "Step-Motor Stator Bore (4239 115)" Dry TrainSide 39 (Point3D 4.6 4.8 1.94) "NONE — strictly dry" "MUST REMAIN DRY. Clean with Rodico only to remove any ferrous specks that could stall the 4146 116 rotor."
    , Spot "8f56-dry-battery" "BR2412 / CR2412 Lithium Cell & Insulator" Dry TrainSide 4 (Point3D 0.0 0.0 4.36) "NONE — clean dry contacts" "MUST REMAIN DRY. Discard any legacy red insulator (A); align crown-direction arrow on new white insulator toward the 3 o'clock stem."

    -- MOEBIUS A (9010) — Ultra-light synthetic oil on quartz step-motor & train bearings
    , Spot "8f56-rotor-lower" "Step-Motor Rotor Lower Pivot (4146 116)" Light9010 TrainSide 35 (Point3D 4.6 4.8 1.72) "Micro-dot (Moebius A)" "Micro-dot of Moebius A (9010). Quartz stepping torque is microscopic — over-oiling causes 2-second/5-second pulse failure or > 1.3 µA current drain."
    , Spot "8f56-rotor-upper" "Step-Motor Rotor Upper Jewel (0125 254)" Light9010 TrainSide 31 (Point3D 4.6 4.8 2.44) "Micro-dot (Moebius A)" "Micro-dot of Moebius A (9010) applied through bridge jewel after seating 0125 254."
    , Spot "8f56-fifth-jewel" "Fifth Wheel Upper & Lower Pivots (0701 116)" Light9010 TrainSide 34 (Point3D 2.2 3.2 2.44) "Micro-dot (Moebius A)" "Tiny Moebius A (9010) dot; verify completely free spin before installing bridge."
    , Spot "8f56-fourth-jewel" "Fourth Wheel Upper & Lower Pivots (0241 167)" Light9010 TrainSide 32 (Point3D 0.0 0.0 2.44) "Micro-dot (Moebius A)" "Micro-dot of Moebius A (9010); keep the long center seconds pivot and dial-side tip oil-free."
    , Spot "8f56-third-jewel" "Third Wheel Upper & Lower Pivots (0231 116)" Light9010 TrainSide 33 (Point3D -2.2 2.2 2.44) "Micro-dot (Moebius A)" "Micro-dot of Moebius A (9010) at upper and lower jewels."
    , Spot "8f56-center-pivot" "Center Wheel Lower & Upper Bearings (0221 122)" Light9010 TrainSide 46 (Point3D 0.0 0.0 1.92) "Light film (Moebius A)" "Light film of Moebius A (9010) on center pipe bearing; avoid migrating onto dial-side hand friction fit."

    -- MOEBIUS V (HP1300) — Medium synthetic oil for GMT / calendar / minute wheels
    , Spot "8f56-minute-wheel" "Minute & Setting Wheel Posts (0261 048 / 0281 115)" MediumHP1300 TrainSide 41 (Point3D 4.8 -1.6 1.92) "Normal dot (Moebius V)" "Normal dot of Moebius V (HP-1300) on main plate studs before seating wheels."
    , Spot "8f56-gmt-inter-posts" "24-Hour & Hour Corrector Posts (0817 117 / 0168 011-014)" MediumHP1300 DialSide 24 (Point3D 2.8 2.6 0.64) "Light dot (Moebius V)" "Light dot of Moebius V (HP-1300) on corrector studs and 4247 018 bush; keep plastic 0802 116 pinion dry."
    , Spot "8f56-date-jumper-tip" "Date Jumper Tip (0810 116)" MediumHP1300 DialSide 22 (Point3D 0.0 7.8 0.28) "Trace (Moebius V)" "Trace of Moebius V (HP-1300) on the jumper indexing beak so the ultrasonic motor advances the 0878 356 date dial effortlessly."

    -- MOEBIUS F (9504) — Synthetic grease for hour wheel lube hole & keyless works
    , Spot "8f56-hour-lube-hole" "Hour Wheel Dedicated Lubricating Hole (0273 114)" Grease9504 DialSide 18 (Point3D 0.8 0.0 0.16) "Small dab in side hole (Moebius F)" "Per Seiko Technical Guide p.19: apply a small dab of Moebius F (9504) ONLY into the dedicated side lubricating hole — do NOT spill oil over the gear teeth or inside the bore!"
    , Spot "8f56-keyless-levers" "Setting Lever (0383 116) & Yoke (0384 116)" Grease9504 TrainSide 41 (Point3D 8.2 -1.6 1.86) "Micro-dot (Moebius F)" "Micro-dot of Moebius F (9504) on setting lever click indents and yoke sliding surfaces."
    , Spot "8f56-stem-clutch" "Setting Stem (0351 196) & Clutch Wheel (0282 117)" Grease9504 TrainSide 43 (Point3D 8.4 0.0 1.33) "Thin coat (Moebius F)" "Thin coat of Moebius F (9504) on stem pilot, clutch groove, and square; mount clutch with smaller face width toward setting wheel (p.21)."
    ]



-- =============================================================================
-- DISASSEMBLY GUIDE (19 STEPS · 6 PHASES · OFFICIAL SEIKO 8F56A TEARDOWN)
-- =============================================================================


disassemblyPhases : List Disassembly.Phase
disassemblyPhases =
    [ Disassembly.Phase 1 "1 · Power Isolation, Hands & Dial" "Back → Dial"
    , Disassembly.Phase 2 "2 · Electronics, Contact Springs & Coil" "Train side"
    , Disassembly.Phase 3 "3 · Perpetual Calendar & GMT Dial Side" "Dial side"
    , Disassembly.Phase 4 "4 · Step-Motor Train & Bridge" "Train side"
    , Disassembly.Phase 5 "5 · Keyless Works & Center Wheel" "Train side"
    , Disassembly.Phase 6 "6 · Ultrasonic Stator & Main Plate" "Train side"
    ]


disassemblySteps : List Disassembly.Step
disassemblySteps =
    [ -- PHASE 1
      { id = 1
      , phaseIndex = 1
      , title = "Crown Click 1 & Remove BR2412 / CR2412 Battery"
      , side = TrainSide
      , activeCadSteps = [ 4 ]
      , partCodes = "BR2412 / CR2412 · White Insulator (A) · Tool S-912"
      , instructions = "Pull the crown to the 1st click BEFORE disassembling (Tech Guide p.3). Insert S-912 or plastic tweezers shallowly at Insertion Points 1 & 2 between battery and 4461 026 cover to lift the 3.0 V lithium cell cleanly."
      , cautionNote = Just "CRITICAL FIRST STEP: Never insert tweezers deep into the gap or you will sever the 4002 115 copper coil directly underneath! Discard any legacy red battery insulator."
      , beacons =
            [ Beacon "8f56-b-cell" "BR2412 / CR2412 3V Cell" EsdHazard TrainSide 4 (Point3D 0.0 0.0 4.36) "Pull crown to Click 1 and remove battery FIRST to cut 3.0 V power before touching PCB or coil."
            , Beacon "8f56-b-coil-under" "Coil Clearance Under Battery" DelicatePart TrainSide 4 (Point3D 1.2 8.2 2.96) "Keep tweezers shallow at Points 1 & 2 — 4002 115 coil sits right underneath."
            ]
      , action = DisconnectCell
      }
    , { id = 2
      , phaseIndex = 1
      , title = "Lift 24-Hour GMT, Hour, Minute & Second Hands"
      , side = DialSide
      , activeCadSteps = [ 1 ]
      , partCodes = "1 · 24H GMT, Hour, Minute & Second Hands"
      , instructions = "Seat movement in exclusive holder S-680 Portion A (or flat plate — do not crush circuit-cover hooking clips). Align all four hands at 12:00 over a dial protector and lift straight up."
      , cautionNote = Just "Support the tall 4-hand central stack evenly so the fine 0241 167 seconds pivot is never bent."
      , beacons =
            [ Beacon "8f56-b-hands" "4-Hand Center Stack" DelicatePart DialSide 1 (Point3D 0.0 0.0 -0.4) "Protect 0241 167 seconds & 0273 113 24-hour pipes." ]
      , action = NoAction
      }
    , { id = 3
      , phaseIndex = 1
      , title = "Remove GMT Dial & Holding Ring (0884 166)"
      , side = DialSide
      , activeCadSteps = [ 2, 3 ]
      , partCodes = "2 · Dial · 3 · Holding Ring 0884 166"
      , instructions = "Lift the GMT dial evenly to clear the dial feet, then lift off the 0884 166 perimeter holding ring."
      , cautionNote = Nothing
      , beacons =
            [ Beacon "8f56-b-dial" "GMT Dial & Holding Ring" DelicatePart DialSide 2 (Point3D -11.0 4.4 -0.26) "Lift evenly off dial feet without flexing." ]
      , action = NoAction
      }

    -- PHASE 2
    , { id = 4
      , phaseIndex = 2
      , title = "Remove Circuit Block Cover (4461 026) & 4 Screws"
      , side = TrainSide
      , activeCadSteps = [ 7 ]
      , partCodes = "6 · 0016 704 (×4) · 7 · Circuit Block Cover 4461 026"
      , instructions = "Unscrew all four 0016 704 circuit block cover screws with an antimagnetic 0.80 mm driver and lift 4461 026 straight up."
      , cautionNote = Just "Do NOT deform the integral battery-check terminal finger, and NEVER pull or push the crown while the circuit cover is removed (p.21)."
      , beacons =
            [ Beacon "8f56-b-cover" "4× 0016 704 Screws & Check Terminal" DelicatePart TrainSide 7 (Point3D 9.0 5.2 3.06) "Avoid bending the battery-check terminal or 4 battery hooks." ]
      , action = NoAction
      }
    , { id = 5
      , phaseIndex = 2
      , title = "Lift 196,608 Hz Circuit Block (4003 091) & Contact Springs"
      , side = TrainSide
      , activeCadSteps = [ 8 ]
      , partCodes = "8 · 4003 091 · 9 · 4281 115 · 10 · 4281 119 · 11 · 4270 415 · 12 · 4216 116"
      , instructions = "Pry gently only at the two marked PCB slots (p.17) with ESD-safe tweezers to clear guide pins A & B. Immediately lift out 4281 115 date-driving and 4281 119 24-hour contact springs, 4270 415 (–) lead, and 4216 116 insulator B."
      , cautionNote = Just "ESD SENSITIVE & DRY ONLY: Never remove 24H/date driving wheels from the dial side before removing these tiny contact springs or they will drop out (p.4)."
      , beacons =
            [ Beacon "8f56-b-pcb" "4003 091 196 kHz PCB & Springs" EsdHazard TrainSide 8 (Point3D 0.0 5.2 2.8) "ESD-safe plastic tweezers ONLY; store PCB & springs strictly dry." ]
      , action = NoAction
      }
    , { id = 6
      , phaseIndex = 2
      , title = "Measure & Remove Coil Block (4002 115)"
      , side = TrainSide
      , activeCadSteps = [ 13 ]
      , partCodes = "13 · Coil Block 4002 115 (3.6–4.0 kΩ)"
      , instructions = "Measure coil resistance across the flat solder patterns first (spec: 3.6–4.0 kΩ, p.22), then lift 4002 115 straight off the stator pins by its metal core tabs."
      , cautionNote = Just "NEVER probe the fine wire lead ends or touch the copper winding; never submerge the coil in solvent."
      , beacons =
            [ Beacon "8f56-b-coil" "4002 115 Stepping Coil" DelicatePart TrainSide 13 (Point3D 1.2 8.2 2.46) "Handle ONLY by the permalloy core tabs; verify 3.6–4.0 kΩ." ]
      , action = NoAction
      }

    -- PHASE 3
    , { id = 7
      , phaseIndex = 3
      , title = "Unhook Screwless Bayonet Date Dial Guard (0808 127)"
      , side = DialSide
      , activeCadSteps = [ 14 ]
      , partCodes = "14 · Date Dial Guard 0808 127 (Screwless)"
      , instructions = "Gently lift Portion A over its guide pin with fine brass tweezers and rotate CLOCKWISE, repeat at Portion B until all 3 bayonet protrusions (C, D, E) unhook from under the main plate (p.18)."
      , cautionNote = Just "NO SCREWS: Guard is soft — do not deform it or press down on the fragile plastic ultrasonic rotor pinion underneath."
      , beacons =
            [ Beacon "8f56-b-guard" "Bayonet Guard (Rotate CW)" SpringLaunch DialSide 14 (Point3D 0.0 11.2 -0.06) "Lift A & B over guide pins and rotate clockwise; zero screws!" ]
      , action = NoAction
      }
    , { id = 8
      , phaseIndex = 3
      , title = "Lift 24-Hour Clutch Wheel (0273 113) & Dial Washer"
      , side = DialSide
      , activeCadSteps = [ 15, 16 ]
      , partCodes = "15 · 0273 113 · 16 · Dial Washer 0491 016"
      , instructions = "Lift off the 0491 016 dial washer and 0273 113 24-hour clutch wheel straight up from the center pipe."
      , cautionNote = Nothing
      , beacons =
            [ Beacon "8f56-b-24hc" "0273 113 24H Clutch & Washer" DelicatePart DialSide 15 (Point3D 0.0 0.0 -0.14) "Keep tiny 0491 016 dial washer paired with 24H clutch." ]
      , action = NoAction
      }
    , { id = 9
      , phaseIndex = 3
      , title = "Remove Perpetual Calendar Date Dial (0878 356)"
      , side = DialSide
      , activeCadSteps = [ 17 ]
      , partCodes = "17 · Date Dial 0878 356 (1–31)"
      , instructions = "Lift the 1–31 printed perpetual calendar date dial straight up without scratching the numerals."
      , cautionNote = Nothing
      , beacons =
            [ Beacon "8f56-b-datedial" "0878 356 Date Dial" DelicatePart DialSide 17 (Point3D 10.2 0.0 0.08) "Lift cleanly with plastic tweezers or Rodico." ]
      , action = NoAction
      }
    , { id = 10
      , phaseIndex = 3
      , title = "Lift Hour Wheel (0273 114) & GMT/Corrector Intermediates"
      , side = DialSide
      , activeCadSteps = [ 18, 19, 20 ]
      , partCodes = "18 · 0273 114 · 19 · 0817 117 · 20 · 0168 014"
      , instructions = "Lift 0273 114 hour wheel (noting its dedicated side lubricating hole), 0817 117 intermediate 24-hour wheel, and 0168 014 3rd hour corrector wheel."
      , cautionNote = Nothing
      , beacons =
            [ Beacon "8f56-b-hour" "0273 114 Hour & GMT Intermediates" DelicatePart DialSide 18 (Point3D 0.0 0.0 0.14) "Note the side lubricating hole on 0273 114." ]
      , action = NoAction
      }
    , { id = 11
      , phaseIndex = 3
      , title = "Unscrew Date Jumper (0810 116) & Lift Calendar Plate (0195 014)"
      , side = DialSide
      , activeCadSteps = [ 22, 23 ]
      , partCodes = "21 · 0012 354 (×4) · 22 · 0810 116 · 23 · 0195 014"
      , instructions = "Unscrew all four 0012 354 date jumper screws, lift 0810 116 jumper, then lift off the 0195 014 calendar plate."
      , cautionNote = Nothing
      , beacons =
            [ Beacon "8f56-b-jumper" "0810 116 Jumper & 0195 014 Plate" SpringLaunch DialSide 22 (Point3D 0.0 7.8 0.28) "Remove all four 0012 354 screws evenly." ]
      , action = NoAction
      }
    , { id = 12
      , phaseIndex = 3
      , title = "Remove Hour Correctors (0168 011/013) & Inter. Date Wheel"
      , side = DialSide
      , activeCadSteps = [ 24, 25, 45 ]
      , partCodes = "24 · 0168 013 · 25 · 0817 118 · 26 · 4247 018 · 45 · 0168 011"
      , instructions = "Lift 0168 013 2nd hour corrector with its 4247 018 guide bush, 0168 011 1st hour corrector, and 0817 118 intermediate date driving wheel."
      , cautionNote = Nothing
      , beacons =
            [ Beacon "8f56-b-corr" "Hour Corrector Train & Bush" DelicatePart DialSide 24 (Point3D 2.8 2.6 0.64) "Keep tiny 4247 018 guide bush paired with 0168 013." ]
      , action = NoAction
      }
    , { id = 13
      , phaseIndex = 3
      , title = "Lift Ultrasonic Rotor (4062 117), 24H & Date Driving Wheels"
      , side = DialSide
      , activeCadSteps = [ 27, 28, 29 ]
      , partCodes = "27 · Ultrasonic Rotor 4062 117 · 28 · 1019 114 · 29 · 0802 116"
      , instructions = "Grip 4062 117 ultrasonic rotor ONLY on its beveled outer rim with clean plastic tweezers (Tech Guide p.20) and lift straight up. Then lift 1019 114 24-hour wheel and 0802 116 date driving wheel."
      , cautionNote = Just "ULTRA-FRAGILE & STRICTLY DRY: Never touch the ultrasonic rotor underside friction face or crush the plastic pinions on 4062 117 and 0802 116!"
      , beacons =
            [ Beacon "8f56-b-urotor" "4062 117 Ultrasonic Rotor" DelicatePart DialSide 27 (Point3D -5.4 3.8 0.56) "Grip beveled outer rim ONLY; keep underside spotless & dry!"
            , Beacon "8f56-b-datedrv" "0802 116 Plastic Pinion" DelicatePart DialSide 29 (Point3D -5.8 -3.6 0.64) "Plastic pinion deforms easily — lift straight up."
            ]
      , action = NoAction
      }

    -- PHASE 4
    , { id = 14
      , phaseIndex = 4
      , title = "Remove Train Wheel Bridge (0125 254) & 2 Screws"
      , side = TrainSide
      , activeCadSteps = [ 31 ]
      , partCodes = "30 · 0016 704 (×2) · 31 · Train Wheel Bridge 0125 254"
      , instructions = "Transfer movement to holder S-680 Portion B (p.9). Unscrew the two 0016 704 bridge screws and lift 0125 254 train wheel bridge straight up."
      , cautionNote = Nothing
      , beacons =
            [ Beacon "8f56-b-tbridge" "0125 254 Train Bridge" DelicatePart TrainSide 31 (Point3D -3.0 5.4 2.44) "Lift vertically so fine quartz pivots stay intact." ]
      , action = NoAction
      }
    , { id = 15
      , phaseIndex = 4
      , title = "Lift Fourth (0241 167), Third (0231 116) & Fifth (0701 116) Wheels"
      , side = TrainSide
      , activeCadSteps = [ 32, 33, 34 ]
      , partCodes = "32 · 0241 167 · 33 · 0231 116 · 34 · 0701 116"
      , instructions = "Lift the fourth, third, and fifth wheels vertically out of their main plate jewel bearings."
      , cautionNote = Nothing
      , beacons =
            [ Beacon "8f56-b-train" "1 Hz Quartz Step-Down Train" DelicatePart TrainSide 32 (Point3D 0.0 0.0 2.04) "Lift straight up — ultra-fine quartz pivots." ]
      , action = NoAction
      }
    , { id = 16
      , phaseIndex = 4
      , title = "Remove Magnetic Rotor (4146 116) & Stator (4239 115)"
      , side = TrainSide
      , activeCadSteps = [ 35, 39 ]
      , partCodes = "35 · Rotor 4146 116 · 39 · Stator 4239 115"
      , instructions = "Lift 4146 116 magnetic stepping rotor using antimagnetic brass or plastic tweezers, then lift 4239 115 permalloy stator flat without flexing."
      , cautionNote = Just "NEVER use steel tweezers on 4146 116 — the 2-pole magnet will snap onto steel tips and shatter its jewel pivots."
      , beacons =
            [ Beacon "8f56-b-rotor" "4146 116 Magnetic Rotor" DelicatePart TrainSide 35 (Point3D 4.6 4.8 1.98) "Antimagnetic tweezers ONLY!" ]
      , action = NoAction
      }

    -- PHASE 5
    , { id = 17
      , phaseIndex = 5
      , title = "Remove Keyless Works, Hack Lever & Setting Stem"
      , side = TrainSide
      , activeCadSteps = [ 36, 37, 38, 40, 41, 42, 43, 44 ]
      , partCodes = "36–44 · 0391 115 / 0388 116 / 0383 116 / 0384 116 / 0351 196 / 0282 117"
      , instructions = "Lift 0281 115 setting wheel, 0388 116 yoke guard, 0391 115 train wheel setting lever, 0261 048 minute wheel, 0383 116 setting lever, 0384 116 yoke, 0351 196 setting stem, and 0282 117 clutch wheel."
      , cautionNote = Just "Handle 0384 116 carefully so its integral yoke spring is not deformed (p.21)."
      , beacons =
            [ Beacon "8f56-b-keyless" "0384 116 Yoke Spring & Keyless" SpringLaunch TrainSide 41 (Point3D 8.2 -1.6 1.86) "Control integral yoke spring during removal." ]
      , action = NoAction
      }
    , { id = 18
      , phaseIndex = 5
      , title = "Lift Center Wheel and Pinion (0221 122)"
      , side = TrainSide
      , activeCadSteps = [ 46 ]
      , partCodes = "46 · Center Wheel 0221 122 (Code 2)"
      , instructions = "Lift 0221 122 center wheel straight out of the main plate center bearing."
      , cautionNote = Nothing
      , beacons =
            [ Beacon "8f56-b-center" "0221 122 Center Wheel" DelicatePart TrainSide 46 (Point3D 0.0 0.0 1.88) "Lift cleanly from center tube." ]
      , action = NoAction
      }

    -- PHASE 6
    , { id = 19
      , phaseIndex = 6
      , title = "Remove Ultrasonic Stator (4234 115) & Prep Bare Main Plate"
      , side = TrainSide
      , activeCadSteps = [ 48, 0 ]
      , partCodes = "47 · 0016 705 (×2) · 48 · 4234 115 · 49 · Main Plate 0100 138"
      , instructions = "Unscrew two 0016 705 ultrasonic motor screws and lift 4234 115 piezo stator ONLY by its metal carrier ear (p.20). Send only bare 0100 138 main plate and metal gear train to cleaning — NEVER wash the ultrasonic stator, ultrasonic rotor, coil, PCB, or contact springs!"
      , cautionNote = Just "CRITICAL CLEANING RULE: Piezoelectric ultrasonic stator 4234 115 must NEVER enter cleaning fluid or ultrasonic bath. Click Finish to hand off to Reassembly Step 1."
      , beacons =
            [ Beacon "8f56-b-ustator" "4234 115 Piezo Stator — NO LIQUID!" CleaningNote TrainSide 48 (Point3D -5.4 3.8 1.98) "Grip metal carrier ear ONLY; keep piezo face bone-dry & dust-free!" ]
      , action = NoAction
      }
    ]



-- =============================================================================
-- REASSEMBLY GUIDE (18 STEPS · 6 PHASES · OFFICIAL SEIKO 8F56A REBUILD + CAL)
-- =============================================================================


reassemblyPhases : List Reassembly.Phase
reassemblyPhases =
    [ Reassembly.Phase 1 "1 · Main Plate & Ultrasonic Stator" "Train side"
    , Reassembly.Phase 2 "2 · Center Wheel & Keyless Works" "Train side"
    , Reassembly.Phase 3 "3 · Step-Motor Train & Bridge" "Train side"
    , Reassembly.Phase 4 "4 · Perpetual Calendar & GMT Dial Side" "Dial side"
    , Reassembly.Phase 5 "5 · Coil, Contact Springs & 196 kHz PCB" "Train side"
    , Reassembly.Phase 6 "6 · BR2412 Cell, AC Reset, Ø/Y/M/D & Hands" "Back → Dial"
    ]


reassemblySteps : List Reassembly.Step
reassemblySteps =
    [ -- PHASE 1
      { id = 1
      , phaseIndex = 1
      , title = "Inspect Clean Main Plate (0100 138) in Holder S-680 (Portion B)"
      , side = TrainSide
      , activeCadSteps = [ 0 ]
      , partCodes = "49 · Main Plate 0100 138 · Holder S-680"
      , instructions = "Seat the cleaned 0100 138 main plate in exclusive holder S-680 Portion B (or full flat support) and inspect all 4 jewel holes and gold screw pins under 10× magnification."
      , spotIds = []
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Never clamp 8F56A in a two-side vise holder — it deforms the main plate and loosens gold screw pins (p.9)."
      }
    , { id = 2
      , phaseIndex = 1
      , title = "Mount Ultrasonic Stator Unit (4234 115) & 2 Screws"
      , side = TrainSide
      , activeCadSteps = [ 48 ]
      , partCodes = "48 · Ultrasonic Stator 4234 115 · 47 · 0016 705 (×2)"
      , instructions = "Hold 4234 115 ONLY by its carrier ear (p.20), verify the piezo driving surface is bone-dry and dust-free, seat squarely in the cavity, and tighten the two 0016 705 screws."
      , spotIds = [ "8f56-dry-ultra-stator" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Confirm zero oil, fingerprints, or dust on the ultrasonic stator comb."
      }

    -- PHASE 2
    , { id = 3
      , phaseIndex = 2
      , title = "Install Center Wheel and Pinion (0221 122)"
      , side = TrainSide
      , activeCadSteps = [ 46 ]
      , partCodes = "46 · Center Wheel 0221 122 (Code 2)"
      , instructions = "Apply a light film of Moebius A (9010) to the center bearing and drop 0221 122 smoothly into the center tube."
      , spotIds = [ "8f56-center-pivot" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 4
      , phaseIndex = 2
      , title = "Install Stem (0351 196), Clutch (0282 117) & Keyless Works"
      , side = TrainSide
      , activeCadSteps = [ 43, 44, 42, 41, 40, 38, 37, 36 ]
      , partCodes = "36–44 · 0351 196 / 0282 117 / 0383 116 / 0384 116 / 0391 115"
      , instructions = "Lubricate stem/clutch and keyless detents with Moebius F (9504) and minute/setting posts with Moebius V. Mount 0282 117 clutch with its smaller face width toward 0281 115 setting wheel (p.21). Fit yoke spring inside main plate frame, seat 0261 048 minute wheel, 0391 115 hack lever, 0388 116 guard & 0281 115 setting wheel (top face up). Keep crown at Click 1!"
      , spotIds = [ "8f56-stem-clutch", "8f56-keyless-levers", "8f56-minute-wheel" ]
      , checkpoint = KeylessDetent
      , verifyNote = Just "Verify yoke spring sits fully inside the main plate frame and crown remains at Click 1 (p.21)."
      }

    -- PHASE 3
    , { id = 5
      , phaseIndex = 3
      , title = "Seat Permalloy Stator (4239 115) & Magnetic Rotor (4146 116)"
      , side = TrainSide
      , activeCadSteps = [ 39, 35 ]
      , partCodes = "39 · Stator 4239 115 · 35 · Rotor 4146 116"
      , instructions = "Verify 4239 115 stator bore is DRY and lint-free, seat flat on locating pins, apply a micro-dot of Moebius A (9010) to the lower rotor jewel, and drop 4146 116 rotor cleanly using antimagnetic tweezers."
      , spotIds = [ "8f56-dry-stator", "8f56-rotor-lower" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 6
      , phaseIndex = 3
      , title = "Seat Fifth (0701 116), Third (0231 116) & Fourth (0241 167) Wheels"
      , side = TrainSide
      , activeCadSteps = [ 34, 33, 32 ]
      , partCodes = "34 · 0701 116 · 33 · 0231 116 · 32 · 0241 167"
      , instructions = "Place fifth, third, and fourth wheels in order per Tech Guide p.21 so each wheel meshes cleanly from the magnetic rotor pinion to center."
      , spotIds = [ "8f56-fifth-jewel", "8f56-third-jewel", "8f56-fourth-jewel" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 7
      , phaseIndex = 3
      , title = "Fit Train Wheel Bridge (0125 254), 2 Screws & Free-Spin Check"
      , side = TrainSide
      , activeCadSteps = [ 31 ]
      , partCodes = "31 · Train Wheel Bridge 0125 254 · 30 · 0016 704 (×2)"
      , instructions = "Align all four upper pivots under 10× loupe before fastening the two 0016 704 screws. Confirm friction-free spin with a gentle puff of air, then apply micro-dots of Moebius A (9010) to the bridge jewels."
      , spotIds = [ "8f56-rotor-upper" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Heavy gear-train drag forces compensation pulses and pushes movement current above 1.3 µA (p.22)."
      }

    -- PHASE 4
    , { id = 8
      , phaseIndex = 4
      , title = "Seat Ultrasonic Rotor (4062 117), 24H & Date Driving Wheels"
      , side = DialSide
      , activeCadSteps = [ 29, 28, 27 ]
      , partCodes = "29 · 0802 116 · 28 · 1019 114 · 27 · Ultrasonic Rotor 4062 117"
      , instructions = "Move movement to S-680 Portion A. Seat 0802 116 date driving wheel and 1019 114 24-hour wheel, then drop bone-dry 4062 117 ultrasonic rotor onto the piezo stator gripping ONLY its outer bevel."
      , spotIds = [ "8f56-dry-ultra-rotor" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Keep ultrasonic rotor friction ring and plastic pinion completely oil- and dust-free (p.20)."
      }
    , { id = 9
      , phaseIndex = 4
      , title = "Install Hour Corrector Train (0168 011/013) & Inter. Date Wheel"
      , side = DialSide
      , activeCadSteps = [ 45, 25, 24 ]
      , partCodes = "45 · 0168 011 · 26 · 4247 018 · 25 · 0817 118 · 24 · 0168 013"
      , instructions = "Dot Moebius V (HP-1300) on corrector studs, seat 0817 118 intermediate date driving wheel meshing with the ultrasonic rotor pinion, then seat 0168 011, 4247 018 guide bush, and 0168 013."
      , spotIds = [ "8f56-gmt-inter-posts" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 10
      , phaseIndex = 4
      , title = "Install Calendar Plate (0195 014) & Date Jumper (0810 116)"
      , side = DialSide
      , activeCadSteps = [ 23, 22 ]
      , partCodes = "23 · 0195 014 · 22 · 0810 116 · 21 · 0012 354 (×4)"
      , instructions = "Seat 0195 014 calendar plate squarely over the calendar/GMT pivots, dot trace Moebius V on the 0810 116 jumper beak, and torque all four 0012 354 screws."
      , spotIds = [ "8f56-date-jumper-tip" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 11
      , phaseIndex = 4
      , title = "Install GMT Intermediates & Hour Wheel (0273 114 Side Lube Hole!)"
      , side = DialSide
      , activeCadSteps = [ 20, 19, 18 ]
      , partCodes = "20 · 0168 014 · 19 · 0817 117 · 18 · Hour Wheel 0273 114"
      , instructions = "Seat 0168 014 and 0817 117. Per Seiko Technical Guide p.19, apply a tiny dab of Moebius F (9504) ONLY into the dedicated side lubricating hole of 0273 114 hour wheel — do NOT spill oil inside the pipe or onto the gear teeth."
      , spotIds = [ "8f56-hour-lube-hole" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Verify zero oil spillover on 0273 114 teeth or inner bore (p.19)."
      }
    , { id = 12
      , phaseIndex = 4
      , title = "Seat Date Dial (0878 356), 24H Clutch & Screwless Bayonet Guard"
      , side = DialSide
      , activeCadSteps = [ 17, 15, 16, 14 ]
      , partCodes = "17 · 0878 356 · 16 · 0491 016 · 15 · 0273 113 · 14 · 0808 127"
      , instructions = "Seat 0878 356 date dial, 0273 113 24-hour clutch & 0491 016 dial washer. Lock screwless 0808 127 guard COUNTERCLOCKWISE: hook Protrusion D under main plate first, then work C & E alternately under the plate while snapping A & B onto guide pins (p.19)."
      , spotIds = []
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Do NOT press down on the fragile plastic ultrasonic rotor pinion while locking 0808 127!"
      }

    -- PHASE 5
    , { id = 13
      , phaseIndex = 5
      , title = "Install Coil Block (4002 115) & Verify 3.6–4.0 kΩ"
      , side = TrainSide
      , activeCadSteps = [ 13 ]
      , partCodes = "13 · Coil Block 4002 115"
      , instructions = "Seat 4002 115 coil cleanly onto the stator pins and verify 3.6–4.0 kΩ across the flat board patterns (never probe wire lead ends)."
      , spotIds = [ "8f56-dry-coil" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Factory coil resistance spec: 3.6 – 4.0 kΩ (p.22)."
      }
    , { id = 14
      , phaseIndex = 5
      , title = "Install Fresh Contact Springs & 196 kHz Circuit Block (4003 091)"
      , side = TrainSide
      , activeCadSteps = [ 8 ]
      , partCodes = "12 · 4216 116 · 11 · 4270 415 · 10 · 4281 119 · 9 · 4281 115 · 8 · 4003 091"
      , instructions = "Fit 4216 116 insulator B, 4270 415 (–) lead, and NEW 4281 115 & 4281 119 contact springs (Seiko recommends replacement during overhaul, p.18). Locate 4003 091 over Guide Pin A (coil side) then gently press down over Guide Pin B."
      , spotIds = [ "8f56-dry-contacts", "8f56-dry-pcb" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Confirm the reset lever terminal tip sits dead-center in its eyehole (p.17) before installing cover."
      }
    , { id = 15
      , phaseIndex = 5
      , title = "Fasten Circuit Block Cover (4461 026) & 4 Screws"
      , side = TrainSide
      , activeCadSteps = [ 7 ]
      , partCodes = "7 · Circuit Block Cover 4461 026 · 6 · 0016 704 (×4)"
      , instructions = "Confirm the battery-check terminal is undeformed, seat 4461 026 squarely, and torque all four 0016 704 screws."
      , spotIds = []
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }

    -- PHASE 6
    , { id = 16
      , phaseIndex = 6
      , title = "Install BR2412 / CR2412 Cell, AC Reset (> 3 s) & Program Ø→Y→M→D→Ø"
      , side = TrainSide
      , activeCadSteps = [ 4 ]
      , partCodes = "4 · BR2412 / CR2412 · White Insulator · Pads: AC, Ø, Y, M, D"
      , instructions = "Align the arrow on the new white battery insulator toward the crown and snap under all 4 hooks of 4461 026. Push crown in, short AC pad to battery (+) edge > 3 s with S-912. Check < 1.3 µA draw (cover PCB with black cloth). Pull crown to Click 2 and pulse Ø (set '1') → Y (1–4 yrs since leap yr) → M (1–12) → D (1–31) → Ø (verify '1'), then push crown in!"
      , spotIds = [ "8f56-dry-battery" ]
      , checkpoint = AcReset
      , verifyNote = Just "If second hand steps at 5-second intervals, calendar data is erased — repeat Ø → Y → M → D → Ø input (p.13–15)."
      }
    , { id = 17
      , phaseIndex = 6
      , title = "Fit Dial Holding Ring (0884 166) & GMT Dial"
      , side = DialSide
      , activeCadSteps = [ 3, 2 ]
      , partCodes = "3 · 0884 166 · 2 · GMT Dial"
      , instructions = "Per Tech Guide p.10, ALWAYS fit dial and hands with the battery installed and perpetual calendar programmed. Seat 0884 166 ring and GMT dial squarely."
      , spotIds = []
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 18
      , phaseIndex = 6
      , title = "Set 24-Hour GMT, Hour, Minute & Second Hands at Midnight"
      , side = DialSide
      , activeCadSteps = [ 1 ]
      , partCodes = "1 · 24H GMT, Hour, Minute & 1 Hz Second Hands"
      , instructions = "Turn crown CW until date changes, back 4 turns CCW to prior date, then slowly CW until date jumps again (p.10). Press 24-hour, hour, minute, and 1 Hz second hands dead on 12:00. Pull/push Click 1 to confirm leap-year 5 s ticks, month & date readout!"
      , spotIds = []
      , checkpoint = AcReset
      , verifyNote = Just "Final check: 196,608 Hz rate within ±20 s/year (10-second gate quartz tester), smooth 1 Hz step, and perpetual calendar verified to Feb 28, 2100."
      }
    ]
