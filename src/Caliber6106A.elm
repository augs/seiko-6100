module Caliber6106A exposing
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

{-| Seiko 6106A (Seiko Five Deluxe · 25 Jewels · Automatic Magic Lever · Day/Date · Hacking)

Grounded in the official Seiko 6106A Technical Guide (27.00 mm × 5.15 mm, 21,600 vph).
Extends the shared Cal. 61xx base plate, going train, keyless works, and Diashock
escapement with:

  - Automatic winding stack: oscillating weight (500 613), ball-bearing framework (193 612),
    Magic Lever pawl lever (831 611), transmission wheel (505 611) & holder (839 610)
  - Second-setting (hacking) lever (391 610)
  - Day & Date calendar stack: date corrector (880 610), intermediate & date driving wheels
    (817 610 / 802 610), date dial & jumper (801 610 / 810 610), date dial guard (808 610),
    day star with dial disk & snap (870 610 / 963 610), minute wheel bridge (387 611)

-}

import Cad exposing (..)
import CadFrame exposing (barrelXY, escXY, thirdXY, toMm)
import Catalogue
import Click
import Cycloid
import Dial
import Disassembly exposing (Action(..), Beacon, Risk(..))
import EscapementSubsystem
import Geometry exposing (Node, Point, arc, polar, tau)
import Json.Encode as E
import Layout
import Lubrication exposing (Oil(..), Point3D, Side(..), Spot)
import Reassembly exposing (Checkpoint(..))
import Train


autoXY : Point
autoXY =
    toMm Layout.automatic


calXY : Point
calXY =
    toMm Layout.calendar


dateWhXY : Point
dateWhXY =
    toMm Layout.dateWheel


minXY : Point
minXY =
    toMm Layout.minute


balXY : Point
balXY =
    toMm Layout.balance


forkXY : Point
forkXY =
    ( 4.722, 0.575 )



-- =============================================================================
-- OPEN CASCADE 3D CAD PARTS (6106A AUTOMATIC + HACKING + DAY/DATE STACK)
-- =============================================================================


ringOutline : Float -> Float -> Float -> Float -> Int -> List Point
ringOutline rInner rOuter aStart aEnd steps =
    let
        outer =
            arc rOuter aStart aEnd steps

        inner =
            List.reverse (arc rInner aStart aEnd steps)
    in
    outer ++ inner


screwSolid : Point -> Float -> Float -> Float -> Solid
screwSolid ( x, y ) zMin headR h =
    Fuse
        [ Cylinder { x = x, y = y, zMin = zMin - 0.04, radius = headR * 0.52, height = 0.08, bore = 0 }
        , Cut
            (Cylinder { x = x, y = y, zMin = zMin, radius = headR, height = h, bore = 0 })
            [ Transform
                { x = x
                , y = y
                , z = 0
                , rz = 0.4
                , solid =
                    Prism
                        { outline =
                            [ ( -headR * 1.1, -0.07 )
                            , ( headR * 1.1, -0.07 )
                            , ( headR * 1.1, 0.07 )
                            , ( -headR * 1.1, 0.07 )
                            ]
                        , holes = []
                        , zMin = zMin + h * 0.52
                        , height = h * 0.6
                        }
                }
            ]
        ]


transmissionWheelPart : Part
transmissionWheelPart =
    let
        ( ax, ay ) =
            autoXY

        pitchR =
            2.45

        gearBody =
            Transform
                { x = ax
                , y = ay
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ Cut
                            (Prism
                                { outline = Cycloid.cadOutline 45 10 pitchR
                                , holes = []
                                , zMin = 3.6
                                , height = 0.2
                                }
                            )
                            [ Cylinder { x = 0, y = 0, zMin = 3.55, radius = 0.52, height = 0.3, bore = 0 } ]
                        , Cylinder { x = 0, y = 0, zMin = 3.48, radius = 0.88, height = 0.44, bore = 0.42 }
                        ]
                }
    in
    { id = "transmission-wheel"
    , reference = "505 611"
    , name = "Transmission wheel (automatic winding)"
    , catalogueStep = 39
    , material = HardenedSteel
    , solid = gearBody
    , datums = [ Axis "transmission-axis" ( ax, ay, 3.48 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Pitch radius", Inferred pitchR "Driven bidirectionally by Magic Lever pawls" ) ]
    , color = 0x00C6CCD4
    , pivotX = ax
    , pivotY = ay
    }


pawlLeverPart : Part
pawlLeverPart =
    let
        ( ax, ay ) =
            autoXY

        angle =
            atan2 ay ax

        dist =
            sqrt (ax * ax + ay * ay)

        topArm length =
            Prism
                { outline =
                    [ ( 0.9, 1.18 )
                    , ( length - 0.25, 1.18 )
                    , ( length + 0.22, 0.78 )
                    , ( length + 0.34, 0.96 )
                    , ( length - 0.05, 1.44 )
                    , ( 0.9, 1.46 )
                    ]
                , holes = []
                , zMin = 3.56
                , height = 0.14
                }

        bottomArm length =
            Prism
                { outline =
                    [ ( 0.9, -1.46 )
                    , ( length - 0.05, -1.44 )
                    , ( length + 0.34, -0.96 )
                    , ( length + 0.22, -0.78 )
                    , ( length - 0.25, -1.18 )
                    , ( 0.9, -1.18 )
                    ]
                , holes = []
                , zMin = 3.56
                , height = 0.14
                }

        body =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = angle
                , solid =
                    Fuse
                        [ Cylinder { x = 0, y = 0, zMin = 3.55, radius = 1.65, height = 0.16, bore = 1.15 }
                        , topArm (dist - 1.1)
                        , bottomArm (dist - 1.0)
                        ]
                }
    in
    { id = "pawl-lever"
    , reference = "831 611"
    , name = "Pawl lever with jewel (Magic Lever)"
    , catalogueStep = 40
    , material = HardenedSteel
    , solid = body
    , datums = [ Axis "eccentric-bearing" ( 0, 0, 3.55 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Stroke conversion", Documented 2.0 (ServiceManual 2 "Bidirectional pull/push pawl winding on transmission wheel") ) ]
    , color = 0x00D8DDE5
    , pivotX = 0
    , pivotY = 0
    }


autoHolderPart : Part
autoHolderPart =
    let
        ( ax, ay ) =
            autoXY

        s1 =
            ( ax - 2.6, ay + 1.8 )

        s2 =
            ( ax + 2.4, ay - 2.1 )

        plate =
            Cut
                (Prism
                    { outline =
                        [ ( ax - 3.3, ay + 2.4 )
                        , ( ax + 2.8, ay + 2.6 )
                        , ( ax + 3.4, ay - 2.4 )
                        , ( ax - 2.2, ay - 2.8 )
                        ]
                    , holes = []
                    , zMin = 3.78
                    , height = 0.14
                    }
                )
                [ Cylinder { x = ax, y = ay, zMin = 3.74, radius = 0.56, height = 0.22, bore = 0 } ]

        ruby =
            Paint 0x00C81E68
                (Cylinder { x = ax, y = ay, zMin = 3.79, radius = 0.54, height = 0.12, bore = 0.24 })

        body =
            Fuse
                [ plate
                , ruby
                , screwSolid s1 3.86 0.52 0.1
                , screwSolid s2 3.86 0.52 0.1
                ]
    in
    { id = "auto-holder"
    , reference = "839 610"
    , name = "Holder for transmission wheel & pawl lever"
    , catalogueStep = 41
    , material = NickelSilver
    , solid = body
    , datums = [ Plane "auto-holder-top" 3.96 ]
    , dimensions = [ ( "Fasteners", Documented 2.0 (ServiceManual 1 "Two 022 252 holder screws") ) ]
    , color = 0x00C4C9D2
    , pivotX = ax
    , pivotY = ay
    }


autoFrameworkPart : Part
autoFrameworkPart =
    let
        bridgeArc =
            ringOutline 2.8 11.4 (degrees 110) (degrees 310) 44

        centerHub =
            Cylinder { x = 0, y = 0, zMin = 4.04, radius = 3.35, height = 0.28, bore = 1.65 }

        ballRace =
            Paint 0x00E4E8EE
                (Cylinder { x = 0, y = 0, zMin = 4.06, radius = 2.45, height = 0.28, bore = 1.72 })

        spoke a =
            Transform
                { x = 0
                , y = 0
                , z = 0
                , rz = degrees a
                , solid =
                    Prism
                        { outline = [ ( 2.5, -1.15 ), ( 10.6, -1.35 ), ( 10.6, 1.35 ), ( 2.5, 1.15 ) ]
                        , holes = []
                        , zMin = 4.06
                        , height = 0.24
                        }
                }

        s1 =
            polar 9.9 (degrees 130)

        s2 =
            polar 9.9 (degrees 210)

        s3 =
            polar 9.9 (degrees 292)

        body =
            Fuse
                [ Prism { outline = bridgeArc, holes = [], zMin = 4.06, height = 0.24 }
                , spoke 135
                , spoke 210
                , spoke 285
                , centerHub
                , ballRace
                , screwSolid s1 4.24 0.62 0.1
                , screwSolid s2 4.24 0.62 0.1
                , screwSolid s3 4.24 0.62 0.1
                ]
    in
    { id = "auto-framework"
    , reference = "193 612"
    , name = "Framework for automatic device with ball-bearing"
    , catalogueStep = 27
    , material = NickelSilver
    , solid = body
    , datums = [ Axis "rotor-bearing" ( 0, 0, 4.04 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Ball-bearing", Documented 1.0 (ServiceManual 2 "Permanently staked to 193 612 framework") ) ]
    , color = 0x00CBD0D8
    , pivotX = 0
    , pivotY = 0
    }


oscillatingWeightPart : Part
oscillatingWeightPart =
    let
        web =
            Prism
                { outline = ringOutline 2.15 11.1 (degrees -15) (degrees 165) 48
                , holes = []
                , zMin = 4.46
                , height = 0.18
                }

        heavyRim =
            Paint 0x00B8BFC9
                (Prism
                    { outline = ringOutline 10.4 13.15 (degrees -15) (degrees 165) 56
                    , holes = []
                    , zMin = 4.44
                    , height = 0.42
                    }
                )

        hub =
            Cylinder { x = 0, y = 0, zMin = 4.44, radius = 2.55, height = 0.28, bore = 0.72 }

        s1 =
            polar 1.62 (degrees 35)

        s2 =
            polar 1.62 (degrees 215)

        body =
            Fuse
                [ web
                , heavyRim
                , hub
                , screwSolid s1 4.68 0.5 0.1
                , screwSolid s2 4.68 0.5 0.1
                ]
    in
    { id = "oscillating-weight"
    , reference = "500 613"
    , name = "Oscillating weight (automatic rotor)"
    , catalogueStep = 26
    , material = HardenedSteel
    , solid = body
    , datums = [ Axis "rotor-axis" ( 0, 0, 4.44 ) ( 0, 0, 1 ), Plane "rotor-top" 4.86 ]
    , dimensions = [ ( "Outer radius", Documented 13.15 (ServiceManual 1 "Sweeps inside 27.00 mm casing diameter") ) ]
    , color = 0x00CDD2DA
    , pivotX = 0
    , pivotY = 0
    }


secondSettingLeverPart : Part
secondSettingLeverPart =
    let
        ( bx, by ) =
            balXY

        -- Delicate hacking arm from keyless cam region to balance rim edge
        body =
            Fuse
                [ Cylinder { x = 1.6, y = -4.2, zMin = 1.98, radius = 0.65, height = 0.12, bore = 0.26 }
                , Prism
                    { outline =
                        [ ( 1.4, -4.4 )
                        , ( 4.4, -3.5 )
                        , ( bx - 2.9, by - 3.6 )
                        , ( bx - 3.3, by - 3.35 )
                        , ( 4.1, -3.15 )
                        , ( 1.4, -3.95 )
                        ]
                    , holes = []
                    , zMin = 2.0
                    , height = 0.1
                    }
                ]
    in
    { id = "second-setting-lever"
    , reference = "391 610"
    , name = "Second-setting lever (hacking arm)"
    , catalogueStep = 54
    , material = HardenedSteel
    , solid = body
    , datums = [ Axis "hacking-pivot" ( 1.6, -4.2, 1.98 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Function", Documented 1.0 (ServiceManual 3 "Contacts balance rim at crown click 2 to hack seconds") ) ]
    , color = 0x00A8B0BC
    , pivotX = 1.6
    , pivotY = -4.2
    }


minuteWheelBridgePart : Part
minuteWheelBridgePart =
    let
        ( mx, my ) =
            minXY

        bridge =
            Cut
                (Fuse
                    [ Cylinder { x = mx, y = my, zMin = -0.06, radius = 1.65, height = 0.1, bore = 0 }
                    , Cylinder { x = mx + 1.8, y = my + 0.8, zMin = -0.06, radius = 0.85, height = 0.1, bore = 0 }
                    , Prism
                        { outline =
                            [ ( mx - 1.2, my - 0.9 )
                            , ( mx + 2.1, my - 0.1 )
                            , ( mx + 1.6, my + 1.5 )
                            , ( mx - 1.3, my + 1.1 )
                            ]
                        , holes = []
                        , zMin = -0.06
                        , height = 0.1
                        }
                    ]
                )
                [ Cylinder { x = mx, y = my, zMin = -0.1, radius = 0.42, height = 0.2, bore = 0 } ]

        body =
            Fuse
                [ bridge
                , screwSolid ( mx + 1.8, my + 0.8 ) -0.1 0.45 0.08
                ]
    in
    { id = "minute-wheel-bridge"
    , reference = "387 611"
    , name = "Minute wheel bridge"
    , catalogueStep = 22
    , material = NickelSilver
    , solid = body
    , datums = [ Plane "minute-bridge-datum" -0.06 ]
    , dimensions = [ ( "Bridge thickness", Inferred 0.1 "Retains minute wheel 261 611 and setting wheel 281 611" ) ]
    , color = 0x00C4C9D2
    , pivotX = mx
    , pivotY = my
    }


settingWheelPart : Part
settingWheelPart =
    let
        ( mx, my ) =
            minXY

        sx =
            mx - 2.35

        sy =
            my - 1.45

        body =
            Transform
                { x = sx
                , y = sy
                , z = 0
                , rz = 0
                , solid =
                    Cut
                        (Prism
                            { outline = Cycloid.cadOutline 20 10 1.25
                            , holes = []
                            , zMin = 0.08
                            , height = 0.14
                            }
                        )
                        [ Cylinder { x = 0, y = 0, zMin = 0.04, radius = 0.35, height = 0.22, bore = 0 } ]
                }
    in
    { id = "setting-wheel-6106"
    , reference = "281 611"
    , name = "Setting wheel"
    , catalogueStep = 21
    , material = Brass
    , solid = body
    , datums = [ Axis "setting-wheel-6106-axis" ( sx, sy, 0.08 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Teeth", Inferred 20.0 "Couples clutch wheel to minute wheel 261 611 during time setting" ) ]
    , color = 0x00D8BD74
    , pivotX = sx
    , pivotY = sy
    }


dateCorrectorPart : Part
dateCorrectorPart =
    let
        body =
            Fuse
                [ Prism
                    { outline = ringOutline 7.2 8.7 (degrees 170) (degrees 235) 20
                    , holes = []
                    , zMin = 0.1
                    , height = 0.12
                    }
                , Cylinder { x = -7.9, y = -2.2, zMin = 0.08, radius = 0.72, height = 0.15, bore = 0.28 }
                ]
    in
    { id = "date-corrector"
    , reference = "880 610 / 883 610 / 632 610"
    , name = "Date corrector, spring & finger"
    , catalogueStep = 13
    , material = HardenedSteel
    , solid = body
    , datums = [ Plane "date-corrector-plane" 0.1 ]
    , dimensions = [ ( "Actuation", Documented 1.0 (ServiceManual 2 "Push-crown instant date corrector") ) ]
    , color = 0x00B6BEC9
    , pivotX = -7.9
    , pivotY = -2.2
    }


intermediateDatePart : Part
intermediateDatePart =
    let
        ( cx, cy ) =
            calXY

        body =
            Transform
                { x = cx
                , y = cy
                , z = 0
                , rz = 0
                , solid =
                    Cut
                        (Prism
                            { outline = Cycloid.cadOutline 28 12 1.75
                            , holes = []
                            , zMin = 0.11
                            , height = 0.12
                            }
                        )
                        [ Cylinder { x = 0, y = 0, zMin = 0.08, radius = 0.4, height = 0.2, bore = 0 } ]
                }
    in
    { id = "intermediate-date"
    , reference = "817 610"
    , name = "Intermediate date wheel"
    , catalogueStep = 15
    , material = Brass
    , solid = body
    , datums = [ Axis "intermediate-date-axis" ( cx, cy, 0.11 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Pitch radius", Inferred 1.75 "Bridges hour wheel to date driving wheel" ) ]
    , color = 0x00DFC272
    , pivotX = cx
    , pivotY = cy
    }


dateDrivingWheelPart : Part
dateDrivingWheelPart =
    let
        ( dx, dy ) =
            dateWhXY

        body =
            Transform
                { x = dx
                , y = dy
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ Cut
                            (Prism
                                { outline = Cycloid.cadOutline 36 12 2.45
                                , holes = []
                                , zMin = 0.1
                                , height = 0.14
                                }
                            )
                            [ Cylinder { x = 0, y = 0, zMin = 0.06, radius = 0.48, height = 0.24, bore = 0 } ]
                        , Paint 0x00C8CED6
                            (Prism
                                { outline = [ ( 0, -0.32 ), ( 3.1, -0.18 ), ( 3.1, 0.18 ), ( 0, 0.32 ) ]
                                , holes = []
                                , zMin = 0.04
                                , height = 0.07
                                }
                            )
                        ]
                }
    in
    { id = "date-driving-wheel"
    , reference = "802 610 / 868 610"
    , name = "Date driving wheel & day finger"
    , catalogueStep = 16
    , material = Brass
    , solid = body
    , datums = [ Axis "date-driver-axis" ( dx, dy, 0.1 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Cycle", Documented 24.0 (ServiceManual 3 "1 revolution per 24 hours; drives date & day") ) ]
    , color = 0x00E4C877
    , pivotX = dx
    , pivotY = dy
    }


dateDialPart : Part
dateDialPart =
    let
        ring =
            Cylinder { x = 0, y = 0, zMin = 0.1, radius = 12.38, height = 0.14, bore = 9.15 }
    in
    { id = "date-dial"
    , reference = "801 610"
    , name = "Date dial (1–31 ring)"
    , catalogueStep = 12
    , material = NickelSilver
    , solid = ring
    , datums = [ Plane "date-dial-face" 0.1 ]
    , dimensions = [ ( "Ring outer Ø", Documented 24.76 (ServiceManual 1 "Seats in main plate outer calendar channel") ) ]
    , color = 0x00EDEAE2
    , pivotX = 0
    , pivotY = 0
    }


dateJumperPart : Part
dateJumperPart =
    let
        jumper =
            Prism
                { outline = ringOutline 7.9 8.95 (degrees 62) (degrees 118) 20
                , holes = []
                , zMin = 0.1
                , height = 0.12
                }
    in
    { id = "date-jumper-6106"
    , reference = "810 610"
    , name = "Date jumper"
    , catalogueStep = 11
    , material = HardenedSteel
    , solid = jumper
    , datums = [ Plane "date-jumper-6106-face" 0.1 ]
    , dimensions = [ ( "Indexing", Documented 31.0 (ServiceManual 1 "Indexes 801 610 date dial") ) ]
    , color = 0x00ADB5C2
    , pivotX = 0
    , pivotY = 8.4
    }


dateDialGuardPart : Part
dateDialGuardPart =
    let
        arcPlate =
            Prism
                { outline = ringOutline 7.75 11.95 (degrees -45) (degrees 175) 56
                , holes = []
                , zMin = -0.02
                , height = 0.08
                }

        s1 =
            polar 10.6 (degrees -25)

        s2 =
            polar 10.6 (degrees 65)

        s3 =
            polar 10.6 (degrees 155)
    in
    { id = "date-dial-guard-6106"
    , reference = "808 610"
    , name = "Date dial guard & screws (3)"
    , catalogueStep = 8
    , material = NickelSilver
    , solid = Fuse [ arcPlate, screwSolid s1 -0.04 0.48 0.07, screwSolid s2 -0.04 0.48 0.07, screwSolid s3 -0.04 0.48 0.07 ]
    , datums = [ Plane "date-guard-face" -0.02 ]
    , dimensions = [ ( "Fasteners", Documented 3.0 (ServiceManual 1 "Three 022 2760 date dial guard screws") ) ]
    , color = 0x00C2C7D0
    , pivotX = 0
    , pivotY = 0
    }


dayDiskStarPart : Part
dayDiskStarPart =
    let
        disk =
            Cylinder { x = 0, y = 0, zMin = -0.16, radius = 7.45, height = 0.1, bore = 2.65 }

        snap =
            Paint 0x009AA3B0
                (Cylinder { x = 0, y = 0, zMin = -0.2, radius = 2.95, height = 0.05, bore = 2.35 })
    in
    { id = "day-disk-star"
    , reference = "870 610 / 963 610"
    , name = "Day star with dial disk & snap"
    , catalogueStep = 5
    , material = NickelSilver
    , solid = Fuse [ disk, snap ]
    , datums = [ Axis "day-star-axis" ( 0, 0, -0.2 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Outer radius", Documented 7.45 (ServiceManual 1 "English day-of-week disk locked by 963 610 snap") ) ]
    , color = 0x00F0EDE4
    , pivotX = 0
    , pivotY = 0
    }


extraParts : List Part
extraParts =
    [ transmissionWheelPart
    , pawlLeverPart
    , autoHolderPart
    , autoFrameworkPart
    , oscillatingWeightPart
    , secondSettingLeverPart
    , settingWheelPart
    , minuteWheelBridgePart
    , dateCorrectorPart
    , intermediateDatePart
    , dateDrivingWheelPart
    , dateJumperPart
    , dateDialPart
    , dateDialGuardPart
    , dayDiskStarPart
    ]


extraRules : List MatingRule
extraRules =
    [ { partA = "oscillating-weight", partB = "auto-framework", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "500 613 oscillating weight clears 193 612 automatic framework" }
    , { partA = "auto-framework", partB = "auto-holder", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "193 612 framework clears 839 610 holder plate" }
    , { partA = "auto-holder", partB = "pawl-lever", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "839 610 holder clears 831 611 Magic Lever arms" }
    , { partA = "day-disk-star", partB = "date-dial-guard-6106", kind = MustNotTouch { minClearanceMm = 0.02 }, description = "870 610 day disk rotates above 808 610 date dial guard" }
    ]


assembly : Cad.Assembly
assembly =
    let
        base =
            EscapementSubsystem.assembly Cad.nominalPerturbation

        filterCrown id =
            id /= "crown-wheel"

        filteredParts =
            List.filter (\p -> filterCrown p.id) base.parts

        filteredRules =
            List.filter (\r -> filterCrown r.partA && filterCrown r.partB) base.rules

        filteredDrivePoses =
            List.map
                (\dp -> { dp | motions = List.filter (\m -> filterCrown m.id) dp.motions })
                base.drivePoses

        updatedMeasured =
            List.map
                (\mc ->
                    if mc.id == "height-budget" then
                        { mc
                            | name = "Casing height ≤ 5.45 mm"
                            , maxMm = 5.45
                            , note = "Dial seat to oscillating weight top (Seiko 6106A 5.15 mm spec)"
                        }

                    else
                        mc
                )
                base.measuredChecks
    in
    { base
        | name = "Seiko 6106A · Automatic Day/Date Caliber"
        , maxHeightMm = 5.15
        , parts = filteredParts ++ extraParts
        , rules = filteredRules ++ extraRules
        , measuredChecks = updatedMeasured
        , drivePoses = filteredDrivePoses
    }



-- =============================================================================
-- PARTS CATALOGUE (SEIKO 6106A · 25 JEWELS)
-- =============================================================================


catalogue : List Catalogue.Entry
catalogue =
    [ Catalogue.Entry 1 830 503 "pointers" "" "Hour, minute and sweep second hands"
    , Catalogue.Entry 2 830 581 "dial" "" "Dial (Seiko Five Deluxe · Day/Date)"
    , Catalogue.Entry 3 830 613 "dial" "884 611" "Holding ring for dial"
    , Catalogue.Entry 5 830 660 "calendar" "870 610 / 963 610" "Day star with dial disk & snap"
    , Catalogue.Entry 8 830 715 "calendar" "808 610 / 022 2760" "Date dial guard & screws (3)"
    , Catalogue.Entry 11 830 755 "calendar" "810 610" "Date jumper"
    , Catalogue.Entry 12 830 780 "calendar" "801 610" "Date dial (1–31 ring)"
    , Catalogue.Entry 13 121 890 "calendar" "880 610 / 883 610" "Date corrector, spring & finger"
    , Catalogue.Entry 14 121 942 "stem" "271 611" "Hour wheel"
    , Catalogue.Entry 15 121 995 "calendar" "817 610" "Intermediate date wheel"
    , Catalogue.Entry 16 121 1048 "calendar" "802 610 / 868 610" "Date driving wheel & day finger"
    , Catalogue.Entry 21 120 1320 "stem" "281 611" "Setting wheel"
    , Catalogue.Entry 22 120 1350 "stem" "387 611" "Minute wheel bridge"
    , Catalogue.Entry 23 120 1453 "stem" "261 611" "Minute wheel"
    , Catalogue.Entry 24 120 1403 "stem" "225 611" "Cannon pinion"
    , Catalogue.Entry 26 833 480 "automatic" "500 613 / 022 2773" "Oscillating weight & screws (2)"
    , Catalogue.Entry 27 833 540 "automatic" "193 612 / 022 2470" "Framework for automatic device with ball-bearing"
    , Catalogue.Entry 28 184 878 "balance" "022 271" "Balance cock screw"
    , Catalogue.Entry 29 184 1004 "balance" "171 611" "Balance cock"
    , Catalogue.Entry 30 184 1050 "balance" "022 150" "Stud screw"
    , Catalogue.Entry 31 184 1103 "balance" "310 611" "Balance complete with stud"
    , Catalogue.Entry 32 182 1188 "bridges" "022 468" "Pallet cock screws (2)"
    , Catalogue.Entry 33 182 1259 "bridges" "161 805" "Pallet cock"
    , Catalogue.Entry 34 187 1335 "escape" "301 611" "Jewelled pallet fork and staff"
    , Catalogue.Entry 35 833 610 "barrel" "022 467" "Ratchet wheel screw"
    , Catalogue.Entry 36 833 666 "barrel" "285 611" "Ratchet wheel"
    , Catalogue.Entry 37 833 852 "bridges" "022 469" "Bridge screws (3)"
    , Catalogue.Entry 38 831 770 "bridges" "112 611" "Barrel and train-wheel bridge"
    , Catalogue.Entry 39 833 685 "automatic" "505 611" "Transmission wheel (automatic winding)"
    , Catalogue.Entry 40 833 700 "automatic" "831 611" "Pawl lever (Magic Lever)"
    , Catalogue.Entry 41 833 740 "automatic" "839 610 / 022 252" "Holder for transmission wheel & pawl lever"
    , Catalogue.Entry 42 833 1196 "barrel" "381 611 / 022 471" "Click and click screw"
    , Catalogue.Entry 43 833 918 "train" "241 611" "Sweep second (fourth) wheel and pinion"
    , Catalogue.Entry 44 833 1130 "barrel" "205 613 / 401 615" "Complete barrel with slipping mainspring"
    , Catalogue.Entry 45 833 966 "train" "231 610" "Third wheel and pinion"
    , Catalogue.Entry 46 833 1070 "escape" "251 611" "Escape wheel and pinion"
    , Catalogue.Entry 47 184 770 "bridges" "022 351" "Center wheel bridge screw"
    , Catalogue.Entry 48 833 1016 "bridges" "122 611" "Center wheel bridge"
    , Catalogue.Entry 49 833 1258 "train" "224 611" "Center wheel with cannon pinion"
    , Catalogue.Entry 50 834 928 "stem" "022 662" "Setting lever spring screw"
    , Catalogue.Entry 51 834 973 "stem" "388 611" "Setting lever spring"
    , Catalogue.Entry 52 836 1070 "stem" "384 611" "Yoke (clutch lever)"
    , Catalogue.Entry 53 836 1021 "stem" "383 611" "Setting lever with axle"
    , Catalogue.Entry 54 836 1045 "escape" "391 610" "Second-setting lever (hacking)"
    , Catalogue.Entry 55 840 1286 "stem" "354 615" "Winding stem"
    , Catalogue.Entry 56 836 1133 "stem" "282 611" "Clutch wheel"
    ]


pigment : Int -> Int
pigment n =
    if List.member n [ 1, 8, 11, 26, 28, 30, 32, 35, 37, 41, 47, 50 ] then
        0x00797D84

    else if List.member n [ 31, 5, 22, 51 ] then
        0x00C788CE

    else if List.member n [ 46, 24, 13, 39, 40, 52 ] then
        0x0056C1B4

    else if List.member n [ 34, 21, 23, 16, 53, 54 ] then
        0x00529EE3

    else if List.member n [ 44, 42, 15 ] then
        0x00DC6058

    else if List.member n [ 49, 36, 14, 56, 27 ] then
        0x00E6BB4F

    else if List.member n [ 45, 43, 12 ] then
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
                    step 2 :: Dial.faceFor "seiko-6106a"

                _ ->
                    [ step n ]

        zFor n =
            case n of
                0 ->
                    -3.0

                1 ->
                    -6.2

                2 ->
                    -5.8

                3 ->
                    -5.4

                5 ->
                    -5.0

                8 ->
                    -4.65

                11 ->
                    -4.45

                12 ->
                    -4.3

                13 ->
                    -3.95

                14 ->
                    -3.65

                15 ->
                    -3.4

                16 ->
                    -3.15

                21 ->
                    -2.7

                22 ->
                    -2.85

                23 ->
                    -2.55

                24 ->
                    -2.25

                26 ->
                    4.25

                27 ->
                    3.6

                28 ->
                    2.77

                29 ->
                    2.389

                30 ->
                    1.34

                31 ->
                    0.729

                32 ->
                    0.541

                33 ->
                    0.098

                34 ->
                    -0.31

                35 ->
                    2.19

                36 ->
                    1.72

                37 ->
                    1.522

                38 ->
                    1.082

                39 ->
                    2.7

                40 ->
                    2.95

                41 ->
                    3.25

                42 ->
                    -2.475

                43 ->
                    -0.932

                44 ->
                    -2.022

                45 ->
                    -1.266

                46 ->
                    -0.612

                47 ->
                    -1.53

                48 ->
                    -1.644

                49 ->
                    -2.025

                50 ->
                    -3.75

                51 ->
                    -3.64

                52 ->
                    -3.24

                53 ->
                    -3.44

                54 ->
                    -1.85

                55 ->
                    -3.0

                56 ->
                    -3.0

                _ ->
                    0.0
    in
    List.map (\n -> ( n, zFor n, contents n )) (0 :: List.map .number catalogue)



-- =============================================================================
-- OFFICIAL SEIKO 6106A LUBRICATION MAP (32 OIL / BRAKING-GREASE / DRY POINTS)
-- =============================================================================


lubricationPoints : List Spot
lubricationPoints =
    let
        ( bx, by ) =
            barrelXY

        ( ax, ay ) =
            autoXY

        ( cx, cy ) =
            calXY

        ( dx, dy ) =
            dateWhXY

        base61xx =
            Lubrication.spots
                |> List.filter (\s -> s.id /= "crown-wheel-boss")
                |> List.map
                    (\s ->
                        if s.id == "barrel-mainspring" then
                            { s
                                | label = "Barrel wall slipping-bridle braking grease (205 613 / 401 615)"
                                , oil = Braking8217
                                , quantity = "3–4 evenly spaced dabs on inner barrel wall"
                                , note = "6106A is automatic with a slipping bridle (401 615): coat inner barrel wall with Moebius 8217 braking grease so the bridle slips smoothly at full wind without grabbing."
                            }

                        else
                            s
                    )

        autoAndCalendarSpots =
            [ { id = "auto-ball-bearing"
              , label = "Automatic framework ball-bearing (193 612 · 3 points)"
              , oil = Light9010
              , side = TrainSide
              , cadStep = 27
              , position = Point3D 0 1.9 4.55
              , quantity = "3 tiny drops at 120° around bearing race"
              , note = "Official 6106A guide Step 8: oil ball-bearing at three evenly spaced points with Moebius Synt-A-Lube (9010). Do not over-oil or oil wicks onto the ratchet."
              }
            , { id = "magic-lever-eccentric"
              , label = "Magic Lever eccentric pin & pawl tips (831 611)"
              , oil = MediumHP1300
              , side = TrainSide
              , cadStep = 40
              , position = Point3D 0.45 0.35 3.78
              , quantity = "Micro-drop on eccentric pin & lower pawl pivot"
              , note = "Official 6106A guide Step 8: watch oil S-4 (HP-1300) on eccentric pin and lower pivot of transmission wheel/pawl lever; keep pawl hooks ultra-clean."
              }
            , { id = "transmission-wheel-pivots"
              , label = "Transmission wheel upper/lower pivots & teeth (505 611)"
              , oil = MediumHP1300
              , side = TrainSide
              , cadStep = 40
              , position = Point3D ax ay 3.98
              , quantity = "Small drop on upper & lower pivots + light film on 2 teeth"
              , note = "Official 6106A guide Step 9: lubricate transmission wheel upper pivot and light touch on meshing teeth with S-4 (HP-1300)."
              }
            , { id = "second-setting-pivot"
              , label = "Second-setting hacking lever pivot (391 610)"
              , oil = Light9010
              , side = TrainSide
              , cadStep = 54
              , position = Point3D 1.6 -4.2 2.12
              , quantity = "Tiny trace on pivot post only (keep balance-contact tip DRY)"
              , note = "Keep the lever tip completely oil-free so no lubricant ever transfers onto the balance wheel rim."
              }
            , { id = "date-corrector-pin"
              , label = "Date corrector sliding pin & cam (880 610)"
              , oil = Grease9504
              , side = DialSide
              , cadStep = 13
              , position = Point3D -7.9 -2.2 0.1
              , quantity = "Light film of 9504 (Remontoires) on pin & slot"
              , note = "Official 6106A guide Step 10: lubricate date corrector and date corrector pin with Moebius grease Remontoires or S-4."
              }
            , { id = "date-corrector-finger"
              , label = "Date corrector finger pivot (632 610)"
              , oil = Light9010
              , side = DialSide
              , cadStep = 13
              , position = Point3D -6.2 -4.8 0.1
              , quantity = "Single micro-drop of 9010 (Synt-A-Lube)"
              , note = "Official 6106A guide Step 10: lubricate date corrector finger with Moebius Synt-A-Lube."
              }
            , { id = "calendar-wheel-axles"
              , label = "Intermediate & date driving wheel axles (817 610 / 802 610)"
              , oil = Light9010
              , side = DialSide
              , cadStep = 16
              , position = Point3D dx dy 0.08
              , quantity = "Small drop on both mainplate calendar posts"
              , note = "Official 6106A guide Step 11: lubricate axles of intermediate date wheel and date driving wheel with Moebius Synt-A-Lube (9010)."
              }
            , { id = "date-jumper-and-seat"
              , label = "Date jumper tip & plate date-dial seat (810 610 / 801 610)"
              , oil = Light9010
              , side = DialSide
              , cadStep = 12
              , position = Point3D 0.0 9.6 0.06
              , quantity = "Micro-drop on date jumper nose & 3 tiny pads on plate seat"
              , note = "Official 6106A guide Step 12: lightly oil plate date-dial seat and date jumper tip; never let oil reach printed numerals."
              }
            , { id = "dry-day-date-prints"
              , label = "Printed day & date discs (870 610 / 801 610 · KEEP DRY)"
              , oil = Dry
              , side = DialSide
              , cadStep = 5
              , position = Point3D 0.0 -5.6 -0.24
              , quantity = "Zero solvent or oil on printed faces"
              , note = "Never ultrasonic-wash printed day/date disks in harsh solvent or touch printed faces with oiled tweezers."
              }
            ]
    in
    base61xx ++ autoAndCalendarSpots



-- =============================================================================
-- OFFICIAL SEIKO 6106A DISASSEMBLY CHECKLIST (8 PHASES · 26 STEPS)
-- =============================================================================


disassemblyPhases : List Disassembly.Phase
disassemblyPhases =
    [ Disassembly.Phase 1 "1 · Hands, Dial & Day Star" "Dial side"
    , Disassembly.Phase 2 "2 · Date Dial & Calendar Drive" "Dial side"
    , Disassembly.Phase 3 "3 · Automatic Winding & Magic Lever" "Train side"
    , Disassembly.Phase 4 "4 · Balance, Let-Down & Pallet" "Train side"
    , Disassembly.Phase 5 "5 · Train Bridge, Train & Hacking" "Train side"
    , Disassembly.Phase 6 "6 · Cannon Pinion & Center Wheel" "Dial → Train"
    , Disassembly.Phase 7 "7 · Minute Wheel & Keyless Works" "Dial side"
    , Disassembly.Phase 8 "8 · Diashock & Ultrasonic Cleaning" "Both sides"
    ]


disassemblySteps : List Disassembly.Step
disassemblySteps =
    let
        ( bx, by ) =
            barrelXY

        ( ax, ay ) =
            autoXY

        ( clickX, clickY ) =
            toMm Click.anchor

        ( balX, balY ) =
            balXY

        ( ex, ey ) =
            escXY

        ( tx, ty ) =
            thirdXY

        ( fx, fy ) =
            forkXY

        ( dx, dy ) =
            dateWhXY

        ( mx, my ) =
            minXY
    in
    [ -- PHASE 1: HANDS, DIAL & DAY STAR
      { id = 1
      , phaseIndex = 1
      , title = "Lift sweep second, minute & hour hands"
      , side = DialSide
      , activeCadSteps = [ 1 ]
      , partCodes = "Hour, minute & sweep second hands"
      , instructions = "Align hands to 12:00, protect the dial with poly film, and lift all three hands straight up with Presto puller or levers."
      , cautionNote = Just "Pull straight along the center axis so the slender sweep-second pinion (241 611) does not bend."
      , beacons = [ Beacon "6106-dis-hands" "Pull straight off sweep pinion" DelicatePart DialSide 1 (Point3D 0 0 -1.2) "Keep levers symmetrical across center pipe." ]
      , action = NoAction
      }
    , { id = 2
      , phaseIndex = 1
      , title = "Remove dial & dial holding ring"
      , side = DialSide
      , activeCadSteps = [ 2, 3 ]
      , partCodes = "Dial · 884 611"
      , instructions = "Back off the two eccentric dial screws/cams at the plate rim, lift the dial vertically off its two feet, and lift off the notched holding ring (884 611)."
      , cautionNote = Nothing
      , beacons = [ Beacon "6106-dis-dial" "Release eccentric dial locks" DelicatePart DialSide 2 (Point3D -11.5 3.1 0.1) "Turn locks 90° without prying against the enamel dial edge." ]
      , action = NoAction
      }
    , { id = 3
      , phaseIndex = 1
      , title = "Unclip day-star snap & lift day disk"
      , side = DialSide
      , activeCadSteps = [ 5 ]
      , partCodes = "963 610 · 870 610"
      , instructions = "Official Guide Block 1: use a small screwdriver to gently ease open the C-snap (963 610) evenly around its circumference while shielding it with Rodico, then lift the day star with dial disk (870 610)."
      , cautionNote = Just "SPRING LAUNCH RISK: 963 610 day-star snap easily flies off if pried from one side only—cover with pegwood or plastic film."
      , beacons = [ Beacon "6106-dis-daysnap" "Shield 963 610 day-star snap" SpringLaunch DialSide 5 (Point3D 0 0 -0.26) "Pry evenly around the circumference under a plastic shield." ]
      , action = NoAction
      }

    -- PHASE 2: DATE DIAL & CALENDAR DRIVE
    , { id = 4
      , phaseIndex = 2
      , title = "Remove date dial guard & 3 screws"
      , side = DialSide
      , activeCadSteps = [ 8 ]
      , partCodes = "022 2760 (×3) · 808 610"
      , instructions = "Official Guide Block 2: remove the three date dial guard screws (022 2760) and lift the date dial guard (808 610) carefully."
      , cautionNote = Just "Watch the date corrector finger (632 610) underneath—official Seiko remark warns it can cling to and dislodge with the date dial guard."
      , beacons = [ Beacon "6106-dis-guard" "Check date corrector finger beneath guard" DelicatePart DialSide 8 (Point3D 0 9.8 -0.08) "Confirm 632 610 finger isn't stuck to underside of guard." ]
      , action = NoAction
      }
    , { id = 5
      , phaseIndex = 2
      , title = "Lift date dial & date jumper"
      , side = DialSide
      , activeCadSteps = [ 12, 11 ]
      , partCodes = "801 610 · 810 610"
      , instructions = "Lift the numbered date dial ring (801 610) cleanly out of its channel, then remove the date jumper (810 610)."
      , cautionNote = Just "Never drop printed date dial (801 610) into ultrasonic wash—clean gently by hand with Rodico or pithwood."
      , beacons = [ Beacon "6106-dis-jumper" "Control date jumper spring tension" SpringLaunch DialSide 12 (Point3D 0 9.6 0.08) "Unhook jumper tension before lifting." ]
      , action = NoAction
      }
    , { id = 6
      , phaseIndex = 2
      , title = "Lift hour wheel"
      , side = DialSide
      , activeCadSteps = [ 14 ]
      , partCodes = "271 611"
      , instructions = "Official Guide Block 3: lift the hour wheel (271 611) straight off the cannon pinion pipe."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }
    , { id = 7
      , phaseIndex = 2
      , title = "Remove intermediate wheel, day finger & date driving wheel"
      , side = DialSide
      , activeCadSteps = [ 15, 16 ]
      , partCodes = "817 610 · 022 677 · 868 610 · 802 610"
      , instructions = "Official Guide Block 3: lift intermediate date wheel (817 610), unscrew the stepped date-driving screw (022 677), lift day finger (868 610), and remove date driving wheel (802 610)."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }
    , { id = 8
      , phaseIndex = 2
      , title = "Remove date corrector spring, finger & corrector"
      , side = DialSide
      , activeCadSteps = [ 13 ]
      , partCodes = "022 257 · 883 610 · 632 610 · 880 610"
      , instructions = "Official Guide Block 4: unscrew date corrector spring screw (022 257) while holding the spring (883 610) firmly with tweezers, slide spring clear, then remove date corrector finger (632 610) and date corrector (880 610)."
      , cautionNote = Just "SPRING LAUNCH RISK: 883 610 date corrector spring is under heavy lateral load—hold firmly with pegwood before loosening 022 257."
      , beacons = [ Beacon "6106-dis-corrector" "Pin 883 610 spring before unscrewing" SpringLaunch DialSide 13 (Point3D -7.9 -2.2 0.1) "Hold spring down with pegwood while loosening 022 257." ]
      , action = NoAction
      }

    -- PHASE 3: AUTOMATIC WINDING & MAGIC LEVER
    , { id = 9
      , phaseIndex = 3
      , title = "Test Magic Lever & remove oscillating weight"
      , side = TrainSide
      , activeCadSteps = [ 26 ]
      , partCodes = "022 2773 (×2) · 500 613"
      , instructions = "Official Guide Block 5: flip movement train-side up. Revolve oscillating weight slowly to verify pawl slip (< 4 teeth), then remove its 2 screws (022 2773) and lift oscillating weight (500 613)."
      , cautionNote = Just "Checking Magic Lever slip before teardown diagnoses worn eccentric pins or bent pawl arms early."
      , beacons = [ Beacon "6106-dis-rotor" "Remove 2 rotor hub screws" DelicatePart TrainSide 26 (Point3D 0 0 4.95) "Support rotor hub so screwdriver cannot slip onto balance cock." ]
      , action = NoAction
      }
    , { id = 10
      , phaseIndex = 3
      , title = "Remove automatic framework with ball-bearing"
      , side = TrainSide
      , activeCadSteps = [ 27 ]
      , partCodes = "022 2470 (×3) · 193 612"
      , instructions = "Remove the 3 framework screws (022 2470) and lift the automatic framework (193 612) straight up."
      , cautionNote = Just "Official Seiko note: the ball-bearing is permanently staked into framework 193 612—do NOT attempt to press it out."
      , beacons = [ Beacon "6106-dis-frame" "Ball-bearing is non-removable" DelicatePart TrainSide 27 (Point3D 0 0 4.52) "Clean framework with bearing intact; never pry bearing out." ]
      , action = NoAction
      }
    , { id = 11
      , phaseIndex = 3
      , title = "Remove holder, Magic Lever & transmission wheel"
      , side = TrainSide
      , activeCadSteps = [ 41, 40, 39 ]
      , partCodes = "022 252 (×2) · 839 610 · 831 611 · 505 611"
      , instructions = "Official Guide Block 6: remove the 2 holder screws (022 252), lift holder (839 610), then lift out pawl lever (Magic Lever, 831 611) and transmission wheel (505 611)."
      , cautionNote = Just "Inspect both hooked pawl tips of 831 611 under 10× loupe for burrs or wear before cleaning."
      , beacons = [ Beacon "6106-dis-magic" "Inspect Magic Lever pawl hooks" DelicatePart TrainSide 40 (Point3D ax ay 3.85) "Lift pawl lever gently off eccentric bearing." ]
      , action = NoAction
      }

    -- PHASE 4: BALANCE, LET-DOWN & PALLET
    , { id = 12
      , phaseIndex = 4
      , title = "Remove balance cock & balance assembly"
      , side = TrainSide
      , activeCadSteps = [ 28, 29 ]
      , partCodes = "022 271 · 171 611"
      , instructions = "Official Guide Block 7: remove balance cock screw (022 271) and lift balance cock with balance complete carefully upward."
      , cautionNote = Just "Lift straight up clear of the second-setting hacking lever (391 610) and hairspring coils."
      , beacons = [ Beacon "6106-dis-balcock" "Clear hacking lever & hairspring" DelicatePart TrainSide 29 (Point3D balX balY 3.95) "Keep crown in first position (not hacking) while lifting balance." ]
      , action = NoAction
      }
    , { id = 13
      , phaseIndex = 4
      , title = "Separate balance complete from cock"
      , side = TrainSide
      , activeCadSteps = [ 30, 31 ]
      , partCodes = "022 150 · 310 611"
      , instructions = "Official Guide Block 8: rotate regulator key in the arrow direction ONLY (turning opposite bends the stud!), loosen stud screw (022 150), and separate balance complete (310 611)."
      , cautionNote = Just "Never turn the regulator key backwards—its asymmetric boot will bend the hairspring stud."
      , beacons = [ Beacon "6106-dis-stud" "Turn regulator key arrow direction only" DelicatePart TrainSide 31 (Point3D balX balY 2.95) "Store balance complete rim-up in a covered tray." ]
      , action = NoAction
      }
    , { id = 14
      , phaseIndex = 4
      , title = "CRITICAL: Let down mainspring tension"
      , side = TrainSide
      , activeCadSteps = []
      , partCodes = "285 611 · 381 611"
      , instructions = "Official Guide Block 9 (Step 1): BEFORE touching the pallet cock, insert a fitted screwdriver into the ratchet screw slot (or hold ratchet wheel 285 611), gently disengage click (381 611), and let the barrel unwind smoothly to 0% reserve."
      , cautionNote = Just "DANGER: Removing the pallet fork under barrel tension causes the going train to runaway-spin and shear escape/pallet pivots!"
      , beacons =
            [ Beacon "6106-dis-letdown-ratchet" "Hold ratchet while letting down" TensionHazard TrainSide 36 (Point3D bx by 3.25) "Control unwinding slowly—never let the screwdriver slip."
            , Beacon "6106-dis-letdown-click" "Disengage click 381 611 gently" TensionHazard TrainSide 42 (Point3D clickX clickY 2.7) "Release click only while firmly holding ratchet wheel."
            ]
      , action = LetDownSpring
      }
    , { id = 15
      , phaseIndex = 4
      , title = "Remove pallet cock & pallet fork"
      , side = TrainSide
      , activeCadSteps = [ 32, 33, 34 ]
      , partCodes = "022 468 (×2) · 161 805 · 301 611"
      , instructions = "Official Guide Block 9: confirm 0% mainspring tension, remove the 2 pallet cock screws (022 468), lift pallet cock (161 805), and lift jewelled pallet fork (301 611)."
      , cautionNote = Just "Handle pallet fork by its steel body—never squeeze the shellacked ruby stones."
      , beacons = [ Beacon "6106-dis-pallet" "Lift pallet fork straight up" DelicatePart TrainSide 34 (Point3D fx fy 1.65) "Verify zero power reserve before lifting pallet cock." ]
      , action = NoAction
      }

    -- PHASE 5: TRAIN BRIDGE, TRAIN & HACKING
    , { id = 16
      , phaseIndex = 5
      , title = "Remove ratchet wheel & click"
      , side = TrainSide
      , activeCadSteps = [ 35, 36, 42 ]
      , partCodes = "022 467 · 285 611 · 022 471 · 381 611"
      , instructions = "Official Guide Block 10: remove ratchet wheel screw (022 467, standard right-hand thread), lift ratchet wheel (285 611), then unscrew click screw (022 471) and lift click (381 611)."
      , cautionNote = Just "Verify click spring tension is completely relaxed before lifting 381 611."
      , beacons = [ Beacon "6106-dis-click" "Control click 381 611" SpringLaunch TrainSide 42 (Point3D clickX clickY 2.75) "Shield click while removing 022 471." ]
      , action = NoAction
      }
    , { id = 17
      , phaseIndex = 5
      , title = "Remove barrel & train-wheel bridge"
      , side = TrainSide
      , activeCadSteps = [ 37, 38 ]
      , partCodes = "022 469 (×3) · 112 611"
      , instructions = "Remove the 3 bridge screws (022 469) and lift barrel & train-wheel bridge (112 611) vertically off its steady pins."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }
    , { id = 18
      , phaseIndex = 5
      , title = "Lift going train wheels & slipping barrel"
      , side = TrainSide
      , activeCadSteps = [ 43, 45, 46, 44 ]
      , partCodes = "241 611 · 231 610 · 251 611 · 205 613"
      , instructions = "Official Guide Block 10: lift sweep fourth wheel (241 611), third wheel (231 610), escape wheel (251 611), and complete barrel (205 613) housing the slipping-bridle mainspring (401 615)."
      , cautionNote = Just "Keep escape wheel (251 611) pivots clear of tweezers; open barrel later to clean and re-grease the inner wall with Moebius 8217."
      , beacons = [ Beacon "6106-dis-esc" "Protect escape wheel pivots" DelicatePart TrainSide 46 (Point3D ex ey 1.55) "Lift straight out of lower jewel." ]
      , action = NoAction
      }
    , { id = 19
      , phaseIndex = 5
      , title = "Remove second-setting (hacking) lever"
      , side = TrainSide
      , activeCadSteps = [ 54 ]
      , partCodes = "391 610"
      , instructions = "Official Guide Block 10 (Step 5): lift the slender second-setting hacking lever (391 610) gently off its pivot post."
      , cautionNote = Just "391 610 is very thin spring steel—handle carefully so you do not bend the balance-contact arm."
      , beacons = [ Beacon "6106-dis-hack" "Delicate hacking arm 391 610" DelicatePart TrainSide 54 (Point3D 1.6 -4.2 2.1) "Lift cleanly off post without bending arm." ]
      , action = NoAction
      }

    -- PHASE 6: CANNON PINION & CENTER WHEEL
    , { id = 20
      , phaseIndex = 6
      , title = "Pull cannon pinion (dial side)"
      , side = DialSide
      , activeCadSteps = [ 24 ]
      , partCodes = "225 611"
      , instructions = "Official Guide Block 11: flip dial-side up and pull cannon pinion (225 611) straight off the center post."
      , cautionNote = Just "Never rock cannon pinion sideways—pull squarely to preserve friction tension."
      , beacons = []
      , action = NoAction
      }
    , { id = 21
      , phaseIndex = 6
      , title = "Remove center wheel bridge & center wheel"
      , side = TrainSide
      , activeCadSteps = [ 47, 48, 49 ]
      , partCodes = "022 351 · 122 611 · 224 611"
      , instructions = "Flip train-side up, unscrew center bridge screw (022 351), lift center wheel bridge (122 611), and withdraw center wheel (224 611)."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }

    -- PHASE 7: MINUTE WHEEL & KEYLESS WORKS
    , { id = 22
      , phaseIndex = 7
      , title = "Remove minute wheel bridge, minute & setting wheels"
      , side = DialSide
      , activeCadSteps = [ 22, 21, 23 ]
      , partCodes = "022 266 · 387 611 · 261 611 · 281 611"
      , instructions = "Official Guide Block 12: flip dial-side up, unscrew minute wheel bridge (387 611), then lift minute wheel (261 611) and setting wheel (281 611)."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }
    , { id = 23
      , phaseIndex = 7
      , title = "Remove setting lever spring under control"
      , side = DialSide
      , activeCadSteps = [ 50, 51 ]
      , partCodes = "022 662 · 388 611"
      , instructions = "Pin the setting lever spring (388 611) with pegwood while removing screw (022 662), then relax and lift the spring."
      , cautionNote = Just "SPRING LAUNCH RISK: 388 611 is under strong lateral tension against the yoke—always cover it before loosening 022 662."
      , beacons = [ Beacon "6106-dis-setspring" "Cover 388 611 setting lever spring" SpringLaunch DialSide 51 (Point3D mx (my - 2.6) -0.15) "Hold down with pegwood while unscrewing." ]
      , action = NoAction
      }
    , { id = 24
      , phaseIndex = 7
      , title = "Remove yoke, setting lever, stem & clutch wheel"
      , side = DialSide
      , activeCadSteps = [ 52, 53, 55, 56 ]
      , partCodes = "384 611 · 383 611 · 354 615 · 282 611"
      , instructions = "Official Guide Block 12: lift yoke (384 611), lift setting lever (383 611), then withdraw winding stem (354 615) and catch clutch wheel (282 611)."
      , cautionNote = Nothing
      , beacons = []
      , action = PullToTime
      }

    -- PHASE 8: DIASHOCK & CLEANING
    , { id = 25
      , phaseIndex = 8
      , title = "Remove upper & lower Diashock settings"
      , side = TrainSide
      , activeCadSteps = []
      , partCodes = "014 317 · 011 210 · 014 365 (×2)"
      , instructions = "Official Guide Block 13: unclip both 3-foot Diashock springs (014 317) on balance cock and main plate, separate cap jewels (011 210) and hole jewel frames (014 365), and clean them in clean solvent."
      , cautionNote = Just "SPRING LAUNCH RISK: Unhook Diashock springs under Rodico or a transparent dome."
      , beacons = [ Beacon "6106-dis-diashock" "Shield Diashock 3-foot spring" SpringLaunch TrainSide 29 (Point3D balX balY 4.02) "Rotate spring ears out gently under plastic film." ]
      , action = NoAction
      }
    , { id = 26
      , phaseIndex = 8
      , title = "Peg jewels & ultrasonic clean disassembled parts"
      , side = TrainSide
      , activeCadSteps = [ 0 ]
      , partCodes = "Main plate & all cleaned 6106A components"
      , instructions = "Official Guide Block 14: peg all jewel bores with sharpened pegwood, wash metal plates, bridges, and wheels through cleaning + 2 rinses + warm dry, clean pallet fork & balance in One-Dip, and keep printed day/date disks out of solvent."
      , cautionNote = Just "Confirm automatic ball-bearing (193 612) spins freely after drying and inspect all 25 jewels under 10× loupe before Reassembly!"
      , beacons = [ Beacon "6106-dis-clean" "Peg jewel bores before wash" CleaningNote TrainSide 0 (Point3D tx ty 0.65) "Keep printed day/date discs out of ultrasonic solvent." ]
      , action = NoAction
      }
    ]



-- =============================================================================
-- OFFICIAL SEIKO 6106A REASSEMBLY CHECKLIST (8 PHASES · 27 STEPS)
-- =============================================================================


reassemblyPhases : List Reassembly.Phase
reassemblyPhases =
    [ Reassembly.Phase 1 "1 · Plate & Diashock Pre-Assembly" "Both sides"
    , Reassembly.Phase 2 "2 · Keyless Works & Minute Wheel" "Dial side"
    , Reassembly.Phase 3 "3 · Center Wheel & Cannon Pinion" "Train → Dial"
    , Reassembly.Phase 4 "4 · Hacking Lever, Barrel & Going Train" "Train side"
    , Reassembly.Phase 5 "5 · Escapement & Balance Complete" "Train side"
    , Reassembly.Phase 6 "6 · Magic Lever & Automatic Winding" "Train side"
    , Reassembly.Phase 7 "7 · Date Corrector & Calendar Drive" "Dial side"
    , Reassembly.Phase 8 "8 · Day/Date Disks, Dial & Hands" "Dial side"
    ]


reassemblySteps : List Reassembly.Step
reassemblySteps =
    [ -- PHASE 1: DIASHOCK
      { id = 1
      , phaseIndex = 1
      , title = "Inspect main plate & assemble lower/upper Diashock"
      , side = DialSide
      , activeCadSteps = [ 0 ]
      , partCodes = "Main plate · 014 365 / 011 210 / 014 317 (×2)"
      , instructions = "Official Guide Block 1: place a centered 9010 droplet on both lower and upper Diashock cap jewels (011 210), mate onto hole jewel frames (014 365), and lock both 3-foot Diashock springs (014 317)."
      , spotIds = [ "diashock-lower", "diashock-upper" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Verify oil rings are cleanly centered over both balance pivot jewels under 10× loupe."
      }

    -- PHASE 2: SHIFTING MECHANISM (KEYLESS & MINUTE WHEEL)
    , { id = 2
      , phaseIndex = 2
      , title = "Grease & fit winding stem and clutch wheel"
      , side = DialSide
      , activeCadSteps = [ 55, 56 ]
      , partCodes = "354 615 · 282 611"
      , instructions = "Official Guide Block 2: lubricate clutch wheel (282 611) and winding stem (354 615) with Moebius 9504 (Remontoires) or HP-1300 (S-4), thread together, and seat in the main plate."
      , spotIds = [ "stem-square", "clutch-groove" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 3
      , phaseIndex = 2
      , title = "Grease & seat setting lever and yoke"
      , side = DialSide
      , activeCadSteps = [ 53, 52 ]
      , partCodes = "383 611 · 384 611"
      , instructions = "Lubricate setting lever axle (383 611) with 9504/S-4, seat onto plate engaging stem groove, then drop yoke (384 611) into clutch wheel slot."
      , spotIds = [ "setting-lever-cam", "yoke-slot" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 4
      , phaseIndex = 2
      , title = "Seat setting lever spring & test crown positions"
      , side = DialSide
      , activeCadSteps = [ 51, 50 ]
      , partCodes = "388 611 · 022 662"
      , instructions = "Fit setting lever spring (388 611) over yoke tail and fasten screw (022 662). Test push-date, run, and time-set crown clicks."
      , spotIds = []
      , checkpoint = KeylessDetent
      , verifyNote = Just "Confirm crisp crown detent action across run and hand-setting positions."
      }
    , { id = 5
      , phaseIndex = 2
      , title = "Oil pins & seat setting wheel, minute wheel & bridge"
      , side = DialSide
      , activeCadSteps = [ 23, 21, 22 ]
      , partCodes = "281 611 · 261 611 · 387 611 · 022 266"
      , instructions = "Official Guide Block 2: apply 9010 (Synt-A-Lube) to minute wheel pin and setting wheel axle, seat setting wheel (281 611) and minute wheel (261 611), then secure minute wheel bridge (387 611)."
      , spotIds = [ "minute-wheel-post" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }

    -- PHASE 3: CENTER WHEEL & CANNON PINION
    , { id = 6
      , phaseIndex = 3
      , title = "Oil & seat center wheel and center bridge"
      , side = TrainSide
      , activeCadSteps = [ 49, 48, 47 ]
      , partCodes = "224 611 · 122 611 · 022 351"
      , instructions = "Official Guide Block 3: lubricate center wheel post/pivots (HP-1300 / S-4), seat center wheel (224 611), fit center wheel bridge (122 611), and fasten screw (022 351)."
      , spotIds = [ "center-lower-jewel", "center-upper-jewel" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Verify center wheel spins smoothly with slight endshake."
      }
    , { id = 7
      , phaseIndex = 3
      , title = "Press cannon pinion onto center post"
      , side = DialSide
      , activeCadSteps = [ 24 ]
      , partCodes = "225 611"
      , instructions = "Flip dial-side up, apply a micro-film of HP-1300/9504 to center post friction groove, and press cannon pinion (225 611) cleanly until it snaps home."
      , spotIds = [ "cannon-pinion-post" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }

    -- PHASE 4: HACKING LEVER, BARREL & GOING TRAIN
    , { id = 8
      , phaseIndex = 4
      , title = "Seat second-setting (hacking) lever (crown IN)"
      , side = TrainSide
      , activeCadSteps = [ 54 ]
      , partCodes = "391 610"
      , instructions = "Official Guide Block 4 (Step 1): ensure crown is pushed to FIRST position (Run), apply a tiny trace of 9010 on pivot post only, and seat second-setting lever (391 610)."
      , spotIds = [ "second-setting-pivot" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "CRITICAL: Crown must be in first (run) position so 391 610 engages the setting lever cam properly."
      }
    , { id = 9
      , phaseIndex = 4
      , title = "Grease barrel wall (8217), oil arbor & seat barrel"
      , side = TrainSide
      , activeCadSteps = [ 44 ]
      , partCodes = "205 613 · 401 615"
      , instructions = "Official Guide Block 4: coat inner barrel wall with 3–4 dabs of Moebius 8217 braking grease for the slipping mainspring bridle (401 615), oil barrel arbor shoulders (HP-1300 / S-4), close lid, and seat barrel (205 613)."
      , spotIds = [ "barrel-mainspring" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 10
      , phaseIndex = 4
      , title = "Seat third, escape & sweep fourth wheels"
      , side = TrainSide
      , activeCadSteps = [ 45, 46, 43 ]
      , partCodes = "231 610 · 251 611 · 241 611"
      , instructions = "Official Guide Block 4: seat third wheel (231 610), escape wheel (251 611), and oil sweep second pinion lightly (9010) before seating sweep fourth wheel (241 611). Keep gear teeth dry."
      , spotIds = [ "fourth-shaft", "dry-wheel-teeth" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 11
      , phaseIndex = 4
      , title = "Fit barrel & train-wheel bridge"
      , side = TrainSide
      , activeCadSteps = [ 38, 37 ]
      , partCodes = "112 611 · 022 469 (×3)"
      , instructions = "Lower barrel & train-wheel bridge (112 611) onto steady pins, guide third, fourth, escape, and barrel pivots into their jewels, and tighten the 3 bridge screws (022 469)."
      , spotIds = [ "barrel-arbor-upper" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Nudge barrel gently—entire going train must spin effortlessly with smooth recoil."
      }
    , { id = 12
      , phaseIndex = 4
      , title = "Install click & ratchet wheel, then oil train jewels"
      , side = TrainSide
      , activeCadSteps = [ 42, 36, 35 ]
      , partCodes = "381 611 · 022 471 · 285 611 · 022 467"
      , instructions = "Official Guide Block 4: oil click post (HP-1300), fit click (381 611) & screw, fit ratchet wheel (285 611) & screw, verify smooth train spin, then oil fourth, third, and escape hole jewels with Moebius 9010."
      , spotIds = [ "click-abutment", "fourth-upper-ruby", "diafix-third-upper", "diafix-escape-upper", "diafix-third-lower", "diafix-escape-lower" ]
      , checkpoint = WindTrain
      , verifyNote = Just "Check smooth train spin and crisp backlash before mounting the escapement."
      }

    -- PHASE 5: ESCAPEMENT & BALANCE
    , { id = 13
      , phaseIndex = 5
      , title = "Oil pallet stones, seat pallet fork & pallet cock"
      , side = TrainSide
      , activeCadSteps = [ 34, 33, 32 ]
      , partCodes = "301 611 · 161 805 · 022 468 (×2)"
      , instructions = "Official Guide Block 5: lubricate pallet stones with Moebius 9415 (keep pallet pivots strictly DRY!), seat pallet fork (301 611), fit pallet cock (161 805) & screws, wind slightly, and verify crisp snap between banking walls."
      , spotIds = [ "pallet-stones", "dry-pallet-pivots" ]
      , checkpoint = WindTrain
      , verifyNote = Just "Nudge fork gently—it should snap cleanly to opposite banking wall with brisk recoil."
      }
    , { id = 14
      , phaseIndex = 5
      , title = "Assemble balance complete onto balance cock"
      , side = TrainSide
      , activeCadSteps = [ 31, 30 ]
      , partCodes = "310 611 · 022 150"
      , instructions = "Official Guide Block 6: seat balance stud into stud holder, slip hairspring between regulator pin & boot, and rotate regulator key in arrow direction ONLY to lock. Keep impulse jewel & hairspring DRY."
      , spotIds = [ "dry-roller-jewel" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 15
      , phaseIndex = 5
      , title = "Seat balance cock (crown IN) & verify hacking"
      , side = TrainSide
      , activeCadSteps = [ 29, 28 ]
      , partCodes = "171 611 · 022 271"
      , instructions = "Official Guide Block 7: confirm crown is in FIRST (run) position—never install balance while hacking! Seat balance cock (171 611), tighten screw (022 271), confirm lively oscillation, then pull crown to Time to verify second-setting lever halts the balance."
      , spotIds = []
      , checkpoint = KeylessDetent
      , verifyNote = Just "Confirm hairspring breathes flat & concentric and hacking lever stops/releases cleanly."
      }

    -- PHASE 6: MAGIC LEVER & AUTOMATIC WINDING
    , { id = 16
      , phaseIndex = 6
      , title = "Oil ball-bearing, eccentric pin & seat Magic Lever + transmission wheel"
      , side = TrainSide
      , activeCadSteps = [ 39, 40 ]
      , partCodes = "505 611 · 831 611"
      , instructions = "Official Guide Block 8: apply 9010 at 3 points to the automatic ball-bearing, HP-1300 (S-4) to the eccentric pin & lower pivots, then seat transmission wheel (505 611) and Magic Lever pawl lever (831 611)."
      , spotIds = [ "auto-ball-bearing", "magic-lever-eccentric" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 17
      , phaseIndex = 6
      , title = "Fasten transmission wheel & pawl lever holder"
      , side = TrainSide
      , activeCadSteps = [ 41 ]
      , partCodes = "839 610 · 022 252 (×2)"
      , instructions = "Official Guide Block 8: seat holder (839 610), tighten the 2 screws (022 252), and confirm both Magic Lever pawl hooks stay firmly seated on the transmission wheel teeth."
      , spotIds = [ "transmission-wheel-pivots" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 18
      , phaseIndex = 6
      , title = "Mount automatic framework & oscillating weight"
      , side = TrainSide
      , activeCadSteps = [ 27, 26 ]
      , partCodes = "193 612 · 022 2470 (×3) · 500 613 · 022 2773 (×2)"
      , instructions = "Official Guide Block 9: seat automatic framework (193 612) & 3 screws, oil upper transmission wheel pivot (HP-1300), then fasten oscillating weight (500 613) with 2 screws (022 2773)."
      , spotIds = []
      , checkpoint = WindTrain
      , verifyNote = Just "Tilt movement: oscillating weight must swing freely in both directions with zero scraping and wind the ratchet wheel steadily."
      }

    -- PHASE 7: DATE CORRECTOR & CALENDAR DRIVE
    , { id = 19
      , phaseIndex = 7
      , title = "Grease & install date corrector, spring & finger"
      , side = DialSide
      , activeCadSteps = [ 13 ]
      , partCodes = "880 610 · 883 610 · 022 257 · 632 610"
      , instructions = "Official Guide Block 10: flip dial-side up, apply 9504 to date corrector pin, seat date corrector (880 610), fasten spring (883 610) & tuck tip under corrector, then fit & oil corrector finger (632 610) with 9010."
      , spotIds = [ "date-corrector-pin", "date-corrector-finger" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 20
      , phaseIndex = 7
      , title = "Oil axles & seat date driving wheel, day finger & intermediate wheel"
      , side = DialSide
      , activeCadSteps = [ 16, 15 ]
      , partCodes = "802 610 · 868 610 · 022 677 · 817 610"
      , instructions = "Official Guide Block 11: apply 9010 to both calendar axles, fit date driving wheel (802 610) + day finger (868 610) with stepped screw (022 677), and drop in intermediate date wheel (817 610)."
      , spotIds = [ "calendar-wheel-axles" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 21
      , phaseIndex = 7
      , title = "Seat hour wheel"
      , side = DialSide
      , activeCadSteps = [ 14 ]
      , partCodes = "271 611"
      , instructions = "Official Guide Block 11: drop hour wheel (271 611) over cannon pinion engaging minute wheel and intermediate date wheel."
      , spotIds = []
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }

    -- PHASE 8: DAY/DATE DISKS, DIAL & HANDS
    , { id = 22
      , phaseIndex = 8
      , title = "Oil seat, fit date dial, date jumper & guard"
      , side = DialSide
      , activeCadSteps = [ 11, 12, 8 ]
      , partCodes = "801 610 · 810 610 · 808 610 · 022 2760 (×3)"
      , instructions = "Official Guide Block 12: lightly oil plate date-dial seat & jumper nose (9010), seat date dial (801 610) and date jumper (810 610), fasten date dial guard (808 610) with 3 screws, and test both midnight & push-crown date advance."
      , spotIds = [ "date-jumper-and-seat" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Verify quickset date corrector advances cleanly without jamming."
      }
    , { id = 23
      , phaseIndex = 8
      , title = "Fit day star with dial disk & lock C-snap"
      , side = DialSide
      , activeCadSteps = [ 5 ]
      , partCodes = "870 610 · 963 610"
      , instructions = "Official Guide Block 13: seat day star with dial disk (870 610) interlocked with the day jumper, then press snap (963 610) evenly into the hour-wheel groove. Keep printed face DRY."
      , spotIds = [ "dry-day-date-prints" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Advance hands past midnight to confirm both date and day jump cleanly."
      }
    , { id = 24
      , phaseIndex = 8
      , title = "Install dial holding ring & Seiko Five Deluxe dial"
      , side = DialSide
      , activeCadSteps = [ 3, 2 ]
      , partCodes = "884 611 · Dial"
      , instructions = "Official Guide Block 13: place holding ring (884 611), seat dial feet squarely into plate bores, and lock both eccentric dial screws."
      , spotIds = []
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Confirm date & day numerals center squarely inside the 3 o'clock aperture."
      }
    , { id = 25
      , phaseIndex = 8
      , title = "Press hour, minute & sweep second hands at midnight"
      , side = DialSide
      , activeCadSteps = [ 1 ]
      , partCodes = "Hour, minute & sweep second hands"
      , instructions = "Official Guide Block 13: advance crown until date clicks over (midnight), press hour & minute hands aligned precisely at 12:00, then press sweep second hand."
      , spotIds = []
      , checkpoint = KeylessDetent
      , verifyNote = Just "Final check: sweep hands 24 hours to verify zero hand interference and crisp midnight day/date turnover!"
      }
    ]
