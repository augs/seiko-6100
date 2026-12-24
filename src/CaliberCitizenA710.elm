module CaliberCitizenA710 exposing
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

{-| Citizen Cal. A710G (Eco-Drive Solar Quartz · 9 Jewels · Dual-Time Jumping Hour · Date)

Grounded in the official Citizen Catalog No. A7-1 ~ A7-2 factory technical sheet:
  - Diameter: 25.60 mm (11½‴), Height: 4.10 mm, 9 Jewels
  - Oscillator: 32,768 Hz quartz crystal, 1 Hz Lavet stepping motor (180°/pulse)
  - Power: Solar cell (310) + MT920 secondary rechargeable battery (295-40 / 295-56)
  - Complications: Independent jumping hour (Dual-time correcting wheels 087-172/178/179) & date (108)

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


battXY : Point
battXY =
    ( -4.8, -4.6 )


rotorXY : Point
rotorXY =
    ( 4.2, 4.4 )


fifthXY : Point
fifthXY =
    ( 1.6, 3.0 )


thirdXY : Point
thirdXY =
    ( -2.6, 2.2 )


coilXY : Point
coilXY =
    ( 1.6, 7.8 )


dateDrvXY : Point
dateDrvXY =
    ( -4.4, 5.4 )


minXY : Point
minXY =
    ( 4.6, -2.6 )



-- =============================================================================
-- OPEN CASCADE 3D BLOCK CAD (CITIZEN A710G ECO-DRIVE SOLAR QUARTZ · 22 PARTS)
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
                , rz = 0.5
                , solid =
                    Prism
                        { outline =
                            [ ( -headR * 1.1, -0.06 )
                            , ( headR * 1.1, -0.06 )
                            , ( headR * 1.1, 0.06 )
                            , ( -headR * 1.1, 0.06 )
                            ]
                        , holes = []
                        , zMin = zMin + h * 0.52
                        , height = h * 0.6
                        }
                }
            ]
        ]


platePart : Part
platePart =
    let
        ( bx, by ) =
            battXY

        ( rx, ry ) =
            rotorXY

        base =
            Cut
                (Cylinder { x = 0, y = 0, zMin = 0.42, radius = 12.6, height = 0.84, bore = 0.9 })
                [ Cylinder { x = bx, y = by, zMin = 0.72, radius = 5.05, height = 0.6, bore = 0 }
                , Cylinder { x = rx, y = ry, zMin = 0.95, radius = 1.55, height = 0.36, bore = 0 }
                , Transform
                    { x = 8.4
                    , y = 0
                    , z = 0
                    , rz = 0
                    , solid =
                        Prism
                            { outline = [ ( -3.5, -0.85 ), ( 4.4, -0.85 ), ( 4.4, 0.85 ), ( -3.5, 0.85 ) ]
                            , holes = []
                            , zMin = 0.74
                            , height = 0.58
                            }
                    }
                ]
    in
    { id = "a710-plate"
    , reference = "750-C48"
    , name = "Plate complete (main plate)"
    , catalogueStep = 0
    , material = NickelSilver
    , solid = base
    , datums = [ Plane "main-plate-top" 1.26 ]
    , dimensions = [ ( "Casing diameter", Documented 25.6 (PublishedSpec "11½‴ Citizen A710G Eco-Drive chassis") ) ]
    , color = 0x00B8BEC8
    , pivotX = 0
    , pivotY = 0
    }


dialFeetPart : Part
dialFeetPart =
    let
        foot1 =
            Cylinder { x = -10.8, y = 4.6, zMin = -0.44, radius = 0.35, height = 0.44, bore = 0 }

        foot2 =
            Cylinder { x = 10.8, y = -4.6, zMin = -0.44, radius = 0.35, height = 0.44, bore = 0 }
    in
    { id = "a710-dial"
    , reference = "Dial"
    , name = "Translucent Eco-Drive dial & feet"
    , catalogueStep = 2
    , material = Brass
    , solid = Fuse [ foot1, foot2 ]
    , datums = [ Plane "dial-face" -0.44 ]
    , dimensions = [ ( "Translucency", PublishedSpec "Passes ambient light to 310 photovoltaic solar cell beneath" |> Documented 1.0 ) ]
    , color = 0x00D8D6CF
    , pivotX = 0
    , pivotY = 0
    }


solarCellPart : Part
solarCellPart =
    let
        cellDisk =
            Cut
                (Cylinder { x = 0, y = 0, zMin = -0.4, radius = 11.95, height = 0.14, bore = 2.35 })
                [ Prism
                    { outline = [ ( 7.8, -1.4 ), ( 11.4, -1.4 ), ( 11.4, 1.4 ), ( 7.8, 1.4 ) ]
                    , holes = []
                    , zMin = -0.44
                    , height = 0.22
                    }
                ]

        studPin =
            Paint 0x00D8BD74
                (Cylinder { x = 0, y = -11.3, zMin = -0.4, radius = 0.45, height = 0.24, bore = 0 })

        spring1 =
            Paint 0x00E2C16B
                (Cylinder { x = -6.2, y = -8.4, zMin = -0.28, radius = 0.42, height = 0.56, bore = 0 })

        spring2 =
            Paint 0x00E2C16B
                (Cylinder { x = -8.4, y = -5.8, zMin = -0.28, radius = 0.42, height = 0.56, bore = 0 })
    in
    { id = "a710-solar-cell"
    , reference = "310 / 107-961 / 902-248"
    , name = "Solar cell, stud pin & contact springs"
    , catalogueStep = 3
    , material = Rubber
    , solid = Fuse [ cellDisk, studPin, spring1, spring2 ]
    , datums = [ Plane "solar-cell-plane" -0.4 ]
    , dimensions = [ ( "Photovoltaic Ø", Inferred 23.9 "Amorphous silicon Eco-Drive solar cell with 3 o'clock date window" ) ]
    , color = 0x001D2D4C
    , pivotX = 0
    , pivotY = 0
    }


dateGuardPart : Part
dateGuardPart =
    let
        plate =
            Prism
                { outline = ringOutline 6.8 11.4 (degrees -35) (degrees 185) 52
                , holes = []
                , zMin = -0.14
                , height = 0.1
                }

        s1 =
            polar 9.6 (degrees -15)

        s2 =
            polar 9.6 (degrees 80)

        s3 =
            polar 9.6 (degrees 165)
    in
    { id = "a710-date-guard"
    , reference = "293-107 / 929-46"
    , name = "Date dial guard & screws (3)"
    , catalogueStep = 8
    , material = NickelSilver
    , solid = Fuse [ plate, screwSolid s1 -0.14 0.44 0.08, screwSolid s2 -0.14 0.44 0.08, screwSolid s3 -0.14 0.44 0.08 ]
    , datums = [ Plane "a710-date-guard-face" -0.14 ]
    , dimensions = [ ( "Fasteners", Documented 3.0 (ServiceManual 4 "Three 929-46 date dial guard screws") ) ]
    , color = 0x00C6CBD4
    , pivotX = 0
    , pivotY = 0
    }


dateDialPart : Part
dateDialPart =
    let
        ring =
            Cylinder { x = 0, y = 0, zMin = 0.02, radius = 11.75, height = 0.14, bore = 8.7 }

        jumper =
            Paint 0x00A8B0BC
                (Prism
                    { outline = ringOutline 7.5 8.55 (degrees 68) (degrees 126) 20
                    , holes = []
                    , zMin = 0.02
                    , height = 0.12
                    }
                )
    in
    { id = "a710-date-dial"
    , reference = "108 / 109-63"
    , name = "Date dial (1–31 ring) & date jumper"
    , catalogueStep = 12
    , material = NickelSilver
    , solid = Fuse [ ring, jumper ]
    , datums = [ Plane "a710-date-dial" 0.02 ]
    , dimensions = [ ( "Outer diameter", Inferred 23.5 "1–31 printed date ring indexed by 109-63 jumper" ) ]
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
                    (Prism { outline = Cycloid.cadOutline 36 12 2.45, holes = [], zMin = 0.04, height = 0.14 })
                    [ Cylinder { x = 0, y = 0, zMin = 0.0, radius = 0.85, height = 0.24, bore = 0 } ]
                , Cylinder { x = 0, y = 0, zMin = -0.12, radius = 1.05, height = 0.3, bore = 0.72 }
                , Paint 0x00DFC272 (Cylinder { x = 0, y = 0, zMin = -0.16, radius = 1.85, height = 0.04, bore = 1.15 })
                ]
    in
    { id = "a710-hour-wheel"
    , reference = "075-468 / 078-42 / 078-04"
    , name = "Hour wheel & dial washers (1 & 2)"
    , catalogueStep = 14
    , material = Brass
    , solid = gear
    , datums = [ Axis "a710-hour-axis" ( 0, 0, -0.16 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Dial washers", Documented 2.0 (ServiceManual 5 "078-42 dial washer (1) & 078-04 dial washer (2)") ) ]
    , color = 0x00E4C776
    , pivotX = 0
    , pivotY = 0
    }


calendarWheelsPart : Part
calendarWheelsPart =
    let
        ( dx, dy ) =
            dateDrvXY

        inter =
            Transform
                { x = dx + 3.4
                , y = dy - 1.6
                , z = 0
                , rz = 0
                , solid = Cylinder { x = 0, y = 0, zMin = 0.04, radius = 1.55, height = 0.14, bore = 0.35 }
                }

        driver =
            Transform
                { x = dx
                , y = dy
                , z = 0
                , rz = 0
                , solid =
                    Cut
                        (Prism { outline = Cycloid.cadOutline 32 10 2.1, holes = [], zMin = 0.04, height = 0.14 })
                        [ Cylinder { x = 0, y = 0, zMin = 0.0, radius = 0.42, height = 0.24, bore = 0 } ]
                }
    in
    { id = "a710-calendar-wheels"
    , reference = "100-57 / 103-114"
    , name = "Intermediate & date dial driving wheels"
    , catalogueStep = 15
    , material = Brass
    , solid = Fuse [ inter, driver ]
    , datums = [ Axis "a710-date-driver" ( dx, dy, 0.04 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Date drive", Documented 24.0 (ServiceManual 4 "24-hour date driving train") ) ]
    , color = 0x00DBBE6D
    , pivotX = dx
    , pivotY = dy
    }


dualTimePart : Part
dualTimePart =
    let
        lowerPlate =
            Prism
                { outline = [ ( -3.2, -3.4 ), ( 5.8, -3.4 ), ( 6.2, 2.2 ), ( -2.4, 2.6 ) ]
                , holes = []
                , zMin = 0.24
                , height = 0.12
                }

        w1 =
            Paint 0x00E2C678 (Cylinder { x = 3.2, y = -0.8, zMin = 0.22, radius = 1.3, height = 0.16, bore = 0.32 })

        w2 =
            Paint 0x00D8BA68 (Cylinder { x = 0.6, y = -2.2, zMin = 0.22, radius = 1.25, height = 0.16, bore = 0.32 })

        w3 =
            Paint 0x00CEAF5E (Cylinder { x = -1.9, y = -1.0, zMin = 0.22, radius = 1.25, height = 0.16, bore = 0.32 })
    in
    { id = "a710-dual-time"
    , reference = "087-172 / 087-178 / 087-179 / 713-116"
    , name = "Dual-time correcting wheels (1–3) & lower plate"
    , catalogueStep = 16
    , material = NickelSilver
    , solid = Fuse [ lowerPlate, w1, w2, w3 ]
    , datums = [ Plane "a710-lower-plate" 0.24 ]
    , dimensions = [ ( "Dual-time train", Documented 3.0 (ServiceManual 5 "Independent jumping-hour local time correction gears") ) ]
    , color = 0x00C2C8D1
    , pivotX = 0.6
    , pivotY = -1.0
    }


minuteTrainPart : Part
minuteTrainPart =
    let
        ( mx, my ) =
            minXY

        minWheel =
            Transform
                { x = mx
                , y = my
                , z = 0
                , rz = 0
                , solid =
                    Cut
                        (Prism { outline = Cycloid.cadOutline 36 12 1.9, holes = [], zMin = 1.28, height = 0.16 })
                        [ Cylinder { x = 0, y = 0, zMin = 1.24, radius = 0.38, height = 0.24, bore = 0 } ]
                }

        interMin =
            Cylinder { x = mx - 2.9, y = my - 1.6, zMin = 1.28, radius = 1.25, height = 0.16, bore = 0.3 }

        setWheel =
            Cylinder { x = mx + 2.8, y = my + 0.9, zMin = 1.28, radius = 1.15, height = 0.16, bore = 0.3 }
    in
    { id = "a710-minute-train"
    , reference = "072-124 / 087-167 / 076-57"
    , name = "Minute wheel, intermediate minute & setting wheel"
    , catalogueStep = 23
    , material = Brass
    , solid = Fuse [ minWheel, interMin, setWheel ]
    , datums = [ Axis "a710-minute-axis" ( mx, my, 1.28 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Motion train", Documented 3.0 (ServiceManual 3 "Minute, intermediate minute, and setting wheels") ) ]
    , color = 0x00DFC272
    , pivotX = mx
    , pivotY = my
    }


cannonPinionPart : Part
cannonPinionPart =
    let
        body =
            Fuse
                [ Cylinder { x = 0, y = 0, zMin = 0.18, radius = 0.65, height = 1.48, bore = 0.32 }
                , Paint 0x00DFC272 (Cylinder { x = 0, y = 0, zMin = 1.32, radius = 2.05, height = 0.16, bore = 0.62 })
                , Paint 0x00C4C9D2
                    (Prism
                        { outline = [ ( -1.8, -0.7 ), ( 2.6, -0.7 ), ( 2.6, 0.7 ), ( -1.8, 0.7 ) ]
                        , holes = []
                        , zMin = 1.54
                        , height = 0.12
                        }
                    )
                ]
    in
    { id = "a710-cannon-pinion"
    , reference = "028-276 / 711-188"
    , name = "Cannon pinion with driving wheel & center wheel cock"
    , catalogueStep = 24
    , material = HardenedSteel
    , solid = body
    , datums = [ Axis "a710-center-axis" ( 0, 0, 0.18 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Friction clutch", Documented 1.0 (ServiceManual 3 "Integrated slip clutch for hand setting") ) ]
    , color = 0x00C8CED6
    , pivotX = 0
    , pivotY = 0
    }


statorPart : Part
statorPart =
    let
        ( rx, ry ) =
            rotorXY

        body =
            Cut
                (Prism
                    { outline =
                        [ ( rx - 2.6, ry - 1.5 )
                        , ( rx + 2.4, ry - 1.5 )
                        , ( rx + 2.6, ry + 3.8 )
                        , ( rx - 5.2, ry + 3.8 )
                        , ( rx - 5.2, ry + 1.8 )
                        , ( rx - 2.6, ry + 1.5 )
                        ]
                    , holes = []
                    , zMin = 1.32
                    , height = 0.28
                    }
                )
                [ Cylinder { x = rx, y = ry, zMin = 1.28, radius = 1.28, height = 0.36, bore = 0 } ]
    in
    { id = "a710-stator"
    , reference = "190-163"
    , name = "Stator (permalloy magnetic yoke)"
    , catalogueStep = 34
    , material = HardenedSteel
    , solid = body
    , datums = [ Axis "a710-stator-bore" ( rx, ry, 1.32 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Air-gap bore", Inferred 2.56 "Notched asymmetric permalloy stator for unidirectional 180° stepping" ) ]
    , color = 0x00A6B0BD
    , pivotX = rx
    , pivotY = ry
    }


coilUnitPart : Part
coilUnitPart =
    let
        ( cx, cy ) =
            coilXY

        core =
            Prism
                { outline = [ ( cx - 4.1, cy - 0.72 ), ( cx + 4.1, cy - 0.72 ), ( cx + 4.1, cy + 0.72 ), ( cx - 4.1, cy + 0.72 ) ]
                , holes = []
                , zMin = 1.66
                , height = 0.32
                }

        copperBobbin =
            Paint 0x00C86E34
                (Prism
                    { outline = [ ( cx - 2.85, cy - 1.05 ), ( cx + 2.85, cy - 1.05 ), ( cx + 2.85, cy + 1.05 ), ( cx - 2.85, cy + 1.05 ) ]
                    , holes = []
                    , zMin = 1.64
                    , height = 0.56
                    }
                )

        coilScrew =
            screwSolid ( cx - 3.45, cy ) 1.98 0.48 0.1
    in
    { id = "a710-coil-unit"
    , reference = "246-173 / 922-171"
    , name = "Coil unit (copper stepping coil) & screw"
    , catalogueStep = 31
    , material = Brass
    , solid = Fuse [ core, copperBobbin, coilScrew ]
    , datums = [ Plane "a710-coil-top" 2.2 ]
    , dimensions = [ ( "Winding wire", PublishedSpec "Ultra-fine ~20 µm enameled copper wire — ESD/slip hazard" |> Documented 0.02 ) ]
    , color = 0x00C86E34
    , pivotX = cx
    , pivotY = cy
    }


rotorPart : Part
rotorPart =
    let
        ( rx, ry ) =
            rotorXY

        magnet =
            Cylinder { x = rx, y = ry, zMin = 1.36, radius = 0.92, height = 0.24, bore = 0 }

        pinion =
            Paint 0x00D8DDE5
                (Cylinder { x = rx, y = ry, zMin = 1.3, radius = 0.32, height = 0.62, bore = 0 })
    in
    { id = "a710-rotor"
    , reference = "285-188"
    , name = "Rotor (2-pole magnetic stepping rotor)"
    , catalogueStep = 35
    , material = HardenedSteel
    , solid = Fuse [ magnet, pinion ]
    , datums = [ Axis "a710-rotor-axis" ( rx, ry, 1.3 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Step angle", Documented 180.0 (PublishedSpec "180° rotation per 1 Hz alternating Lavet pulse") ) ]
    , color = 0x003E4B5E
    , pivotX = rx
    , pivotY = ry
    }


fifthWheelPart : Part
fifthWheelPart =
    let
        ( fx, fy ) =
            fifthXY

        body =
            Transform
                { x = fx
                , y = fy
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ Cut
                            (Prism { outline = Cycloid.cadOutline 40 8 1.95, holes = [], zMin = 1.56, height = 0.16 })
                            [ Cylinder { x = 0, y = 0, zMin = 1.52, radius = 0.32, height = 0.24, bore = 0 } ]
                        , Cylinder { x = 0, y = 0, zMin = 1.32, radius = 0.28, height = 0.62, bore = 0 }
                        ]
                }
    in
    { id = "a710-fifth"
    , reference = "084-72"
    , name = "Fifth wheel and pinion"
    , catalogueStep = 46
    , material = Brass
    , solid = body
    , datums = [ Axis "a710-fifth-axis" ( fx, fy, 1.32 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Reduction stage", Inferred 5.0 "First gear reduction from magnetic stepping rotor" ) ]
    , color = 0x00E4C776
    , pivotX = fx
    , pivotY = fy
    }


fourthWheelPart : Part
fourthWheelPart =
    let
        body =
            Fuse
                [ Cut
                    (Prism { outline = Cycloid.cadOutline 48 8 2.45, holes = [], zMin = 1.76, height = 0.16 })
                    [ Cylinder { x = 0, y = 0, zMin = 1.72, radius = 0.34, height = 0.24, bore = 0 } ]
                , Paint 0x00D8DDE5 (Cylinder { x = 0, y = 0, zMin = 0.08, radius = 0.16, height = 1.88, bore = 0 })
                ]
    in
    { id = "a710-fourth"
    , reference = "023-317"
    , name = "Fourth wheel and pinion (1 Hz center seconds)"
    , catalogueStep = 43
    , material = Brass
    , solid = body
    , datums = [ Axis "a710-fourth-axis" ( 0, 0, 0.08 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Revolution", Documented 60.0 (PublishedSpec "60 discrete 1-second steps per minute") ) ]
    , color = 0x00E6C874
    , pivotX = 0
    , pivotY = 0
    }


thirdWheelPart : Part
thirdWheelPart =
    let
        ( tx, ty ) =
            thirdXY

        body =
            Transform
                { x = tx
                , y = ty
                , z = 0
                , rz = 0
                , solid =
                    Fuse
                        [ Cut
                            (Prism { outline = Cycloid.cadOutline 40 8 1.9, holes = [], zMin = 1.56, height = 0.16 })
                            [ Cylinder { x = 0, y = 0, zMin = 1.52, radius = 0.32, height = 0.24, bore = 0 } ]
                        , Cylinder { x = 0, y = 0, zMin = 1.32, radius = 0.28, height = 0.62, bore = 0 }
                        ]
                }
    in
    { id = "a710-third"
    , reference = "017-153"
    , name = "Third wheel and pinion"
    , catalogueStep = 45
    , material = Brass
    , solid = body
    , datums = [ Axis "a710-third-axis" ( tx, ty, 1.32 ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Drive", Inferred 7.5 "Couples fourth wheel to cannon pinion driving wheel" ) ]
    , color = 0x00DFC272
    , pivotX = tx
    , pivotY = ty
    }


trainBridgePart : Part
trainBridgePart =
    let
        ( rx, ry ) =
            rotorXY

        ( fx, fy ) =
            fifthXY

        ( tx, ty ) =
            thirdXY

        bridge =
            Prism
                { outline =
                    [ ( -4.8, 0.4 )
                    , ( 1.4, -1.6 )
                    , ( 6.2, 2.2 )
                    , ( 5.8, 5.8 )
                    , ( 1.6, 5.2 )
                    , ( -4.2, 4.4 )
                    ]
                , holes = []
                , zMin = 2.02
                , height = 0.22
                }

        jewel ( x, y ) =
            Paint 0x00C81E68 (Cylinder { x = x, y = y, zMin = 2.03, radius = 0.46, height = 0.2, bore = 0.16 })

        fourthStrap =
            Paint 0x00C6CCD6
                (Prism
                    { outline = [ ( -1.8, -0.5 ), ( 1.6, -0.5 ), ( 1.6, 0.5 ), ( -1.8, 0.5 ) ]
                    , holes = []
                    , zMin = 2.24
                    , height = 0.08
                    }
                )

        minusLead =
            Paint 0x00D8BD74
                (Prism
                    { outline = [ ( -5.8, -2.4 ), ( -2.6, -2.4 ), ( -2.6, -1.2 ), ( -5.8, -1.2 ) ]
                    , holes = []
                    , zMin = 2.04
                    , height = 0.1
                    }
                )
    in
    { id = "a710-train-bridge"
    , reference = "701-C30 / 903-183 / 903-184 / 922-171"
    , name = "Train wheel bridge (jewelled), 4th strap & minus lead plate"
    , catalogueStep = 38
    , material = NickelSilver
    , solid =
        Fuse
            [ bridge
            , jewel ( rx, ry )
            , jewel ( fx, fy )
            , jewel ( tx, ty )
            , jewel ( 0, 0 )
            , fourthStrap
            , minusLead
            , screwSolid ( 4.9, 2.8 ) 2.24 0.48 0.09
            , screwSolid ( -3.6, 3.4 ) 2.24 0.48 0.09
            ]
    , datums = [ Plane "a710-train-bridge-top" 2.33 ]
    , dimensions = [ ( "Jewels", Documented 9.0 (ServiceManual 3 "Nine-jewel metal-bridge Citizen A710G train") ) ]
    , color = 0x00C6CBD4
    , pivotX = 0
    , pivotY = 2.0
    }


stemClutchPart : Part
stemClutchPart =
    let
        stem =
            Transform
                { x = 5.4
                , y = 0
                , z = 0
                , rz = 0
                , solid =
                    Prism
                        { outline = [ ( 0, -0.35 ), ( 9.2, -0.35 ), ( 9.2, 0.35 ), ( 0, 0.35 ) ]
                        , holes = []
                        , zMin = 0.84
                        , height = 0.38
                        }
                }

        crownHead =
            Paint 0x00D2D6DE
                (Prism
                    { outline = [ ( 13.4, -1.55 ), ( 14.8, -1.55 ), ( 14.8, 1.55 ), ( 13.4, 1.55 ) ]
                    , holes = []
                    , zMin = 0.42
                    , height = 1.24
                    }
                )

        clutch =
            Paint 0x00A8B0BC
                (Prism
                    { outline = [ ( 6.8, -0.92 ), ( 8.4, -0.92 ), ( 8.4, 0.92 ), ( 6.8, 0.92 ) ]
                    , holes = []
                    , zMin = 0.78
                    , height = 0.5
                    }
                )
    in
    { id = "a710-stem-clutch"
    , reference = "065-491 / 064-97"
    , name = "Setting stem (0.7Ø) & clutch wheel"
    , catalogueStep = 55
    , material = HardenedSteel
    , solid = Fuse [ stem, crownHead, clutch ]
    , datums = [ Axis "a710-stem-axis" ( 5.4, 0, 1.03 ) ( 1, 0, 0 ) ]
    , dimensions = [ ( "Stem diameter", Documented 0.7 (ServiceManual 3 "065-491 setting stem 0.7Ø") ) ]
    , color = 0x00B8C0CC
    , pivotX = 8.4
    , pivotY = 0
    }


keylessLeversPart : Part
keylessLeversPart =
    let
        settingLever =
            Prism
                { outline = [ ( 7.2, -1.4 ), ( 10.6, -1.4 ), ( 10.6, -0.3 ), ( 7.2, -0.3 ) ]
                , holes = []
                , zMin = 1.28
                , height = 0.16
                }

        yoke =
            Prism
                { outline = [ ( 5.4, -3.4 ), ( 8.6, -3.4 ), ( 8.6, -2.0 ), ( 5.4, -2.0 ) ]
                , holes = []
                , zMin = 1.28
                , height = 0.16
                }
    in
    { id = "a710-keyless-levers"
    , reference = "067-193 / 071-134"
    , name = "Setting lever & yoke"
    , catalogueStep = 53
    , material = HardenedSteel
    , solid = Fuse [ settingLever, yoke ]
    , datums = [ Plane "a710-keyless-plane" 1.28 ]
    , dimensions = [ ( "Positions", Documented 3.0 (PublishedSpec "Run / Click 1 Jumping Hour / Click 2 Time Set & Hack") ) ]
    , color = 0x00AEB6C4
    , pivotX = 8.2
    , pivotY = -1.6
    }


keylessSpringsPart : Part
keylessSpringsPart =
    let
        spring =
            Prism
                { outline = [ ( 5.6, -3.6 ), ( 10.4, -3.6 ), ( 10.4, -1.2 ), ( 5.6, -1.2 ) ]
                , holes = []
                , zMin = 1.48
                , height = 0.12
                }

        guard =
            Prism
                { outline = [ ( 6.5, 0.8 ), ( 9.0, 0.8 ), ( 9.0, 1.9 ), ( 6.5, 1.9 ) ]
                , holes = []
                , zMin = 1.48
                , height = 0.12
                }
    in
    { id = "a710-keyless-springs"
    , reference = "077-133 / 922-171 / 212-231 / 212-229"
    , name = "Setting lever spring, clutch guard & stem spacer"
    , catalogueStep = 51
    , material = HardenedSteel
    , solid = Fuse [ spring, guard, screwSolid ( 9.4, -2.6 ) 1.6 0.45 0.08 ]
    , datums = [ Plane "a710-spring-top" 1.68 ]
    , dimensions = [ ( "Retention", Documented 1.0 (ServiceManual 3 "077-133 setting lever spring + 212-231 clutch wheel guard") ) ]
    , color = 0x00C0C6D0
    , pivotX = 8.0
    , pivotY = -2.4
    }


plateSupporterPart : Part
plateSupporterPart =
    let
        ring =
            Cylinder { x = 0, y = 0, zMin = 2.3, radius = 12.75, height = 0.42, bore = 11.35 }
    in
    { id = "a710-plate-supporter"
    , reference = "226-437"
    , name = "Supporter for plate complete (perimeter ring)"
    , catalogueStep = 29
    , material = Rubber
    , solid = ring
    , datums = [ Plane "a710-supporter-top" 2.72 ]
    , dimensions = [ ( "Outer diameter", Documented 25.5 (ServiceManual 2 "Insulating carrier ring seating 279-B14 circuit unit") ) ]
    , color = 0x00525965
    , pivotX = 0
    , pivotY = 0
    }


circuitUnitPart : Part
circuitUnitPart =
    let
        ( bx, by ) =
            battXY

        pcb =
            Cut
                (Cylinder { x = 0, y = 0, zMin = 2.78, radius = 11.45, height = 0.22, bore = 1.4 })
                [ Cylinder { x = bx, y = by, zMin = 2.72, radius = 5.15, height = 0.34, bore = 0 } ]

        crystalCan =
            Paint 0x00D8DDE5
                (Prism
                    { outline = [ ( 5.8, -5.8 ), ( 8.4, -5.8 ), ( 8.4, -4.4 ), ( 5.8, -4.4 ) ]
                    , holes = []
                    , zMin = 2.78
                    , height = 0.24
                    }
                )

        icBlock =
            Paint 0x001E222A
                (Prism
                    { outline = [ ( -1.8, 5.2 ), ( 2.2, 5.2 ), ( 2.2, 7.8 ), ( -1.8, 7.8 ) ]
                    , holes = []
                    , zMin = 2.78
                    , height = 0.24
                    }
                )

        acPad =
            Paint 0x00F0C24B
                (Cylinder { x = 3.8, y = -6.8, zMin = 2.8, radius = 0.65, height = 0.22, bore = 0 })
    in
    { id = "a710-circuit-unit"
    , reference = "279-B14"
    , name = "Unit of electronic circuit (PCB, 32 kHz crystal & IC)"
    , catalogueStep = 28
    , material = Rubber
    , solid = Fuse [ pcb, crystalCan, icBlock, acPad ]
    , datums = [ Plane "a710-pcb-top" 3.02 ]
    , dimensions = [ ( "Quartz frequency", Documented 32768.0 (PublishedSpec "32,768 Hz crystal oscillator + Eco-Drive charge controller") ) ]
    , color = 0x001D6B4A
    , pivotX = 0
    , pivotY = 0
    }


circuitSupporterPart : Part
circuitSupporterPart =
    let
        ( bx, by ) =
            battXY

        plate =
            Cut
                (Cylinder { x = 0, y = 0, zMin = 3.08, radius = 11.2, height = 0.2, bore = 1.5 })
                [ Cylinder { x = bx, y = by, zMin = 3.02, radius = 5.15, height = 0.34, bore = 0 } ]

        s1 =
            polar 9.4 (degrees 20)

        s2 =
            polar 9.4 (degrees 95)

        s3 =
            polar 9.4 (degrees 160)

        s4 =
            polar 9.4 (degrees 290)

        s5 =
            polar 9.4 (degrees 340)
    in
    { id = "a710-circuit-supporter"
    , reference = "720-390 / 929-56 (×5)"
    , name = "Supporter for electronic circuit (shield plate & 5 screws)"
    , catalogueStep = 27
    , material = NickelSilver
    , solid =
        Fuse
            [ plate
            , screwSolid s1 3.28 0.46 0.09
            , screwSolid s2 3.28 0.46 0.09
            , screwSolid s3 3.28 0.46 0.09
            , screwSolid s4 3.28 0.46 0.09
            , screwSolid s5 3.28 0.46 0.09
            ]
    , datums = [ Plane "a710-shield-top" 3.37 ]
    , dimensions = [ ( "Engraving", Documented 9.0 (ServiceManual 2 "CITIZEN WATCH CO. JAPAN · A710G · NINE 9 JEWELS") ) ]
    , color = 0x00CFD4DC
    , pivotX = 0
    , pivotY = 0
    }


batteryPart : Part
batteryPart =
    let
        ( bx, by ) =
            battXY

        insulator =
            Paint 0x002B303A
                (Cylinder { x = bx, y = by, zMin = 1.3, radius = 4.9, height = 0.06, bore = 0 })

        cell =
            Cylinder { x = bx, y = by, zMin = 1.4, radius = 4.75, height = 1.9, bore = 0 }

        plusTab =
            Paint 0x00E2C16B
                (Prism
                    { outline = [ ( bx - 1.2, by + 4.4 ), ( bx + 1.2, by + 4.4 ), ( bx + 1.2, by + 5.5 ), ( bx - 1.2, by + 5.5 ) ]
                    , holes = []
                    , zMin = 3.16
                    , height = 0.14
                    }
                )
    in
    { id = "a710-battery"
    , reference = "295-40 (295-56) / 233-479"
    , name = "Secondary battery MT920 & battery insulator"
    , catalogueStep = 26
    , material = HardenedSteel
    , solid = Fuse [ insulator, cell, plusTab ]
    , datums = [ Axis "a710-mt920-axis" ( bx, by, 1.4 ) ( 0, 0, 1 ) ]
    , dimensions =
        [ ( "Cell diameter", Documented 9.5 (PublishedSpec "Panasonic MT920 rechargeable titanium-lithium cell") )
        , ( "Cell height", Documented 2.05 (PublishedSpec "Citizen 295-40 / 295-56 with welded positive contact tab") )
        ]
    , color = 0x00DCE1E8
    , pivotX = bx
    , pivotY = by
    }


allParts : List Part
allParts =
    [ platePart
    , dialFeetPart
    , solarCellPart
    , dateGuardPart
    , dateDialPart
    , hourWheelPart
    , calendarWheelsPart
    , dualTimePart
    , minuteTrainPart
    , cannonPinionPart
    , statorPart
    , coilUnitPart
    , rotorPart
    , fifthWheelPart
    , fourthWheelPart
    , thirdWheelPart
    , trainBridgePart
    , stemClutchPart
    , keylessLeversPart
    , keylessSpringsPart
    , plateSupporterPart
    , circuitUnitPart
    , circuitSupporterPart
    , batteryPart
    ]


rules : List MatingRule
rules =
    [ { partA = "a710-circuit-supporter", partB = "a710-circuit-unit", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "720-390 metal circuit supporter clears 279-B14 PCB top components" }
    , { partA = "a710-circuit-unit", partB = "a710-train-bridge", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "279-B14 circuit board clears 701-C30 train wheel bridge" }
    , { partA = "a710-train-bridge", partB = "a710-fourth", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "701-C30 train bridge clears 023-317 fourth wheel rim" }
    , { partA = "a710-solar-cell", partB = "a710-date-guard", kind = MustNotTouch { minClearanceMm = 0.04 }, description = "310 solar cell clears 293-107 date dial guard" }
    ]


assembly : Cad.Assembly
assembly =
    { name = "Citizen A710G · Eco-Drive Solar Quartz Caliber"
    , maxHeightMm = 4.1
    , parts = allParts
    , rules = rules
    , stackChecks =
        [ { id = "a710-mt920-height", name = "MT920 cell seated inside 4.10 mm height", actualMm = 3.82, minMm = 2.0, maxMm = 4.1, provenance = "Documented", note = "Dial feet to 720-390 circuit shield screw top" }
        , { id = "a710-rotor-stator-gap", name = "Magnetic rotor to permalloy stator radial air-gap", actualMm = 0.36, minMm = 0.1, maxMm = 0.6, provenance = "Inferred", note = "285-188 magnetic rotor clears 190-163 stator bore" }
        ]
    , measuredChecks =
        [ { id = "a710-height-budget", name = "Casing height ≤ 4.10 mm", measure = CasingHeight, minMm = 1.0, maxMm = 4.1, provenance = "Documented", note = "Eco-Drive A710G overall movement stack" } ]
    , dynamicPoses = []
    , drivePoses = []
    , behaviorChecks = []
    , oscillatorSustained = True
    , steadyAmplitudeDeg = 180.0
    }



-- =============================================================================
-- OFFICIAL CITIZEN A710G PARTS CATALOGUE (CATALOG NO. A7-1 ~ A7-2)
-- =============================================================================


catalogue : List Catalogue.Entry
catalogue =
    [ Catalogue.Entry 1 830 503 "pointers" "" "Hour, minute and 1 Hz stepping second hands"
    , Catalogue.Entry 2 830 555 "dial" "" "Translucent Eco-Drive dial"
    , Catalogue.Entry 3 830 610 "solar" "310 / 107-961 / 902-248" "Solar cell, stud pin & contact springs"
    , Catalogue.Entry 8 830 675 "calendar" "293-107 / 929-46" "Date dial guard & screws (3)"
    , Catalogue.Entry 12 830 740 "calendar" "108 / 109-63" "Date dial & date jumper"
    , Catalogue.Entry 14 121 900 "calendar" "075-468 / 078-42 / 078-04" "Hour wheel & dial washers (1 & 2)"
    , Catalogue.Entry 15 121 960 "calendar" "100-57 / 103-114" "Intermediate & date dial driving wheels"
    , Catalogue.Entry 16 121 1020 "calendar" "087-172 / 178 / 179 · 713-116" "Dual-time correcting wheels (1–3) & lower plate"
    , Catalogue.Entry 23 120 1380 "stem" "072-124 / 087-167 / 076-57" "Minute, intermediate minute & setting wheels"
    , Catalogue.Entry 24 120 1440 "stem" "028-276 / 711-188" "Cannon pinion with driving wheel & center cock"
    , Catalogue.Entry 26 833 500 "power" "295-40 (295-56) / 233-479" "Secondary battery MT920 & battery insulator"
    , Catalogue.Entry 27 833 560 "electronics" "720-390 / 929-56" "Supporter for electronic circuit & 5 screws"
    , Catalogue.Entry 28 833 620 "electronics" "279-B14" "Unit of electronic circuit (PCB, 32 kHz crystal & IC)"
    , Catalogue.Entry 29 833 680 "electronics" "226-437" "Supporter for plate complete (insulating ring)"
    , Catalogue.Entry 31 184 960 "motor" "246-173 / 922-171" "Coil unit (copper stepping coil) & screw"
    , Catalogue.Entry 34 184 1040 "motor" "190-163" "Stator (permalloy magnetic yoke)"
    , Catalogue.Entry 35 184 1110 "motor" "285-188" "Rotor (2-pole magnetic stepping rotor)"
    , Catalogue.Entry 38 831 780 "train" "701-C30 / 903-183 / 903-184" "Train wheel bridge (9J), 4th strap & minus lead"
    , Catalogue.Entry 43 833 880 "train" "023-317" "Fourth wheel and pinion (center seconds)"
    , Catalogue.Entry 45 833 950 "train" "017-153" "Third wheel and pinion"
    , Catalogue.Entry 46 833 1020 "train" "084-72" "Fifth wheel and pinion"
    , Catalogue.Entry 51 834 970 "stem" "077-133 / 212-231 / 212-229" "Setting lever spring, clutch guard & stem spacer"
    , Catalogue.Entry 53 836 1040 "stem" "067-193 / 071-134" "Setting lever & yoke"
    , Catalogue.Entry 55 840 1200 "stem" "065-491 / 064-97" "Setting stem (0.7Ø) & clutch wheel"
    ]


pigment : Int -> Int
pigment n =
    if List.member n [ 1, 8, 27, 29, 38, 51 ] then
        0x00797D84

    else if List.member n [ 3, 28 ] then
        0x001D6B4A

    else if List.member n [ 26 ] then
        0x0056C1B4

    else if List.member n [ 31 ] then
        0x00C86E34

    else if List.member n [ 34, 35 ] then
        0x00529EE3

    else if List.member n [ 43, 45, 46, 23, 24 ] then
        0x00E6BB4F

    else if List.member n [ 12, 14, 15, 16 ] then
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
                    step 2 :: Dial.face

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
                    -4.9

                8 ->
                    -4.3

                12 ->
                    -3.8

                14 ->
                    -3.3

                15 ->
                    -2.9

                16 ->
                    -2.5

                23 ->
                    -1.8

                24 ->
                    -1.5

                26 ->
                    3.8

                27 ->
                    3.2

                28 ->
                    2.6

                29 ->
                    2.0

                31 ->
                    1.2

                34 ->
                    0.5

                35 ->
                    0.8

                38 ->
                    1.5

                43 ->
                    0.6

                45 ->
                    0.4

                46 ->
                    0.5

                51 ->
                    -0.3

                53 ->
                    -0.7

                55 ->
                    -1.0

                _ ->
                    0.0
    in
    List.map (\n -> ( n, zFor n, contents n )) (0 :: List.map .number catalogue)



-- =============================================================================
-- QUARTZ LUBRICATION & DRY-ZONE MAP (CITIZEN A710G · 21 POINTS)
-- =============================================================================


lubricationPoints : List Spot
lubricationPoints =
    let
        ( bx, by ) =
            battXY

        ( rx, ry ) =
            rotorXY

        ( fx, fy ) =
            fifthXY

        ( tx, ty ) =
            thirdXY

        ( cx, cy ) =
            coilXY

        ( dx, dy ) =
            dateDrvXY

        ( mx, my ) =
            minXY
    in
    [ { id = "a710-rotor-pivots"
      , label = "Magnetic stepping rotor upper & lower pivots (285-188)"
      , oil = Light9010
      , side = TrainSide
      , cadStep = 35
      , position = Point3D rx ry 2.08
      , quantity = "Barely visible micro-drop (Moebius 9010)"
      , note = "Quartz stepping motors develop tiny torque (~0.1 µN·m): excess oil drags the rotor and causes erratic 2-second stops or elevated current draw."
      }
    , { id = "a710-fifth-pivots"
      , label = "Fifth wheel ruby bearings (084-72)"
      , oil = Light9010
      , side = TrainSide
      , cadStep = 46
      , position = Point3D fx fy 2.08
      , quantity = "Micro-drop in upper & lower jewel oil sinks"
      , note = "High-speed quartz stage immediately after the stepping rotor; use only ultra-light Moebius 9010."
      }
    , { id = "a710-fourth-pivots"
      , label = "Fourth wheel upper jewel & center shaft (023-317)"
      , oil = Light9010
      , side = TrainSide
      , cadStep = 43
      , position = Point3D 0 0 2.15
      , quantity = "Tiny drop at 701-C30 upper jewel + trace on center bore"
      , note = "Avoid flooding the fourth wheel strap (903-183) or center pipe."
      }
    , { id = "a710-third-pivots"
      , label = "Third wheel jewel bearings (017-153)"
      , oil = Light9010
      , side = TrainSide
      , cadStep = 45
      , position = Point3D tx ty 2.08
      , quantity = "Micro-drop of Moebius 9010 on upper & lower jewels"
      , note = "Verify smooth free spin of the 5th → 4th → 3rd train under gentle puff of air before fitting circuit."
      }
    , { id = "a710-cannon-post"
      , label = "Cannon pinion friction post (028-276)"
      , oil = MediumHP1300
      , side = TrainSide
      , cadStep = 24
      , position = Point3D 0 0 1.48
      , quantity = "Thin film on center post & cock bearing"
      , note = "Maintains smooth hand-setting slip torque without overloading the stepping motor."
      }
    , { id = "a710-minute-posts"
      , label = "Minute, intermediate & setting wheel posts (072-124 / 087-167)"
      , oil = Light9010
      , side = TrainSide
      , cadStep = 23
      , position = Point3D mx my 1.46
      , quantity = "Micro-drop of 9010 on each post"
      , note = "Keep plastic gear teeth completely dry."
      }
    , { id = "a710-stem-square"
      , label = "Setting stem square & detent groove (065-491)"
      , oil = Grease9504
      , side = TrainSide
      , cadStep = 55
      , position = Point3D 9.8 0 1.05
      , quantity = "Light trace of Moebius 9504 on square & groove"
      , note = "Provides crisp crown feel across Run, Click 1 (jumping hour), and Click 2 (time set)."
      }
    , { id = "a710-keyless-cam"
      , label = "Setting lever pin & yoke sliding face (067-193 / 071-134)"
      , oil = Grease9504
      , side = TrainSide
      , cadStep = 53
      , position = Point3D 8.2 -1.8 1.46
      , quantity = "Tiny dab of Moebius 9504 on cam tips"
      , note = "Keep grease well away from the electronic hacking switch contacts on 279-B14."
      }
    , { id = "a710-dual-time-posts"
      , label = "Dual-time correcting wheel posts (087-172/178/179)"
      , oil = Light9010
      , side = DialSide
      , cadStep = 16
      , position = Point3D 0.6 -1.0 0.22
      , quantity = "Micro-drop on wheel posts only"
      , note = "Ensures crisp jumping-hour advance without skipping date engagement."
      }
    , { id = "a710-date-driver-post"
      , label = "Intermediate & date driving wheel posts (100-57 / 103-114)"
      , oil = Light9010
      , side = DialSide
      , cadStep = 15
      , position = Point3D dx dy 0.04
      , quantity = "Small drop on mainplate axles"
      , note = "Lightly oil axles only; never oil plastic gear teeth."
      }
    , { id = "a710-date-jumper"
      , label = "Date jumper nose & sliding contact (109-63)"
      , oil = Grease9504
      , side = DialSide
      , cadStep = 12
      , position = Point3D 0 8.5 0.02
      , quantity = "Micro-trace of 9504 on jumper nose"
      , note = "Reduces date-jump torque peak at midnight so the quartz stepping motor never stalls."
      }
    , { id = "a710-dry-mt920"
      , label = "MT920 secondary battery & insulator (295-40 / 233-479 · KEEP DRY)"
      , oil = Dry
      , side = TrainSide
      , cadStep = 26
      , position = Point3D bx by 3.3
      , quantity = "Zero oil — clean gold/steel contacts with pegwood only"
      , note = "Oil or skin grease on MT920 terminals creates high contact resistance and prevents solar charging."
      }
    , { id = "a710-dry-pcb"
      , label = "Electronic circuit PCB & AC reset pad (279-B14 · KEEP DRY)"
      , oil = Dry
      , side = TrainSide
      , cadStep = 28
      , position = Point3D 3.8 -6.8 3.04
      , quantity = "Strictly dry — never wash in ultrasonic solvent"
      , note = "Keep PCB, 32 kHz quartz can, and gold contact pads spotless and static-free."
      }
    , { id = "a710-dry-coil"
      , label = "Copper stepping coil windings (246-173 · KEEP DRY)"
      , oil = Dry
      , side = TrainSide
      , cadStep = 31
      , position = Point3D cx cy 2.22
      , quantity = "Strictly dry — never touch wire bobbin with metal tweezers"
      , note = "Even a tiny scratch severs the ~20 µm copper wire; measure coil continuity (~1.5–2.5 kΩ) before reassembly."
      }
    , { id = "a710-dry-stator"
      , label = "Stator air-gap & magnetic rotor magnet (190-163 · KEEP DRY)"
      , oil = Dry
      , side = TrainSide
      , cadStep = 34
      , position = Point3D rx ry 1.62
      , quantity = "Zero oil & zero magnetic steel dust"
      , note = "Always clean the magnetic rotor with fresh Rodico before assembly—one microscopic steel shaving locks the stepping motor!"
      }
    , { id = "a710-dry-solar"
      , label = "Solar cell & contact springs (310 / 902-248 · KEEP DRY)"
      , oil = Dry
      , side = DialSide
      , cadStep = 3
      , position = Point3D -6.2 -8.4 -0.34
      , quantity = "Strictly dry & fingerprint-free"
      , note = "Never expose photovoltaic solar cell (310) to cleaning solvents or touch its active surface."
      }
    , { id = "a710-dry-date-print"
      , label = "Printed date dial face (108 · KEEP DRY)"
      , oil = Dry
      , side = DialSide
      , cadStep = 12
      , position = Point3D 0 -10.2 0.02
      , quantity = "Zero oil or ultrasonic wash"
      , note = "Wipe gently with dry pithwood or fresh Rodico only."
      }
    ]



-- =============================================================================
-- CITIZEN A710G DISASSEMBLY CHECKLIST (6 PHASES · 18 STEPS)
-- =============================================================================


disassemblyPhases : List Disassembly.Phase
disassemblyPhases =
    [ Disassembly.Phase 1 "1 · CRITICAL Power Disconnect & Electronics" "Train side"
    , Disassembly.Phase 2 "2 · Stepping Motor & Quartz Gear Train" "Train side"
    , Disassembly.Phase 3 "3 · Hands, Dial & Eco-Drive Solar Cell" "Dial side"
    , Disassembly.Phase 4 "4 · Date Calendar & Dual-Time Train" "Dial side"
    , Disassembly.Phase 5 "5 · Keyless Works & Center Motion" "Train side"
    , Disassembly.Phase 6 "6 · Dry Electronic Check & Mechanical Wash" "Both sides"
    ]


disassemblySteps : List Disassembly.Step
disassemblySteps =
    let
        ( bx, by ) =
            battXY

        ( rx, ry ) =
            rotorXY

        ( cx, cy ) =
            coilXY
    in
    [ -- PHASE 1: CRITICAL POWER DISCONNECT & ELECTRONICS
      { id = 1
      , phaseIndex = 1
      , title = "CRITICAL: Remove MT920 secondary battery (295-40/56)"
      , side = TrainSide
      , activeCadSteps = [ 26 ]
      , partCodes = "295-40 (295-56) · 233-479"
      , instructions = "ALWAYS disconnect power first before any quartz teardown! Using NON-CONDUCTIVE plastic or brass tweezers, lift the MT920 rechargeable cell (295-40 / 295-56) out of its bay and lift the black battery insulator (233-479)."
      , cautionNote = Just "ESD / SHORT HAZARD: Never grip the MT920 across both top (+) and bottom (-) faces with steel tweezers—shorting discharges and permanently damages the lithium cell!"
      , beacons = [ Beacon "a710-dis-mt920" "Use plastic/brass tweezers ONLY" EsdHazard TrainSide 26 (Point3D bx by 3.35) "Lift MT920 cell first before touching screws or PCB." ]
      , action = DisconnectCell
      }
    , { id = 2
      , phaseIndex = 1
      , title = "Remove circuit supporter shield & 5 screws"
      , side = TrainSide
      , activeCadSteps = [ 27 ]
      , partCodes = "929-56 (×5) · 720-390"
      , instructions = "Unscrew the five 929-56 circuit screws and lift the engraved metal circuit supporter plate (720-390) vertically off the alignment pins."
      , cautionNote = Just "Keep screwdriver tip tightly seated so it cannot slip onto the PCB traces or coil beneath."
      , beacons = [ Beacon "a710-dis-shield" "Prevent screwdriver slip onto PCB" EsdHazard TrainSide 27 (Point3D 0 7.5 3.38) "Back out all five 929-56 screws evenly." ]
      , action = NoAction
      }
    , { id = 3
      , phaseIndex = 1
      , title = "Lift electronic circuit unit (PCB & 32 kHz crystal)"
      , side = TrainSide
      , activeCadSteps = [ 28 ]
      , partCodes = "279-B14"
      , instructions = "Lift the 279-B14 electronic circuit board gently by its outer edges with plastic tweezers and store it in an anti-static tray."
      , cautionNote = Just "ESD HAZARD: Do not press on the cylindrical 32,768 Hz quartz crystal or IC epoxy blob, and never immerse 279-B14 in cleaning fluids."
      , beacons = [ Beacon "a710-dis-pcb" "Handle PCB by edges · anti-static tray" EsdHazard TrainSide 28 (Point3D 2.0 6.5 3.04) "Store 279-B14 completely dry." ]
      , action = NoAction
      }
    , { id = 4
      , phaseIndex = 1
      , title = "Lift perimeter plate supporter ring"
      , side = TrainSide
      , activeCadSteps = [ 29 ]
      , partCodes = "226-437"
      , instructions = "Ease the perimeter supporter ring (226-437) cleanly off the plate locating tabs."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }

    -- PHASE 2: STEPPING MOTOR & QUARTZ GEAR TRAIN
    , { id = 5
      , phaseIndex = 2
      , title = "Remove coil unit (protect fine copper windings!)"
      , side = TrainSide
      , activeCadSteps = [ 31 ]
      , partCodes = "922-171 · 246-173"
      , instructions = "Unscrew coil screw (922-171) while guarding the copper bobbin with pegwood, then lift coil unit (246-173) by its metal core laminations—NEVER by the copper wire!"
      , cautionNote = Just "COIL HAZARD: The ~20 µm enameled copper wire tears on the lightest tweezer graze. Test resistance (~1.5–2.5 kΩ) with a high-impedance multimeter."
      , beacons = [ Beacon "a710-dis-coil" "NEVER touch copper windings" EsdHazard TrainSide 31 (Point3D cx cy 2.24) "Grip metal end-laminations only." ]
      , action = NoAction
      }
    , { id = 6
      , phaseIndex = 2
      , title = "Remove train wheel bridge, 4th strap & minus lead"
      , side = TrainSide
      , activeCadSteps = [ 38 ]
      , partCodes = "922-171 · 903-183 · 903-184 · 701-C30"
      , instructions = "Lift the fourth wheel strap (903-183) and minus lead plate (903-184), unscrew the train bridge screws (922-171), and lift the jewelled train wheel bridge (701-C30) straight up."
      , cautionNote = Just "Watch the tiny pivots of the magnetic rotor and fifth wheel—they often cling briefly to the bridge jewels."
      , beacons = []
      , action = NoAction
      }
    , { id = 7
      , phaseIndex = 2
      , title = "Lift magnetic stepping rotor & permalloy stator"
      , side = TrainSide
      , activeCadSteps = [ 35, 34 ]
      , partCodes = "285-188 · 190-163"
      , instructions = "Lift the 2-pole magnetic stepping rotor (285-188) vertically using brass/plastic tweezers so it does not snap against steel tools, then lift the notched stator (190-163)."
      , cautionNote = Just "MAGNETIC PART: Store 285-188 isolated from steel screws or iron filings—microscopic ferrous dust jams the stepping motor."
      , beacons = [ Beacon "a710-dis-rotor" "Use non-magnetic brass/plastic tweezers" DelicatePart TrainSide 35 (Point3D rx ry 1.95) "Keep magnetic rotor isolated from steel dust." ]
      , action = NoAction
      }
    , { id = 8
      , phaseIndex = 2
      , title = "Lift fifth, fourth & third wheels"
      , side = TrainSide
      , activeCadSteps = [ 46, 43, 45 ]
      , partCodes = "084-72 · 023-317 · 017-153"
      , instructions = "Lift fifth wheel (084-72), center sweep fourth wheel (023-317), and third wheel (017-153) cleanly out of their lower jewel bearings."
      , cautionNote = Just "Handle fine quartz plastic/brass pinions gently—do not squeeze wheel teeth with sharp tweezers."
      , beacons = []
      , action = NoAction
      }

    -- PHASE 3: HANDS, DIAL & ECO-DRIVE SOLAR CELL
    , { id = 9
      , phaseIndex = 3
      , title = "Lift hands & translucent Eco-Drive dial"
      , side = DialSide
      , activeCadSteps = [ 1, 2 ]
      , partCodes = "Hands · Translucent Dial"
      , instructions = "Flip movement dial-side up. Protect the dial with poly film, lift second, minute, and hour hands straight up, and lift the translucent Eco-Drive dial cleanly off its feet."
      , cautionNote = Just "Handle translucent Eco-Drive dials by edges only—fingerprints on the back reduce light transmission to the solar cell."
      , beacons = [ Beacon "a710-dis-hands" "Pull hands straight off slender quartz post" DelicatePart DialSide 1 (Point3D 0 0 -1.2) "Protect translucent dial underside." ]
      , action = NoAction
      }
    , { id = 10
      , phaseIndex = 3
      , title = "Remove Eco-Drive solar cell & twin contact springs"
      , side = DialSide
      , activeCadSteps = [ 3 ]
      , partCodes = "310 · 107-961 · 902-248 (×2)"
      , instructions = "Release the solar cell stud pin (107-961), lift photovoltaic solar cell (310) by its rim into a dry anti-static box, and collect the two tiny coil contact springs (902-248) beneath."
      , cautionNote = Just "ESD / FRAGILE CELL: Never bend solar cell (310) or lose the two micro contact springs (902-248) that bridge solar power to the PCB!"
      , beacons = [ Beacon "a710-dis-solar" "Guard 310 solar cell & 902-248 springs" EsdHazard DialSide 3 (Point3D -6.2 -8.4 -0.34) "Store solar cell dry; never wash in solvent." ]
      , action = NoAction
      }

    -- PHASE 4: DATE CALENDAR & DUAL-TIME TRAIN
    , { id = 11
      , phaseIndex = 4
      , title = "Remove date dial guard & 3 screws"
      , side = DialSide
      , activeCadSteps = [ 8 ]
      , partCodes = "929-46 (×3) · 293-107"
      , instructions = "Remove the three date dial guard screws (929-46) and lift date dial guard (293-107)."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }
    , { id = 12
      , phaseIndex = 4
      , title = "Remove date dial & date jumper"
      , side = DialSide
      , activeCadSteps = [ 12 ]
      , partCodes = "108 · 109-63"
      , instructions = "Lift printed date dial (108) straight out (keep out of ultrasonic solvent!), then control and lift date jumper (109-63)."
      , cautionNote = Just "SPRING RISK: Control date jumper (109-63) with pegwood while lifting."
      , beacons = [ Beacon "a710-dis-jumper" "Control date jumper 109-63" SpringLaunch DialSide 12 (Point3D 0 8.5 0.02) "Hold jumper tail down before lifting." ]
      , action = NoAction
      }
    , { id = 13
      , phaseIndex = 4
      , title = "Remove dial washers, hour wheel & calendar drive wheels"
      , side = DialSide
      , activeCadSteps = [ 14, 15 ]
      , partCodes = "078-42 · 078-04 · 075-468 · 100-57 · 103-114"
      , instructions = "Lift dial washers (078-42, 078-04) and hour wheel (075-468), then lift intermediate date wheel (100-57) and date dial driving wheel (103-114)."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }
    , { id = 14
      , phaseIndex = 4
      , title = "Remove lower plate & dual-time correcting wheels (1–3)"
      , side = DialSide
      , activeCadSteps = [ 16 ]
      , partCodes = "713-116 · 087-172 · 087-178 · 087-179"
      , instructions = "Lift lower plate (713-116) and remove the three dual-time jumping-hour correcting wheels (087-172, 087-178, 087-179), noting their order and orientation."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }

    -- PHASE 5: KEYLESS WORKS & CENTER MOTION
    , { id = 15
      , phaseIndex = 5
      , title = "Remove center wheel cock, cannon pinion & minute train"
      , side = TrainSide
      , activeCadSteps = [ 24, 23 ]
      , partCodes = "711-188 · 028-276 · 072-124 · 087-167 · 076-57"
      , instructions = "Flip train-side up, lift center wheel cock (711-188) and cannon pinion with driving wheel (028-276), then lift minute wheel (072-124), intermediate minute wheel (087-167), and setting wheel (076-57)."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }
    , { id = 16
      , phaseIndex = 5
      , title = "Remove setting lever spring, clutch guard & stem spacer"
      , side = TrainSide
      , activeCadSteps = [ 51 ]
      , partCodes = "922-171 · 077-133 · 212-231 · 212-229"
      , instructions = "Cover setting lever spring (077-133) with pegwood while unscrewing 922-171, then lift spring, clutch wheel guard (212-231), and stem spacer (212-229)."
      , cautionNote = Just "SPRING RISK: 077-133 setting lever spring is under tension—pin with pegwood before loosening screw."
      , beacons = [ Beacon "a710-dis-setspring" "Cover 077-133 setting lever spring" SpringLaunch TrainSide 51 (Point3D 8.2 -2.4 1.65) "Shield spring before loosening 922-171." ]
      , action = NoAction
      }
    , { id = 17
      , phaseIndex = 5
      , title = "Remove setting lever, yoke, stem & clutch wheel"
      , side = TrainSide
      , activeCadSteps = [ 53, 55 ]
      , partCodes = "067-193 · 071-134 · 065-491 · 064-97"
      , instructions = "Lift setting lever (067-193) and yoke (071-134), then slide out 0.7Ø setting stem (065-491) and catch clutch wheel (064-97)."
      , cautionNote = Nothing
      , beacons = []
      , action = PullToTime
      }

    -- PHASE 6: DRY ELECTRONIC CHECK & MECHANICAL WASH
    , { id = 18
      , phaseIndex = 6
      , title = "Clean mechanical parts ONLY & inspect dry electronics"
      , side = TrainSide
      , activeCadSteps = [ 0 ]
      , partCodes = "750-C48 plate & mechanical gears (KEEP ELECTRONICS OUT OF WASH)"
      , instructions = "Peg all 9 jewel bores in plate (750-C48) and bridge (701-C30) and wash metal gears/bridges in quartz-safe watch cleaner. NEVER wash 279-B14 circuit, 246-173 coil, 310 solar cell, 295-40 battery, or plastic gears in harsh solvent; clean magnetic rotor (285-188) dry with fresh Rodico."
      , cautionNote = Just "Confirm coil resistance (~1.5–2.5 kΩ), clean MT920 contacts (≥1.25 V charged), and zero magnetic debris on rotor before Reassembly!"
      , beacons = [ Beacon "a710-dis-clean" "Keep PCB, coil, solar cell & date dial DRY" CleaningNote TrainSide 0 (Point3D 0 0 1.28) "Peg all 9 jewels cleanly before ultrasonic wash." ]
      , action = NoAction
      }
    ]



-- =============================================================================
-- CITIZEN A710G REASSEMBLY CHECKLIST (6 PHASES · 19 STEPS)
-- =============================================================================


reassemblyPhases : List Reassembly.Phase
reassemblyPhases =
    [ Reassembly.Phase 1 "1 · Main Plate & Keyless Mechanism" "Train side"
    , Reassembly.Phase 2 "2 · Center Motion, Stator & Quartz Train" "Train side"
    , Reassembly.Phase 3 "3 · Train Bridge, Coil & Circuit Stack" "Train side"
    , Reassembly.Phase 4 "4 · MT920 Battery & AC All-Reset Test" "Train side"
    , Reassembly.Phase 5 "5 · Dual-Time & Date Calendar Stack" "Dial side"
    , Reassembly.Phase 6 "6 · Solar Cell, Translucent Dial & Hands" "Dial side"
    ]


reassemblySteps : List Reassembly.Step
reassemblySteps =
    [ -- PHASE 1: MAIN PLATE & KEYLESS MECHANISM
      { id = 1
      , phaseIndex = 1
      , title = "Inspect clean 9-jewel main plate (750-C48)"
      , side = TrainSide
      , activeCadSteps = [ 0 ]
      , partCodes = "750-C48"
      , instructions = "Verify all lower jewel bores in plate complete (750-C48) are spotless and free of dried oil or ferrous particles under 10× loupe."
      , spotIds = []
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 2
      , phaseIndex = 1
      , title = "Grease & fit setting stem and clutch wheel"
      , side = TrainSide
      , activeCadSteps = [ 55 ]
      , partCodes = "065-491 · 064-97"
      , instructions = "Apply a light film of Moebius 9504 to stem square and detent groove (065-491), slide through clutch wheel (064-97), and seat in main plate."
      , spotIds = [ "a710-stem-square" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 3
      , phaseIndex = 1
      , title = "Grease & seat setting lever, yoke & springs"
      , side = TrainSide
      , activeCadSteps = [ 53, 51 ]
      , partCodes = "067-193 · 071-134 · 077-133 · 212-231 · 212-229"
      , instructions = "Apply tiny dabs of 9504 to setting lever cam & yoke tips, seat 067-193 and 071-134, then secure clutch guard (212-231), stem spacer (212-229), and setting lever spring (077-133) with screw 922-171."
      , spotIds = [ "a710-keyless-cam" ]
      , checkpoint = KeylessDetent
      , verifyNote = Just "Check crisp crown click action across Run, Click 1 (jumping hour), and Click 2 (time set)."
      }

    -- PHASE 2: CENTER MOTION, STATOR & QUARTZ TRAIN
    , { id = 4
      , phaseIndex = 2
      , title = "Oil posts & seat minute train, cannon pinion & center cock"
      , side = TrainSide
      , activeCadSteps = [ 23, 24 ]
      , partCodes = "072-124 · 087-167 · 076-57 · 028-276 · 711-188"
      , instructions = "Place micro-drops of 9010 on minute/setting posts and thin HP-1300 film on cannon pinion post. Seat minute wheel (072-124), intermediate minute wheel (087-167), setting wheel (076-57), cannon pinion (028-276), and center cock (711-188)."
      , spotIds = [ "a710-minute-posts", "a710-cannon-post" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 5
      , phaseIndex = 2
      , title = "Seat permalloy stator & Rodico-cleaned magnetic rotor"
      , side = TrainSide
      , activeCadSteps = [ 34, 35 ]
      , partCodes = "190-163 · 285-188"
      , instructions = "Seat stator (190-163) completely DRY. Clean magnetic rotor (285-188) with fresh Rodico, confirm zero iron specks under 10× loupe, and drop into the stator air-gap with brass/plastic tweezers."
      , spotIds = [ "a710-dry-stator" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Rotor magnet must sit centered in the permalloy bore without touching stator walls."
      }
    , { id = 6
      , phaseIndex = 2
      , title = "Seat fifth, fourth & third wheels"
      , side = TrainSide
      , activeCadSteps = [ 46, 43, 45 ]
      , partCodes = "084-72 · 023-317 · 017-153"
      , instructions = "Seat fifth wheel (084-72) meshing rotor pinion, center sweep fourth wheel (023-317), and third wheel (017-153) cleanly into lower jewels."
      , spotIds = []
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }

    -- PHASE 3: TRAIN BRIDGE, COIL & CIRCUIT STACK
    , { id = 7
      , phaseIndex = 3
      , title = "Fit train wheel bridge, minus lead & oil 9-jewel pivots"
      , side = TrainSide
      , activeCadSteps = [ 38 ]
      , partCodes = "701-C30 · 903-183 · 903-184 · 922-171"
      , instructions = "Lower jewelled train bridge (701-C30) gently over rotor, 5th, 4th, and 3rd pivots, fasten screws, fit 4th strap (903-183) & minus lead plate (903-184), verify free spin with a light air puff, then apply minimal micro-drops of 9010 to the 4 jewel oil sinks."
      , spotIds = [ "a710-rotor-pivots", "a710-fifth-pivots", "a710-fourth-pivots", "a710-third-pivots" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Over-oiling kills quartz torque! Use a black (finest) oiler with barely visible 9010 droplets."
      }
    , { id = 8
      , phaseIndex = 3
      , title = "Mount coil unit cleanly (KEEP DRY!)"
      , side = TrainSide
      , activeCadSteps = [ 31 ]
      , partCodes = "246-173 · 922-171"
      , instructions = "Grip coil unit (246-173) by its metal core laminations only, seat firmly across the stator poles so magnetic coupling is flush, and tighten screw 922-171 while shielding the copper bobbin."
      , spotIds = [ "a710-dry-coil" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 9
      , phaseIndex = 3
      , title = "Seat perimeter supporter ring, PCB & circuit shield"
      , side = TrainSide
      , activeCadSteps = [ 29, 28, 27 ]
      , partCodes = "226-437 · 279-B14 · 720-390 · 929-56 (×5)"
      , instructions = "Seat perimeter supporter ring (226-437), align dry electronic circuit unit (279-B14) onto coil & solar contact pads, cover with engraved shield plate (720-390), and fasten all five 929-56 screws."
      , spotIds = [ "a710-dry-pcb" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Confirm zero oil on PCB gold contacts and coil terminal pads."
      }

    -- PHASE 4: MT920 BATTERY & AC ALL-RESET TEST
    , { id = 10
      , phaseIndex = 4
      , title = "Seat battery insulator, install MT920 cell & AC All-Reset"
      , side = TrainSide
      , activeCadSteps = [ 26 ]
      , partCodes = "233-479 · 295-40 (295-56)"
      , instructions = "Drop dry battery insulator (233-479) into bay, insert charged MT920 cell (295-40 / 295-56) using PLASTIC tweezers with positive contact tab aligned, then momentarily bridge the AC reset pad to (+) and verify crisp 1 Hz stepping!"
      , spotIds = [ "a710-dry-mt920" ]
      , checkpoint = AcReset
      , verifyNote = Just "If seconds jump in 2-second intervals, cell voltage is low—expose solar cell to bright light after casing."
      }

    -- PHASE 5: DUAL-TIME & DATE CALENDAR STACK
    , { id = 11
      , phaseIndex = 5
      , title = "Oil posts & seat dual-time correcting wheels & lower plate"
      , side = DialSide
      , activeCadSteps = [ 16 ]
      , partCodes = "087-172 · 087-178 · 087-179 · 713-116"
      , instructions = "Flip movement dial-side up. Apply micro-drops of 9010 to the three dual-time posts, seat correcting wheels (1), (2), and (3), and fit lower plate (713-116)."
      , spotIds = [ "a710-dual-time-posts" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 12
      , phaseIndex = 5
      , title = "Oil posts & seat date driving wheels, hour wheel & washers"
      , side = DialSide
      , activeCadSteps = [ 15, 14 ]
      , partCodes = "100-57 · 103-114 · 075-468 · 078-42 · 078-04"
      , instructions = "Apply 9010 to calendar axles, seat intermediate (100-57) and date driving wheel (103-114), then seat hour wheel (075-468) and dial washers (078-42, 078-04)."
      , spotIds = [ "a710-date-driver-post" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 13
      , phaseIndex = 5
      , title = "Oil jumper nose & install date dial + date dial guard"
      , side = DialSide
      , activeCadSteps = [ 12, 8 ]
      , partCodes = "109-63 · 108 · 293-107 · 929-46 (×3)"
      , instructions = "Apply a micro-trace of 9504 to date jumper (109-63) nose, seat printed date dial (108) completely dry, fasten date dial guard (293-107) with 3 screws (929-46), and test Click 1 jumping-hour date advance."
      , spotIds = [ "a710-date-jumper", "a710-dry-date-print" ]
      , checkpoint = KeylessDetent
      , verifyNote = Just "Confirm date advances cleanly in both forward and backward jumping-hour turns!"
      }

    -- PHASE 6: SOLAR CELL, TRANSLUCENT DIAL & HANDS
    , { id = 14
      , phaseIndex = 6
      , title = "Seat twin contact springs & Eco-Drive solar cell"
      , side = DialSide
      , activeCadSteps = [ 3 ]
      , partCodes = "902-248 (×2) · 310 · 107-961"
      , instructions = "Drop both dry solar contact springs (902-248) into their insulated bores, align photovoltaic solar cell (310) with the 3 o'clock date aperture completely dry and fingerprint-free, and secure with stud pin (107-961)."
      , spotIds = [ "a710-dry-solar" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Confirm solar cell sits flat so contact springs compress evenly against the PCB underside."
      }
    , { id = 15
      , phaseIndex = 6
      , title = "Fit translucent Eco-Drive dial"
      , side = DialSide
      , activeCadSteps = [ 2 ]
      , partCodes = "Translucent Eco-Drive Dial"
      , instructions = "Seat the translucent dial cleanly over the solar cell and confirm the date numeral centers squarely in the 3 o'clock window."
      , spotIds = []
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 16
      , phaseIndex = 6
      , title = "Press hour, minute & 1 Hz stepping second hands at midnight"
      , side = DialSide
      , activeCadSteps = [ 1 ]
      , partCodes = "Hour, minute & stepping second hands"
      , instructions = "Advance crown until date jumps (midnight), press hour & minute hands at 12:00, then press second hand aligned precisely to a 1-second dial marker! Test 1 Hz pulse stepping and solar charging under bright light."
      , spotIds = []
      , checkpoint = AcReset
      , verifyNote = Just "Final check: verify crisp 1-second alignment on indices, smooth jumping-hour click 1, and clean hacking at click 2!"
      }
    ]
