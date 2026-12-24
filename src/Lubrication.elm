module Lubrication exposing
    ( Filter(..)
    , Oil(..)
    , Point3D
    , Side(..)
    , Spot
    , allOils
    , byId
    , byIdIn
    , colorHex
    , colorInt
    , encodeBeacon
    , filterLabel
    , matchesFilter
    , moebiusName
    , oilsIn
    , seikoName
    , shortLabel
    , spots
    )

{-| Official Seiko 6100A (Cal. 61A 21J) lubrication specification and dry-zone map,
plus reusable lubrication types and helpers shared across all calibers (mechanical
and quartz).

Derived from the Seiko Cal. 61xx factory technical guide (adapted for the
manual-wind time-only 6100A with Diashock and four Diafix cap-jewel settings)
and anchored to the exact Open CASCADE CAD coordinates in millimetres.

-}

import CadFrame exposing (barrelXY, crownXY, escXY, thirdXY, toMm)
import Click
import Json.Encode as E
import Layout


type Oil
    = Light9010
    | MediumHP1300
    | Escapement9415
    | Grease9504
    | Braking8217
    | Dry


type Side
    = TrainSide
    | DialSide


type Filter
    = StepOnly
    | AllSpots
    | OnlyOil Oil


type alias Point3D =
    { x : Float, y : Float, z : Float }


type alias Spot =
    { id : String
    , label : String
    , oil : Oil
    , side : Side
    , cadStep : Int
    , position : Point3D
    , quantity : String
    , note : String
    }


allOils : List Oil
allOils =
    [ Light9010, MediumHP1300, Escapement9415, Grease9504, Braking8217, Dry ]


oilsIn : List Spot -> List Oil
oilsIn list =
    List.filter (\oil -> List.any (\s -> s.oil == oil) list) allOils


shortLabel : Oil -> String
shortLabel oil =
    case oil of
        Light9010 ->
            "9010"

        MediumHP1300 ->
            "HP-1300"

        Escapement9415 ->
            "9415"

        Grease9504 ->
            "9504"

        Braking8217 ->
            "8217"

        Dry ->
            "DRY"


moebiusName : Oil -> String
moebiusName oil =
    case oil of
        Light9010 ->
            "Moebius 9010"

        MediumHP1300 ->
            "Moebius HP-1300"

        Escapement9415 ->
            "Moebius 9415 (or 941)"

        Grease9504 ->
            "Moebius 9504 (or 8200)"

        Braking8217 ->
            "Moebius 8217 (Braking Grease)"

        Dry ->
            "Do Not Oil (Keep Dry)"


seikoName : Oil -> String
seikoName oil =
    case oil of
        Light9010 ->
            "Moebius Synt-A-Lube"

        MediumHP1300 ->
            "Seiko Watch Oil S-4"

        Escapement9415 ->
            "Seiko Ao-2 / Synt-A-Lube"

        Grease9504 ->
            "Moebius Grease Remontoires / S-6"

        Braking8217 ->
            "Kluber P125 / Barrel Wall Braking Grease"

        Dry ->
            "Dry assembly"


colorHex : Oil -> String
colorHex oil =
    case oil of
        Light9010 ->
            "#22d3ee"

        MediumHP1300 ->
            "#f59e0b"

        Escapement9415 ->
            "#ec4899"

        Grease9504 ->
            "#60a5fa"

        Braking8217 ->
            "#84cc16"

        Dry ->
            "#ef4444"


colorInt : Oil -> Int
colorInt oil =
    case oil of
        Light9010 ->
            0x0022D3EE

        MediumHP1300 ->
            0x00F59E0B

        Escapement9415 ->
            0x00EC4899

        Grease9504 ->
            0x0060A5FA

        Braking8217 ->
            0x0084CC16

        Dry ->
            0x00EF4444


filterLabel : Filter -> String
filterLabel f =
    case f of
        StepOnly ->
            "This step"

        AllSpots ->
            "All points"

        OnlyOil oil ->
            shortLabel oil


matchesFilter : List String -> Filter -> Spot -> Bool
matchesFilter stepSpotIds filter spot =
    case filter of
        StepOnly ->
            List.member spot.id stepSpotIds

        AllSpots ->
            True

        OnlyOil oil ->
            spot.oil == oil


encodeBeacon : Spot -> E.Value
encodeBeacon spot =
    E.object
        [ ( "id", E.string spot.id )
        , ( "x", E.float spot.position.x )
        , ( "y", E.float spot.position.y )
        , ( "z", E.float spot.position.z )
        , ( "step", E.string (String.fromInt spot.cadStep) )
        , ( "color", E.int (colorInt spot.oil) )
        , ( "dry", E.bool (spot.oil == Dry) )
        , ( "dir"
          , E.float
                (case spot.side of
                    TrainSide ->
                        1

                    DialSide ->
                        -1
                )
          )
        ]


stemPoint : Float -> Float -> Point3D
stemPoint radius z =
    Point3D (radius * cos Layout.stemDirection) (radius * sin Layout.stemDirection) z


spots : List Spot
spots =
    let
        ( bx, by ) =
            barrelXY

        ( tx, ty ) =
            thirdXY

        ( ex, ey ) =
            escXY

        ( cx, cy ) =
            crownXY

        ( balX, balY ) =
            toMm Layout.balance

        ( minX, minY ) =
            toMm Layout.minute

        ( clickX, clickY ) =
            toMm Click.anchor

        -- Pallet fork pivot matches EscapementSubsystem forkXY (4.722, 0.575 mm)
        ( forkX, forkY ) =
            ( 4.722, 0.575 )
    in
    [ { id = "diashock-lower"
      , label = "Lower Diashock cap jewel (011 210)"
      , oil = Light9010
      , side = DialSide
      , cadStep = 0
      , position = Point3D balX balY 0.28
      , quantity = "Centered droplet (~1/2 cap jewel Ø)"
      , note = "Place droplet on flat side of cleaned 011 210 endstone before seating into 014 365 hole jewel frame and locking 014 317 spring."
      }
    , { id = "diashock-upper"
      , label = "Upper Diashock cap jewel (011 210)"
      , oil = Light9010
      , side = TrainSide
      , cadStep = 29
      , position = Point3D balX balY 3.96
      , quantity = "Centered droplet (~1/2 cap jewel Ø)"
      , note = "Apply on flat face of upper cap jewel after balance cock is seated, then engage the 3-foot Diashock spring."
      }
    , { id = "diafix-third-lower"
      , label = "Lower 3rd-wheel Diafix cap jewel (011 206)"
      , oil = Light9010
      , side = DialSide
      , cadStep = 0
      , position = Point3D tx ty 0.34
      , quantity = "Small droplet (~1/3–1/2 cap jewel Ø)"
      , note = "Oil center of 011 206 cap jewel and secure under brass diamond spring 015 113 on dial side of main plate."
      }
    , { id = "diafix-escape-lower"
      , label = "Lower escape-wheel Diafix cap jewel (011 206)"
      , oil = Light9010
      , side = DialSide
      , cadStep = 0
      , position = Point3D ex ey 0.34
      , quantity = "Small droplet (~1/3–1/2 cap jewel Ø)"
      , note = "Oil center of 011 206 cap jewel and secure under brass diamond spring 015 113; keeps high-speed escape pivot lubricated."
      }
    , { id = "diafix-third-upper"
      , label = "Upper 3rd-wheel Diafix cap jewel (011 206)"
      , oil = Light9010
      , side = TrainSide
      , cadStep = 38
      , position = Point3D tx ty 2.66
      , quantity = "Small droplet (~1/3–1/2 cap jewel Ø)"
      , note = "Apply to upper 011 206 cap jewel before locking brass Diafix diamond clip 015 113 in bridge 111 614."
      }
    , { id = "diafix-escape-upper"
      , label = "Upper escape-wheel Diafix cap jewel (011 206)"
      , oil = Light9010
      , side = TrainSide
      , cadStep = 38
      , position = Point3D ex ey 2.64
      , quantity = "Small droplet (~1/3–1/2 cap jewel Ø)"
      , note = "Apply to upper 011 206 cap jewel before locking brass Diafix diamond clip 015 113 in bridge 111 614."
      }
    , { id = "stem-square"
      , label = "Winding stem square & groove (354 615)"
      , oil = Grease9504
      , side = DialSide
      , cadStep = 55
      , position = stemPoint 10.6 0.25
      , quantity = "Thin film on pilot, square & setting groove"
      , note = "Seiko guide: lubricate winding stem and clutch wheel with Moebius Remontoires grease (9504) or S-4 (HP-1300) before seating."
      }
    , { id = "clutch-groove"
      , label = "Clutch wheel groove & Breguet teeth (282 615)"
      , oil = Grease9504
      , side = DialSide
      , cadStep = 56
      , position = stemPoint 8.3 0.25
      , quantity = "Light touch in yoke groove & winding teeth"
      , note = "Reduces wear when pulling to Set Time and smooths CCW Breguet clutch freewheeling."
      }
    , { id = "setting-lever-cam"
      , label = "Setting lever post & cam (383 612)"
      , oil = Grease9504
      , side = DialSide
      , cadStep = 53
      , position = Point3D -7.6 -7.4 0.12
      , quantity = "Light coat on axle and cam nose"
      , note = "Seiko guide: grease setting lever post and contact cam with 9504 (or S-4 / HP-1300) before fitting yoke and spring."
      }
    , { id = "yoke-slot"
      , label = "Yoke pivot & spring contact (384 611)"
      , oil = Grease9504
      , side = DialSide
      , cadStep = 52
      , position = Point3D -5.6 -5.0 0.12
      , quantity = "Trace on pivot and setting-lever cam contact"
      , note = "Ensures crisp In ↔ Time snap without galling the setting lever spring."
      }
    , { id = "minute-wheel-post"
      , label = "Minute wheel post (261 615)"
      , oil = Light9010
      , side = DialSide
      , cadStep = 23
      , position = Point3D minX minY 0.05
      , quantity = "Small drop on main-plate pin"
      , note = "Seiko guide: lubricate minute wheel pin with Moebius Synt-A-Lube (9010). Keep gear teeth dry."
      }
    , { id = "center-lower-jewel"
      , label = "Lower center jewel (011 146)"
      , oil = MediumHP1300
      , side = TrainSide
      , cadStep = 0
      , position = Point3D 0 0 0.65
      , quantity = "Medium drop in oil sink (do not flood bore)"
      , note = "High-torque center wheel lower bearing; use HP-1300 (Seiko S-4)."
      }
    , { id = "center-upper-jewel"
      , label = "Upper center bridge jewel (122 612 · 011 145)"
      , oil = MediumHP1300
      , side = TrainSide
      , cadStep = 48
      , position = Point3D 0 0 1.54
      , quantity = "Medium drop in upper oil sink"
      , note = "Lubricate after screwing down 122 612 center bridge; avoid wicking oil into the hollow sweep-seconds bore."
      }
    , { id = "cannon-pinion-post"
      , label = "Cannon pinion friction post (225 612)"
      , oil = Grease9504
      , side = DialSide
      , cadStep = 24
      , position = Point3D 0 0 -0.35
      , quantity = "Thin wipe on center-wheel post before pressing"
      , note = "Seiko guide: lubricate center wheel post with Remontoires grease (9504) or S-4 (HP-1300) for smooth hand-setting slip torque."
      }
    , { id = "barrel-mainspring"
      , label = "Mainspring 0401525 coils & drum floor"
      , oil = Grease9504
      , side = TrainSide
      , cadStep = 44
      , position = Point3D (bx + 2.5) by 1.55
      , quantity = "3 tiny radial dabs on barrel floor & lid (no braking grease!)"
      , note = "6100A uses a fixed tongue-end manual-wind mainspring (0401525) — never use automatic braking grease (8217). Light 8200/9504 only."
      }
    , { id = "barrel-arbor-upper"
      , label = "Barrel arbor journals (213 617)"
      , oil = MediumHP1300
      , side = TrainSide
      , cadStep = 44
      , position = Point3D bx by 2.45
      , quantity = "Light ring on upper & lower arbor shoulders"
      , note = "Seiko guide: lubricate barrel arbor with watch oil S-4 (HP-1300) or light Remontoires grease before seating barrel."
      }
    , { id = "fourth-shaft"
      , label = "Fourth-wheel sweep shaft (241 613)"
      , oil = Light9010
      , side = TrainSide
      , cadStep = 43
      , position = Point3D 0 0 2.15
      , quantity = "Microscopic wipe on upper journal"
      , note = "Seiko guide: lubricate sweep second wheel lightly with Synt-A-Lube (9010) before threading through the hollow center arbor."
      }
    , { id = "fourth-upper-ruby"
      , label = "Upper fourth-wheel ruby (011 306 on 111 614)"
      , oil = Light9010
      , side = TrainSide
      , cadStep = 38
      , position = Point3D 0 0 2.6
      , quantity = "Small droplet in jewel sink"
      , note = "Oil from train-bridge top after bridge 111 614 is screwed down and train spins freely."
      }
    , { id = "click-abutment"
      , label = "Click spring abutment (382 612)"
      , oil = Grease9504
      , side = TrainSide
      , cadStep = 42
      , position = Point3D clickX clickY 2.82
      , quantity = "Micro-trace on sliding shoulder"
      , note = "Prevents click galling against the main-plate landing while keeping ratchet teeth dry."
      }
    , { id = "crown-wheel-boss"
      , label = "Captive 34T crown-wheel boss (111 614)"
      , oil = MediumHP1300
      , side = TrainSide
      , cadStep = 39
      , position = Point3D cx cy 2.96
      , quantity = "2 small drops under crown wheel & on retaining boss"
      , note = "High-load manual winding bearing; lubricate with HP-1300 (S-4) without contaminating the gear teeth."
      }
    , { id = "pallet-stones"
      , label = "Pallet fork exit stone impulse face (301 611)"
      , oil = Escapement9415
      , side = TrainSide
      , cadStep = 34
      , position = Point3D (ex + 0.55 * (forkX - ex)) (ey + 0.55 * (forkY - ey)) 1.05
      , quantity = "Tiny smear on exit stone every 3rd escape tooth"
      , note = "Seat pallet & cock first, wind 2–3 turns, then apply Moebius 9415 through the escape impulse window every 3rd tooth (5 passes total)."
      }
    , { id = "dry-pallet-pivots"
      , label = "Pallet fork pivots (301 611 · KEEP DRY)"
      , oil = Dry
      , side = TrainSide
      , cadStep = 34
      , position = Point3D forkX forkY 1.68
      , quantity = "Zero oil — assemble completely dry"
      , note = "Never oil pallet fork upper or lower pivots; oil viscosity drags the high-acceleration pallet snap and drops amplitude."
      }
    , { id = "dry-roller-jewel"
      , label = "Impulse roller jewel & hairspring (331 610 · KEEP DRY)"
      , oil = Dry
      , side = TrainSide
      , cadStep = 31
      , position = Point3D balX balY 2.95
      , quantity = "Zero oil — keep strictly oil-free"
      , note = "Never oil the ruby impulse pin, pallet fork horn slot, or hairspring coils — even a trace causes coil sticking and rate errors."
      }
    , { id = "dry-wheel-teeth"
      , label = "Going-train & pinion teeth (KEEP DRY)"
      , oil = Dry
      , side = TrainSide
      , cadStep = 45
      , position = Point3D (tx + 1.4) (ty + 1.1) 1.88
      , quantity = "Zero oil on gear teeth or pinion leaves"
      , note = "Going-train cycloidal profiles run strictly dry; oil on teeth traps dust and slows torque transmission."
      }
    ]


byIdIn : List Spot -> String -> Maybe Spot
byIdIn list target =
    list
        |> List.filter (\s -> s.id == target)
        |> List.head


byId : String -> Maybe Spot
byId =
    byIdIn spots
