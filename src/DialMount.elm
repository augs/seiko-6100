module DialMount exposing (bores, cams, feet, holdingRing, locations, parts, plateDialFaceCuts, radius, ringCuts, rules)

import Cad exposing (..)
import CadFrame exposing (toMm)
import Geometry exposing (Point, polar, tau)
import Layout
import Machining



-- Register the two pairs of holes on the uncovered plate. Constrain the
-- opposite mounting to half a turn rather than copying photographic skew.


type alias Mount =
    { foot : Point, pin : Point }


locations : List Mount
locations =
    let
        station sign x y =
            let
                ( u, v ) =
                    Layout.back x y
            in
            ( sign * 1.37 * u, sign * 1.37 * v )
    in
    List.map (\sign -> Mount (station sign 120 154) (station sign 148 140)) [ 1, -1 ]


radius =
    0.22


seat =
    0.91


headRadius =
    0.75


bore ( x, y ) r z h =
    Cylinder { x = x, y = y, zMin = z, radius = r, height = h, bore = 0 }


bores : List Solid
bores =
    List.concatMap
        (\m ->
            [ bore m.foot 0.265 -0.06 1.46
            , bore m.pin 0.26 0.385 0.7
            , bore m.pin 0.92 seat 0.5
            ]
        )
        locations


plateDialFaceCuts : List Solid
plateDialFaceCuts =
    let
        ledges =
            Revolve { x = 0, y = 0, z = 0, profile = [ ( 0, -0.06 ), ( 13.52, -0.06 ), ( 13.52, 0.05 ), ( 13.486, 0.084 ), ( 12.78, 0.084 ), ( 12.74, 0.124 ), ( 12.74, 0.21 ), ( 12.54, 0.21 ), ( 12.5, 0.25 ), ( 12.5, 0.32 ), ( 8.94, 0.32 ), ( 8.94, 0.25 ), ( 8.9, 0.21 ), ( 8.83, 0.21 ), ( 8.83, 0.29 ), ( 8.79, 0.33 ), ( 8.35, 0.33 ), ( 8.31, 0.29 ), ( 8.31, 0.21 ), ( 0, 0.21 ) ] }
    in
    ledges
        :: Machining.dialSeat (toMm Layout.balance) 0.21 1.24 1.52
        :: bores


ringCuts =
    List.map (\m -> bore m.foot 0.28 -0.01 0.1) locations


holdingRing : Part
holdingRing =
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
            Cut (Prism { outline = outerPts ++ innerPts, holes = [], zMin = 0.0, height = 0.08 }) ringCuts
    in
    { id = "dial-holding-ring"
    , reference = "884 520"
    , name = "Holding ring for dial (notched spacer)"
    , catalogueStep = 3
    , material = NickelSilver
    , solid = solid
    , datums = [ Plane "dial-seating-datum" 0.0 ]
    , dimensions = [ ( "Outer diameter", Documented 26.96 (PublishedSpec "Fits cleanly inside 27.0 mm casing diameter") ) ]
    , color = 0x00C4C9D2
    , pivotX = 0
    , pivotY = 0
    }


axes locate =
    List.indexedMap
        (\i m ->
            let
                ( x, y ) =
                    locate m
            in
            Axis ("mount-" ++ String.fromInt (i + 1)) ( x, y, 0 ) ( 0, 0, 1 )
        )
        locations


feet : Part
feet =
    let
        foot m =
            let
                ( x, y ) =
                    m.foot
            in
            Revolve { x = x, y = y, z = 0, profile = [ ( 0, 0 ), ( radius, 0 ), ( radius, 1.176 ), ( radius - 0.034, 1.21 ), ( 0, 1.21 ) ] }
    in
    { id = "dial-feet"
    , reference = "6100-8000"
    , name = "Brazed dial feet (pair)"
    , catalogueStep = 2
    , material = Brass
    , solid = Fuse (List.map foot locations)
    , datums = axes .foot
    , dimensions = [ ( "Foot diameter", Estimated (2 * radius) "Fits the two rim bores in the train-side plate" ), ( "Projection", Estimated 1.21 "From dial seating datum to chamfered tip" ) ]
    , color = 0x00DFB054
    , pivotX = 0
    , pivotY = 0
    }


cam : Mount -> Solid
cam m =
    let
        ( px, py ) =
            m.pin

        ( u, v ) =
            Layout.difference m.foot m.pin

        -- Offset the slotted head, not the spindle. At lock the head is
        -- tangent to the foot; turning the pin away releases the foot.
        offset =
            sqrt (u * u + v * v) - radius - headRadius

        shaft =
            bore ( 0, 0 ) 0.24 0.42 (seat - 0.42)

        head =
            Machining.bevelRing ( offset, 0 ) seat 0 headRadius 0.3 0.045

        slot =
            Prism { outline = [ ( -0.8, -0.069 ), ( 1, -0.069 ), ( 1, 0.069 ), ( -0.8, 0.069 ) ], holes = [], zMin = 1.052, height = 0.2 }

        centre =
            bore ( 0, 0 ) 0.217 1.007 0.25
    in
    Transform { x = px, y = py, z = 0, rz = atan2 v u, solid = Cut (Fuse [ shaft, head ]) [ slot, centre ] }


cams : Part
cams =
    { id = "eccentric-dial-pins"
    , reference = "013 975"
    , name = "Eccentric dial pins (2 pcs)"
    , catalogueStep = 0
    , material = HardenedSteel
    , solid = Fuse (List.indexedMap (\i m -> Member 0 ("dial-cam-" ++ String.fromInt (i + 1)) (cam m)) locations)
    , datums = axes .pin
    , dimensions = [ ( "Spindle diameter", Estimated 0.48 "Pivot below eccentric head" ), ( "Head diameter", Inferred (2 * headRadius) "Slotted circular retainers beside the dial feet" ) ]
    , color = 0x00D8DDE6
    , pivotX = 0
    , pivotY = 0
    }


parts : List Part
parts =
    [ holdingRing
    , cams
    , feet
    ]


rules : List MatingRule
rules =
    [ MatingRule "main-plate" "eccentric-dial-pins" FixedJoint "Eccentric heads seat against the main plate"
    , MatingRule "main-plate" "dial-feet" (RunningClearance { minMm = 0.035, maxMm = 0.055 }) "Dial feet enter the rim bores"
    , MatingRule "dial-holding-ring" "dial-feet" (RunningClearance { minMm = 0.05, maxMm = 0.07 }) "Spacer passes the two dial feet"
    , MatingRule "dial-holding-ring" "winding-stem" (MustNotTouch { minClearanceMm = 0.2 }) "884 520 stem notch clears 354 615 winding stem"
    , MatingRule "eccentric-dial-pins" "dial-feet" FixedJoint "Lobes bear on the sides of the dial feet at lock"
    , MatingRule "barrel-complete" "eccentric-dial-pins" (MustNotTouch { minClearanceMm = 0.04 }) "Slotted pin head clears barrel teeth"
    , MatingRule "train-bridge" "eccentric-dial-pins" (MustNotTouch { minClearanceMm = 0.04 }) "Bridge clears the pin heads"
    , MatingRule "balance-cock" "eccentric-dial-pins" (MustNotTouch { minClearanceMm = 0.04 }) "Balance cock clears the pin heads"
    ]
