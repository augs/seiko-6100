module DialMount exposing (bores, cams, feet, locations, radius, ringCuts, rules)

import Cad exposing (..)
import Geometry exposing (Point)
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


ringCuts =
    List.map (\m -> bore m.foot 0.28 -0.01 0.1) locations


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
    , reference = "809LR"
    , name = "Brazed dial feet (pair)"
    , catalogueStep = 2
    , material = Brass
    , solid = Fuse (List.map foot locations)
    , datums = axes .foot
    , dimensions = [ ( "Foot diameter", Estimated (2 * radius) "Fits the two rim bores in the train-side plate photo" ), ( "Projection", Estimated 1.21 "From dial seating datum to chamfered tip" ) ]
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
    , dimensions = [ ( "Spindle diameter", Estimated 0.48 "Pivot below eccentric head" ), ( "Head diameter", Inferred (2 * headRadius) "Slotted circular retainers beside the dial feet in the plate photograph" ) ]
    , color = 0x00D8DDE6
    , pivotX = 0
    , pivotY = 0
    }


rules : List MatingRule
rules =
    [ MatingRule "main-plate" "eccentric-dial-pins" FixedJoint "Eccentric heads seat against the main plate"
    , MatingRule "main-plate" "dial-feet" (RunningClearance { minMm = 0.035, maxMm = 0.055 }) "Dial feet enter the rim bores"
    , MatingRule "dial-holding-ring" "dial-feet" (RunningClearance { minMm = 0.05, maxMm = 0.07 }) "Spacer passes the two dial feet"
    , MatingRule "eccentric-dial-pins" "dial-feet" FixedJoint "Lobes bear on the sides of the dial feet at lock"
    , MatingRule "date-dial" "dial-feet" (MustNotTouch { minClearanceMm = 0.2 }) "Calendar ring clears both dial feet"
    , MatingRule "barrel-complete" "eccentric-dial-pins" (MustNotTouch { minClearanceMm = 0.04 }) "Slotted pin head clears barrel teeth"
    , MatingRule "train-bridge" "eccentric-dial-pins" (MustNotTouch { minClearanceMm = 0.04 }) "Bridge clears the pin heads"
    , MatingRule "balance-cock" "eccentric-dial-pins" (MustNotTouch { minClearanceMm = 0.04 }) "Balance cock clears the pin heads"
    ]
