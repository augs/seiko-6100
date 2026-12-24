module Winding exposing (State, crownToRatchetRatio, harvested, initial, ratchet, wind, windRatchet)

import Geometry exposing (tau)
import Train


{-| Manual-wind kinematics for the Seiko 6100A (Cal. 61A).

Turning the crown clockwise in the In position drives the winding pinion
(283 612) -> captive 34T crown wheel (on barrel bridge 111 614) -> 52T ratchet
wheel (285 613), while the click spring (382 612) prevents unwind. Turning the
crown counterclockwise disengages the Breguet teeth of the clutch wheel and
freewheels without advancing the ratchet.

-}
type alias State =
    { crownAngle : Float
    , ratchetAngle : Float
    }


initial : State
initial =
    State 0 0


{-| Verified 61A crown-to-ratchet ratio: 34T captive crown wheel driving the
52T ratchet wheel (285 613).
-}
crownToRatchetRatio : Float
crownToRatchetRatio =
    34.0 / 52.0


{-| Wind the crown by `delta` radians. Positive (clockwise) turns advance the
ratchet wheel through the 34:52 ratio; negative (counterclockwise) turns
freewheel on the Breguet clutch teeth.
-}
wind : Float -> State -> State
wind delta s =
    let
        ratchetDelta =
            if delta > 0 then
                delta * crownToRatchetRatio

            else
                0
    in
    { crownAngle = s.crownAngle + delta
    , ratchetAngle = s.ratchetAngle + ratchetDelta
    }


{-| Advance the ratchet wheel directly by `delta` radians (for click/barrel
studies and manual winding controls).
-}
windRatchet : Float -> State -> State
windRatchet delta s =
    if delta > 0 then
        { crownAngle = s.crownAngle + delta / crownToRatchetRatio
        , ratchetAngle = s.ratchetAngle + delta
        }

    else
        s


ratchet : State -> Float
ratchet s =
    s.ratchetAngle


{-| Seconds of power reserve harvested from ratchet rotation between two states.
One barrel turn drives the center wheel through the barrel/pinion ratio.
-}
harvested : State -> State -> Float
harvested before after =
    let
        turns =
            max 0 (after.ratchetAngle - before.ratchetAngle) / tau
    in
    3600 * turns * toFloat Train.barrel.wheel / toFloat Train.barrel.pinion
