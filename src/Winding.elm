module Winding exposing (State, active, advanceWithGravity, eccentric, harvested, initial, kick, rotate, second, spin)

import Geometry exposing (tau)
import Layout
import Train


type alias State =
    { angle : Float, velocity : Float, teeth : Float }


initial : State
initial =
    State 0 0 0


eccentric : State -> Float
eccentric s =
    Train.mesh Train.automatic s.angle



-- Seiko 7009A / 7S26 Magic Lever kinematic stroke:
-- Eccentric throw e = 0.25 units (peak-to-peak stroke = 0.50 units = 0.685 mm) driving
-- the 120-tooth sawtooth rim of 514 002 (pitch = 2π * 2.257 / 120 = 0.1182 units)
-- advances 0.50 / 0.1182 = 4.23 teeth per half-stroke (~4–5 teeth/half-turn per clockmaker.com.au),
-- locking the driving pawl tip to the exact 1:1 linear rim speed of 514 002!


teethPerHalfStroke : Float
teethPerHalfStroke =
    4.23


travel : Float -> Float
travel angle =
    let
        n =
            toFloat (floor (angle / pi))
    in
    teethPerHalfStroke * (n + (1 - cos (angle - n * pi)) / 2)


rotate : Float -> State -> State
rotate delta s =
    let
        next =
            { s | angle = s.angle + delta }
    in
    { next | teeth = s.teeth + abs (travel (eccentric next) - travel (eccentric s)) }


spin : Float -> State -> State
spin velocity s =
    { s | velocity = velocity }


kick : Float -> State -> State
kick dv s =
    { s | velocity = clamp -32 32 (s.velocity + dv) }


{-| In-plane gravitational angular acceleration of the semicircular oscillating weight
(heavy rim centered at `-π/2` when `angle = 0`, so COM unit vector is `(sin θ, -cos θ)`).
-}
gravityAccel : Float -> Float -> Float -> Float
gravityAccel gx gy angle =
    125.0 * (gx * cos angle + gy * sin angle)


{-| Static/kinetic Coulomb resistance from the 5-ball bearing, Magic Lever pawl
sliding friction, and mainspring winding load (~19° breakaway angle).
-}
coulombFriction : Float
coulombFriction =
    42.0


active : Float -> Float -> State -> Bool
active gx gy s =
    abs s.velocity > 0.02 || abs (gravityAccel gx gy s.angle) > coulombFriction


{-| Realistic damped pendulum integration with Coulomb dry friction + viscous
pawl/bearing drag so the oscillating weight feels mechanically loaded and settles
deliberately instead of swinging like a frictionless toy.
-}
advanceWithGravity : Float -> Float -> Float -> State -> State
advanceWithGravity gx gy dt s =
    if not (active gx gy s) then
        if s.velocity /= 0 then
            { s | velocity = 0 }

        else
            s

    else
        let
            subDt =
                min 0.05 dt / 4

            drag =
                4.6

            substep _ cur =
                let
                    gAlpha =
                        gravityAccel gx gy cur.angle

                    -- Static friction holds when nearly at rest and gravity torque < coulomb threshold
                    netAlpha =
                        if abs cur.velocity < 0.04 then
                            if abs gAlpha <= coulombFriction then
                                0

                            else if gAlpha > 0 then
                                gAlpha - coulombFriction

                            else
                                gAlpha + coulombFriction

                        else if cur.velocity > 0 then
                            gAlpha - coulombFriction

                        else
                            gAlpha + coulombFriction

                    vRaw =
                        (cur.velocity + netAlpha * subDt) * e ^ (-drag * subDt)

                    -- Prevent Coulomb friction from reversing velocity through zero in one step
                    vNext =
                        if cur.velocity * vRaw < 0 && abs gAlpha <= coulombFriction then
                            0

                        else
                            vRaw
                in
                rotate (vNext * subDt) { cur | velocity = vNext }

            after =
                List.foldl substep s [ 1, 2, 3, 4 ]
        in
        if abs after.velocity < 0.02 && abs (gravityAccel gx gy after.angle) <= coulombFriction then
            { after | velocity = 0 }

        else
            after


second : State -> Float
second s =
    s.teeth * tau / toFloat Layout.pawlTeeth



-- One barrel turn drives the center wheel through the barrel/pinion ratio.


harvested : State -> State -> Float
harvested before after =
    let
        turns =
            (after.teeth - before.teeth) / toFloat Layout.pawlTeeth * toFloat Train.winding.wheel / toFloat Train.winding.pinion
    in
    3600 * turns * toFloat Train.barrel.wheel / toFloat Train.barrel.pinion
