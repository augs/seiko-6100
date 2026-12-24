module Dynamics exposing (Peak, State, advance, advanceStudy, amplitude, capacity, displace, initial, move, nudge, number, regulate, sample, scaleNano, setAmplitude, step, totalEnergy, tuning, wind)

import Lever
import Mainspring
import Profile exposing (Profile)


{-| Phase space is normalized by the natural angular frequency. Velocity here
is dθ/d(ωt), so kinetic and spring energy share a scale factor Iω².
-}
type alias State =
    { x : Float
    , v : Float
    , half : Int
    , reserve : Float
    , drive : Bool
    , drag : Float
    , stalled : Bool
    , work : Float
    , lost : Float
    , age : Float
    , trim : Float
    , rest : Float
    , entry : Float
    , exit : Float
    , history : List Peak
    }


type alias Peak =
    { arc : Float, work : Float, lost : Float, period : Float, pickup : Float, lift : Float }


initial : State
initial =
    State -Lever.amplitude 0 0 (0.75 * capacity) True 1 False 0 0 0 0 0 0 0 []


regulate trim rest s =
    { s | trim = clamp -90 90 trim, rest = degrees (clamp -2 2 rest), history = [], entry = 0, exit = 0, age = 0 }


speedFactor s =
    1 + s.trim / 86400



-- Power reserve & torque curve derived from first-principles SPRON 100 mainspring physics.


capacity =
    Mainspring.reserveSeconds Mainspring.seiko6100


wind seconds s =
    { s | reserve = clamp 0 capacity (s.reserve + seconds) }



-- S-curved manual-wind mainspring torque curve (Seiko 6100A 0401525, fixed tongue end).


driveFactor seconds =
    Mainspring.driveFactor Mainspring.seiko6100 seconds


quality =
    180


nominalWork =
    Lever.amplitude ^ 2 * pi / (2 * quality)


scaleNano : Profile -> Float
scaleNano p =
    let
        unit =
            p.diameter / 20000

        inner =
            2.965 * unit

        outer =
            3.24 * unit

        height =
            0.24 * p.height / 5940

        mass =
            8250 * pi * (outer ^ 2 - inner ^ 2) * height

        inertia =
            mass * (outer ^ 2 + inner ^ 2) / 2
    in
    1.0e9 * inertia * (pi * toFloat p.rate / 3600) ^ 2



-- A hand-set deflection stores spring energy but imparts no initial velocity.
-- Cross the bank before another tooth can be released.


displace : Float -> State -> State
displace delta state =
    let
        x =
            clamp (degrees -300) (degrees 300) (state.x + delta)

        half =
            if side state.half * x < -Lever.lift / 2 then
                state.half + 1

            else
                state.half
    in
    { state | x = x, half = half, v = 0, stalled = abs x < degrees 31, age = 0, work = 0, lost = 0 }


totalEnergy : State -> Float
totalEnergy s =
    ((s.x - s.rest) ^ 2 + s.v * s.v) / 2


amplitude s =
    sqrt (2 * totalEnergy s)


side n =
    if modBy 2 n == 0 then
        -1

    else
        1


number : State -> Float
number s =
    toFloat s.half + atan2 (abs s.v) (side s.half * s.x) / pi


sample : State -> Lever.Sample
sample s =
    Lever.atAngle s.half s.x



-- Scrubbing sets a phase-space initial condition; live playback integrates it.


move : Float -> State -> State
move beats s =
    let
        half =
            floor beats

        phase =
            (beats - toFloat half) * pi

        a =
            side half * max (degrees 33) (amplitude s)
    in
    { s | x = a * cos phase, v = -a * sin phase, half = half, stalled = False, age = 0, work = 0, lost = 0 }


setAmplitude arc s =
    let
        factor =
            clamp (degrees 31) (degrees 300) arc / max 0.0000001 (amplitude s)
    in
    if s.stalled then
        { s | x = side s.half * clamp (degrees 31) (degrees 300) arc, v = 0, stalled = False, age = 0, work = 0, lost = 0 }

    else
        { s | x = s.x * factor, v = s.v * factor, stalled = False, age = 0, work = 0, lost = 0 }


nudge s =
    move (toFloat s.half) (setAmplitude (degrees 160) s)


tuning drive drag s =
    { s | drive = drive, drag = clamp 0.8 6 drag }



-- Virtual work is torque times wheel displacement while a pallet is engaged.
-- Unlocking costs energy; a freely dropping tooth cannot drive the balance.


transfer direction x =
    if direction * x >= Lever.lift / 2 then
        0

    else if direction * x <= -Lever.lift / 2 then
        nominalWork

    else
        nominalWork * min 1 (Lever.advance direction (Lever.strokeAt direction x) / 10)



-- Split damping around the exact linear spring flow. Integrating work over
-- the swept contact interval avoids skipping the impulse on a slow frame.


integrate : Float -> Float -> Float -> Float -> Float -> State -> State
integrate beatSeconds h c sn decay s =
    let
        direction =
            side s.half

        velocity =
            s.v * decay

        x =
            s.rest + (s.x - s.rest) * c + velocity * sn

        v =
            velocity * c - (s.x - s.rest) * sn

        work =
            if s.drive && s.reserve > 0 then
                driveFactor s.reserve * (transfer direction x - transfer direction s.x)

            else
                0

        magnitude =
            if work == 0 then
                abs v

            else
                sqrt (max 0 (v * v + 2 * work))

        speed =
            if v < 0 then
                -magnitude * decay

            else
                magnitude * decay

        dissipation =
            (1 - decay * decay) * (s.v * s.v + magnitude * magnitude) / 2

        age =
            s.age + h

        -- Resolve the two lift crossings within a substep, independently of frame rate.
        crossing target previous =
            if s.x * direction > target && x * direction <= target then
                s.age + h * (direction * target - s.x) / (x - s.x)

            else
                previous

        entry =
            crossing (Lever.lift / 2) s.entry

        exit =
            crossing (-Lever.lift / 2) s.exit

        total =
            s.work + work

        lost =
            s.lost + dissipation

        turned =
            direction * speed > 0

        cannotClear =
            direction * s.x >= Lever.lift / 2 && direction * x < Lever.lift / 2 && x * x + speed * speed < degrees 31 ^ 2
    in
    if cannotClear then
        { s | x = direction * Lever.lift / 2, v = 0, stalled = True, age = age, lost = s.lost + totalEnergy s - (Lever.lift / 2) ^ 2 / 2 }

    else if turned then
        let
            peak =
                let
                    unit =
                        pi * speedFactor s
                in
                Peak (sqrt ((x - s.rest) ^ 2 + speed * speed)) total lost (age / unit) (entry / unit) ((exit - entry) / unit)

            history =
                if age > 0.98 * pi && entry > 0 && exit > entry then
                    peak :: List.take 63 s.history

                else
                    s.history
        in
        { s | x = x, v = speed, half = s.half + 1, reserve = max 0 (s.reserve - beatSeconds), age = 0, work = 0, lost = 0, entry = 0, exit = 0, history = history }

    else
        { s | x = x, v = speed, age = age, work = total, lost = lost, entry = entry, exit = exit }


limit =
    pi / 1024


run : Int -> Bool -> Float -> State -> State
run rate stretch duration start =
    let
        -- With the spring let down the balance still has to unlock the
        -- pallets on every swing and gets no impulse back.
        unlocking =
            if start.drive && start.reserve <= 0 then
                12

            else
                1

        decay h =
            e ^ (-h * unlocking * start.drag / (2 * quality))

        full =
            integrate (3600 / toFloat rate) limit (cos limit) (sin limit) (decay limit)

        loop remaining s =
            if remaining <= 0 || s.stalled then
                s

            else
                let
                    multiplier =
                        if not stretch then
                            1

                        else
                            let
                                edge =
                                    acos (min 1 (Lever.lift / (2 * amplitude s))) / pi
                            in
                            if abs s.x <= Lever.lift / 2 then
                                (1 - 2 * edge) / 0.66

                            else
                                edge / 0.17

                    h =
                        remaining * multiplier
                in
                if h < limit then
                    integrate (3600 / toFloat rate) h (cos h) (sin h) (decay h) s

                else
                    loop (remaining - limit / multiplier) (full s)
    in
    loop (duration * speedFactor start) start


advance : Int -> Float -> State -> State
advance rate seconds =
    run rate False (pi * toFloat rate / 3600 * seconds)


advanceStudy : Int -> Float -> State -> State
advanceStudy rate seconds =
    run rate True (seconds * 0.24 * pi)


step : Int -> State -> State
step rate =
    run rate False pi
