module Train exposing (Pair, angles, atRelease, automatic, barrel, calendar, cannon, center, dateWheel, fourth, hour, mesh, moduleSize, motion, pitch, third, winding)

import Geometry exposing (Point, tau)
import Layout
import Lever



-- The wheel counts come from tooth spacing in teardown photos. Hidden
-- pinion counts are inferred from center distances and speed constraints.


type alias Pair =
    { wheel : Int, pinion : Int, offset : Point }


barrel =
    Pair 84 14 (Layout.difference ( 0, 0 ) Layout.barrel)


center =
    Pair 64 10 Layout.third


third =
    Pair 75 8 (Layout.difference ( 0, 0 ) Layout.third)


cannon =
    Pair 16 48 Layout.minute


hour =
    Pair 12 48 (Layout.difference ( 0, 0 ) Layout.minute)


calendar =
    Pair 48 24 Layout.calendar


dateWheel =
    Pair 12 48 (Layout.difference Layout.dateWheel Layout.calendar)


automatic =
    Pair 55 55 Layout.automatic


winding =
    Pair 15 62 (Layout.difference Layout.barrel Layout.reduction)


moduleSize pair =
    2 * (pitch pair).wheel / toFloat pair.wheel


motion : Float -> { cannon : Float, minute : Float, hour : Float, intermediate : Float, dateWheel : Float }
motion seconds =
    let
        input =
            seconds * tau / 3600

        idler =
            mesh cannon input

        hourPosition =
            mesh hour idler

        intermediate =
            mesh calendar hourPosition
    in
    { cannon = input, minute = idler, hour = hourPosition, intermediate = intermediate, dateWheel = mesh dateWheel intermediate }


fourth : Int -> Pair
fourth rate =
    let
        ratio =
            toFloat rate / (60 * 30)

        pinion =
            clamp 7 16 (round (84 / ratio))
    in
    Pair (round (ratio * toFloat pinion)) pinion Layout.escape


pitch : Pair -> { wheel : Float, pinion : Float }
pitch pair =
    let
        ( x, y ) =
            pair.offset

        unit =
            sqrt (x * x + y * y) / toFloat (pair.wheel + pair.pinion)
    in
    { wheel = toFloat pair.wheel * unit, pinion = toFloat pair.pinion * unit }



-- The contacting tooth on one wheel meets a gap on the other.


mesh : Pair -> Float -> Float
mesh pair theta =
    let
        ( x, y ) =
            pair.offset

        line =
            atan2 y x

        phase =
            (line - theta) * toFloat pair.wheel
    in
    line + pi + (phase - pi) / toFloat pair.pinion


angles rate beats =
    atRelease rate (Lever.sample Lever.amplitude beats).release


atRelease rate release =
    let
        elapsed =
            release * 3600 / toFloat rate

        drum =
            -elapsed * tau / 3600 * toFloat barrel.pinion / toFloat barrel.wheel

        minute =
            mesh barrel drum

        intermediate =
            mesh center minute

        second =
            mesh third intermediate

        last =
            fourth rate

        escape =
            if last.wheel * 1800 == last.pinion * rate then
                mesh last second

            else
                -- Preserve beat timing when a nonstandard rate needs a fractional ratio.
                mesh last (mesh third (mesh center (mesh barrel 0))) - release * tau / 30
    in
    { elapsed = elapsed, drum = drum, center = minute, third = intermediate, fourth = second, escape = escape }
