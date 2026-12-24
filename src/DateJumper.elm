module DateJumper exposing (lift, nose, pivot, radius, teeth)

import CalendarIndex as Index
import Geometry exposing (Path, Point, polar, tau)
import Layout


pivot : Point
pivot =
    Layout.dialMm 393 628


radius : Float
radius =
    0.45


pitch =
    tau / 31


tooth i =
    let
        a =
            Layout.stemDirection + (toFloat i + Index.toothLead) * pitch
    in
    { start = polar Index.dateRoot (a - Index.dateFlank * pitch)
    , leading = polar Index.dateTip a
    , trailing = polar Index.dateTip (a + 0.08 * pitch)
    , end = polar Index.dateRoot (a + 0.47 * pitch)
    }


outline t =
    [ t.start, t.leading, t.trailing, t.end ]


teeth : Path
teeth =
    List.concatMap (tooth >> outline) (List.range 0 30)



-- Offset each working flank by the nose radius to find the two-sided seat.


flank ( x, y ) ( a, b ) =
    let
        dx =
            a - x

        dy =
            b - y

        scale =
            radius / sqrt (dx * dx + dy * dy)
    in
    ( ( x - dy * scale, y + dx * scale ), ( dx, dy ) )


nose : Point
nose =
    let
        before =
            tooth 9

        after =
            tooth 10

        ( ( x, y ), ( dx, dy ) ) =
            flank before.trailing before.end

        ( ( u, v ), ( du, dv ) ) =
            flank after.start after.leading

        t =
            ((u - x) * dv - (v - y) * du) / (dx * dv - dy * du)
    in
    ( x + t * dx, y + t * dy )


nearby =
    let
        points =
            List.concatMap (tooth >> outline) [ 8, 9, 10 ]
    in
    List.map2 Tuple.pair points (List.drop 1 points)


inside ( px, py ) ( ( x, y ), ( u, v ) ) =
    let
        dx =
            u - x

        dy =
            v - y

        t =
            clamp 0 1 (((px - x) * dx + (py - y) * dy) / (dx * dx + dy * dy))

        a =
            px - x - t * dx

        b =
            py - y - t * dy
    in
    a * a + b * b < radius * radius


{-| Follow the first clear position as the flank, crest and following flank
pass the jumper. The spring is assumed to maintain preload throughout.
-}
lift : Float -> Float
lift dates =
    let
        fraction =
            dates - toFloat (floor dates)

        a =
            pitch * fraction

        c =
            cos a

        s =
            sin a

        ( x, y ) =
            pivot

        ( u, v ) =
            nose

        search n low high =
            if n == 0 then
                high

            else
                let
                    mid =
                        (low + high) / 2

                    r =
                        x + (u - x) * cos mid - (v - y) * sin mid

                    t =
                        y + (u - x) * sin mid + (v - y) * cos mid

                    local =
                        ( r * c + t * s, t * c - r * s )
                in
                if List.any (inside local) nearby then
                    search (n - 1) mid high

                else
                    search (n - 1) low mid
    in
    if fraction < 1.0e-9 || fraction > 1 - 1.0e-9 then
        0

    else
        search 24 0 0.25
