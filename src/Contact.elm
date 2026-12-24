module Contact exposing (advance, contact, leading, pallet, reference, spacing, stone, tooth)

import Geometry exposing (Path, Point, curve, polar, rotatePoint, tau)


{-| All contact calculations are in the fork frame. The compound has 15
teeth. Adjacent pallet actions are separated by two whole pitches and a
half pitch; the next lock is 12° of wheel travel, not a full tooth.
-}
spacing : Float
spacing =
    1.65


reference =
    degrees 216


radius =
    1.47


club =
    degrees 4.8


leadingRadius =
    0.973 * radius


leading =
    polar leadingRadius -club


heel =
    ( radius, 0 )


add ( x, y ) ( a, b ) =
    ( x + a, y + b )


sub ( x, y ) ( a, b ) =
    ( x - a, y - b )


mul m ( x, y ) =
    ( m * x, m * y )


dot ( x, y ) ( a, b ) =
    x * a + y * b


norm p =
    sqrt (dot p p)


unit p =
    mul (1 / norm p) p


angle ( x, y ) =
    atan2 y x


fork side stroke =
    side * degrees 5 * (2 * stroke - 1)


start side =
    degrees (186 - 30 * side)



-- Proportions digitized from the supplied macro. The straight impulse table
-- must not be rounded into the undercut or the following tooth's heel.


tooth : Float -> Path
tooth a =
    let
        p scale deg =
            polar (radius * scale) (degrees deg)

        nose =
            p 0.826 -0.9

        root =
            p 0.754 -5.7

        neck =
            p 0.945 -25.35
    in
    List.reverse <|
        List.map (rotatePoint a)
            ([ heel, leading ]
                ++ curve nose (p 0.778 0.11) (p 0.751 -1.76) root
                ++ List.drop 1 (curve root (p 0.759 -15.23) (p 0.841 -22.12) neck)
                ++ [ p 0.985 -24.21 ]
            )


type alias Stone =
    { locking : Point, discharge : Point, axis : Point, width : Float, length : Float }



-- Establish lock, draw and end of impulse as three construction points.
-- Motion between these points is solved from the two straight faces.


construct side =
    let
        at u travel corner =
            rotatePoint -(fork side u) (add ( spacing, 0 ) (rotatePoint (start side - degrees travel) corner))

        lock =
            at 0.14 -0.22 leading

        discharge =
            at 0.94 10 heel

        axis =
            unit (sub (at 0 0 leading) lock)

        across =
            sub discharge lock
    in
    Stone lock discharge axis (abs (dot (rotatePoint (pi / 2) axis) across)) 0.55


entry =
    construct -1


exit =
    construct 1


stone side =
    if side < 0 then
        entry

    else
        exit


pallet side =
    let
        s =
            stone side

        back =
            add s.locking (mul s.length s.axis)
    in
    [ s.discharge, s.locking, back, add back (mul s.width (rotatePoint (-pi / 2) s.axis)) ]



-- Intersect a flank with the circular path of the opposite working corner.
-- The two roots correspond to the approaching and departing intersections.


intersect sign r origin direction =
    let
        d =
            unit direction

        proj =
            dot d origin

        discriminant =
            r * r - dot origin origin + proj * proj
    in
    add origin (mul (sign * sqrt (max 0 discriminant) - proj) d)


engagement side stroke =
    let
        s =
            stone side

        f =
            fork side stroke

        center =
            polar spacing -f

        lock =
            sub s.locking center

        release =
            sub s.discharge center

        movingOnTooth =
            norm release >= leadingRadius

        ( rubyPoint, wheelPoint ) =
            if stroke < 0.14 then
                ( intersect 1 leadingRadius lock s.axis, leading )

            else if movingOnTooth then
                ( release, intersect 1 (norm release) leading (sub heel leading) )

            else
                ( intersect -1 leadingRadius lock (sub release lock), leading )

        delta =
            start side - f - angle rubyPoint + angle wheelPoint
    in
    { point = add center rubyPoint, travel = atan2 (sin delta) (cos delta) * 360 / tau, onClub = movingOnTooth }


contact side stroke =
    engagement side (min 0.94 stroke)


advance : Float -> Float -> Float
advance side stroke =
    if stroke <= 0 then
        0

    else if stroke < 0.94 then
        (engagement side stroke).travel

    else
        let
            t =
                clamp 0 1 ((stroke - 0.94) / 0.06)
        in
        10 + 0.9 * t + 1.1 * t * t
