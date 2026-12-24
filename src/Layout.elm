module Layout exposing (automatic, back, balance, balanceSteady, barrel, calendar, crownWheel, dateWheel, dialMm, difference, escape, minute, orientation, pawlTeeth, reduction, stemDirection, third)

-- Registered to the pivot centers of the 17jewels 7009A photographs.
-- The photos have the stem at 9 o'clock on the back, the model at 8.


orientation =
    degrees 30


stemDirection =
    -5 * pi / 6


back x y =
    let
        u =
            (x - 398) / 39

        v =
            (405 - y) / 39
    in
    ( u * cos orientation - v * sin orientation, u * sin orientation + v * cos orientation )



-- 800 px dial-side photo; the stem points to the right.


dialMm px py =
    let
        u =
            (px - 395) * 13.7 / 385

        v =
            (py - 398) * 13.7 / 385
    in
    ( u * cos stemDirection - v * sin stemDirection, u * sin stemDirection + v * cos stemDirection )


difference ( x, y ) ( a, b ) =
    ( x - a, y - b )


barrel =
    back 336 214


third =
    back 338 490


escape =
    back 449 492


balance =
    back 605 420


balanceSteady =
    back 420 703


automatic =
    back 413 572


reduction =
    back 234 329


{-| Captive 34T crown wheel pivot on barrel/train bridge (111 614), placed at
exact 34:52 pitch center distance (7.191 mm) from the barrel arbor toward the
winding stem axis.
-}
crownWheel =
    let
        ( bx, by ) =
            barrel

        d =
            7.191 / 1.37

        a =
            degrees -105
    in
    ( bx + d * cos a, by + d * sin a )


minute =
    back 306 405


calendar =
    back 403 299


dateWheel =
    back 524 298


pawlTeeth =
    120
