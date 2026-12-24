module CalendarSurvey exposing (corrector, correctorBore, correctorFoot, correctorLip, dateFinger, dateJumper, datePin, dayFinger, dayJumper, dayJumperHead, dayPost, dayShoulder, jumperFloor, jumperPocket, pushCorner, pushShoulder, returnSpring, shortSpring, springAnchor, springContact, springHole, springSeat)

import Geometry exposing (Path, eased, polar, segment, tau)
import Guard
import Layout



-- Register the tray photos on their holes, not the edges of the crop.


register ( u, v ) ( s, t ) ( x, y ) ( a, b ) ( p, q ) =
    let
        dx =
            s - u

        dy =
            t - v

        denom =
            dx * dx + dy * dy

        i =
            ((a - x) * dx + (b - y) * dy) / denom

        j =
            ((b - y) * dx - (a - x) * dy) / denom
    in
    ( x + i * (p - u) - j * (q - v), y + j * (p - u) + i * (q - v) )


dayPoint =
    let
        ( a, b ) =
            Guard.jumperLandmarks
    in
    register ( 164, 186 ) ( 115, 418 ) a b


dayPost =
    dayPoint ( 196, 132 )


dayJumper : Path
dayJumper =
    List.map dayPoint
        (segment ( 112, 151 ) ( 145, 113 ) ( 194, 89 ) ( 234, 85 )
            ++ segment ( 234, 85 ) ( 269, 81 ) ( 272, 132 ) ( 235, 131 )
            ++ [ ( 235, 131 ) ]
        )
        ++ dayJumperHead
        ++ List.map dayPoint
            ([ ( 229, 131 ), ( 219, 134 ), ( 117, 287 ) ]
                ++ segment ( 115, 296 ) ( 111, 345 ) ( 129, 388 ) ( 161, 416 )
                ++ segment ( 161, 416 ) ( 150, 447 ) ( 150, 487 ) ( 114, 468 )
                ++ segment ( 114, 468 ) ( 48, 407 ) ( 31, 297 ) ( 66, 216 )
                ++ segment ( 66, 216 ) ( 106, 211 ) ( 120, 186 ) ( 112, 151 )
            )



-- The traced head overlapped the star in plan. Turned 6° on the arm and
-- set 0.384 mm out, its two edges rest on neighbouring tooth tips.


dayJumperHead : Path
dayJumperHead =
    let
        ( ( ax, ay ), ( bx, by ) ) =
            ( dayPoint ( 201, 268 ), dayPoint ( 195, 266 ) )

        ( jx, jy ) =
            ( (ax + bx) / 2, (ay + by) / 2 )

        ( sx, sy ) =
            polar 0.384 (degrees 300)

        c =
            cos (degrees 6)

        s =
            sin (degrees 6)

        seat ( x, y ) =
            ( jx + c * (x - jx) - s * (y - jy) + sx, jy + s * (x - jx) + c * (y - jy) + sy )
    in
    List.map (dayPoint >> seat) [ ( 201, 268 ), ( 209, 297 ), ( 197, 329 ), ( 168, 319 ), ( 177, 282 ), ( 195, 266 ) ]



-- The wide stamped heel and the working leaf have different widths.


stemFrame ( r, t ) =
    let
        a =
            Layout.stemDirection
    in
    ( r * cos a - t * sin a, r * sin a + t * cos a )


springPoint p =
    register ( 180, 135 ) ( 700, 480 ) ( -10.9, -3.22 ) ( 10.54, -0.48 ) p
        |> stemFrame


springSeat =
    springPoint ( 180, 135 )


springHole =
    springPoint ( 356, 42 )



-- Stem coordinates keep the lower end in the blind seat and the
-- upper end in the small return notch of the stamping.


aroundCorrector ( u, v ) =
    stemFrame ( 153 * 13.7 / 385 + u, -103 * 13.7 / 385 + v )


springAnchor =
    aroundCorrector (polar coilRadius (degrees -70))


springContact =
    aroundCorrector (polar 1.49 (degrees 221.56))



-- The coil lies in the plate recess beneath the corrector. Only the
-- radial leg and its upturned hook reach the notch at the edge.


coilRadius =
    1.05


shortSpring =
    let
        centre =
            Geometry.arc coilRadius (degrees -70) (degrees 210) 90
                ++ List.map (\i -> polar (coilRadius + (1.49 - coilRadius) * toFloat i / 8) (degrees (210 + 11.56 * toFloat i / 8))) (List.range 1 8)

        normal i =
            let
                ( ax, ay ) =
                    Maybe.withDefault ( 0, 0 ) (List.head (List.drop (max 0 (i - 1)) centre))

                ( bx, by ) =
                    Maybe.withDefault ( 0, 0 ) (List.head (List.drop (min (List.length centre - 1) (i + 1)) centre))

                l =
                    sqrt ((bx - ax) ^ 2 + (by - ay) ^ 2)
            in
            ( (ay - by) / l, (bx - ax) / l )

        edge side =
            List.indexedMap
                (\i ( x, y ) ->
                    let
                        ( nx, ny ) =
                            normal i
                    in
                    ( x + side * 0.054 * nx, y + side * 0.054 * ny )
                )
                centre
    in
    List.map aroundCorrector (edge 1 ++ List.reverse (edge -1))


returnSpring =
    List.map springPoint
        ([ ( 84, 232 ), ( 87, 217 ) ]
            ++ segment ( 87, 217 ) ( 125, 130 ) ( 172, 84 ) ( 244, 51 )
            ++ segment ( 244, 51 ) ( 270, 83 ) ( 313, 73 ) ( 303, 26 )
            ++ segment ( 303, 26 ) ( 327, 11 ) ( 362, 11 ) ( 385, 33 )
            ++ segment ( 385, 33 ) ( 541, 20 ) ( 712, 128 ) ( 717, 322 )
            ++ [ ( 717, 322 ), ( 705, 461 ) ]
            ++ segment ( 705, 461 ) ( 743, 496 ) ( 690, 523 ) ( 686, 485 )
            ++ [ ( 686, 485 ), ( 700, 332 ) ]
            ++ segment ( 700, 332 ) ( 706, 169 ) ( 574, 54 ) ( 400, 69 )
            ++ segment ( 400, 69 ) ( 221, 81 ) ( 192, 211 ) ( 145, 287 )
            ++ segment ( 145, 287 ) ( 127, 308 ) ( 92, 302 ) ( 84, 277 )
        )



-- Register the long fold against the guard slot in the released photo.


correctorPoint ( x, y ) =
    register ( 419, 465 ) ( 439, 177 ) ( 0, 0 ) ( -2.314, 2.758 ) ( x, y )


correctorBore =
    0.79


pushCorner =
    correctorPoint ( 439, 177 )


pushShoulder =
    correctorPoint ( 439, 190 )


correctorLip =
    [ correctorPoint ( 335, 198 ), pushCorner, pushShoulder, correctorPoint ( 338, 211 ) ]


correctorFoot =
    List.map correctorPoint [ ( 191, 449 ), ( 203, 437 ), ( 247, 479 ), ( 236, 492 ) ]


corrector =
    List.map correctorPoint
        ([ ( 335, 198 ), ( 439, 177 ), ( 474, 343 ) ]
            ++ segment ( 477, 352 ) ( 486, 385 ) ( 527, 394 ) ( 562, 380 )
            ++ segment ( 562, 380 ) ( 603, 363 ) ( 623, 386 ) ( 623, 419 )
            ++ [ ( 623, 419 ), ( 626, 480 ) ]
            ++ segment ( 626, 480 ) ( 626, 489 ) ( 597, 497 ) ( 578, 499 )
            ++ segment ( 578, 499 ) ( 563, 499 ) ( 561, 469 ) ( 540, 470 )
            ++ segment ( 540, 470 ) ( 506, 471 ) ( 525, 514 ) ( 522, 548 )
            ++ segment ( 522, 548 ) ( 520, 569 ) ( 468, 600 ) ( 429, 599 )
            ++ segment ( 429, 599 ) ( 385, 607 ) ( 318, 574 ) ( 302, 543 )
            ++ segment ( 302, 543 ) ( 288, 518 ) ( 300, 450 ) ( 247, 479 )
            ++ [ ( 247, 479 ), ( 236, 492 ), ( 191, 449 ), ( 203, 437 ) ]
            ++ segment ( 203, 437 ) ( 276, 360 ) ( 320, 373 ) ( 346, 333 )
            ++ segment ( 346, 333 ) ( 366, 301 ) ( 346, 265 ) ( 335, 198 )
        )



-- Common point of tangency of the return tip and the upper pocket wall.


leafSeat =
    ( 312, 550 )


dateJumper ( nx, ny ) =
    let
        -- Broad folded tab measured relative to the hole. Its
        -- shoulders are straight between the short corner blends.
        pad =
            (segment ( 26, 1 ) ( 26, 5 ) ( 23, 7 ) ( 19, 9 )
                ++ [ ( 19, 9 ) ]
                ++ segment ( -6, 20 ) ( -9, 21 ) ( -11, 20 ) ( -13, 18 )
                ++ [ ( -13, 18 ) ]
                ++ segment ( -26, -3 ) ( -29, -8 ) ( -28, -11 ) ( -24, -13 )
                ++ [ ( -24, -13 ) ]
                ++ segment ( -7, -20 ) ( -4, -21.5 ) ( 0, -21.5 ) ( 5, -21 )
                ++ [ ( 5, -21 ) ]
            )
                |> List.map (\( x, y ) -> Layout.dialMm (395 + x) (398 + y))
                |> Geometry.shift nx ny

        registered =
            List.map (\( x, y ) -> Layout.dialMm x y)

        blade =
            segment ( 301, 603.5 ) ( 336, 607 ) ( 372, 611 ) ( 387, 610 )
                ++ segment ( 387, 610 ) ( 395, 607 ) ( 399, 612 ) ( 412, 608 )
                ++ segment ( 412, 608 ) ( 426, 603 ) ( 441, 597 ) ( 456, 592 )
                ++ segment ( 456, 592 ) ( 484, 581 ) ( 477, 543 ) ( 450, 547 )
                ++ segment ( 450, 547 ) ( 405, 554 ) ( 359, 562 ) ( 314, 569 )
                ++ segment ( 314, 569 ) ( 300, 570 ) ( 299, 551.04 ) leafSeat
                ++ segment leafSeat ( 322, 549.2 ) ( 323, 562 ) ( 341, 559 )
                ++ segment ( 341, 559 ) ( 377, 553 ) ( 413, 547 ) ( 449, 541 )
                ++ segment ( 449, 541 ) ( 484, 535 ) ( 492, 584 ) ( 458, 598 )
                ++ segment ( 458, 598 ) ( 445, 603 ) ( 432, 608 ) ( 419, 613 )
                ++ segment ( 419, 613 ) ( 408, 617 ) ( 418, 633 ) ( 400, 643 )
                ++ segment ( 400, 643 ) ( 385, 650 ) ( 378, 634 ) ( 371, 631 )
                ++ [ ( 371, 631 ) ]
                ++ segment ( 333, 625 ) ( 326, 624 ) ( 321, 622 ) ( 321, 625 )
    in
    pad ++ registered blade


jumperFloor =
    0.35


jumperPocket lip =
    let
        ( sx, sy ) =
            leafSeat

        top =
            ( sx, sy + lip )
    in
    (segment ( 269, 570 ) ( 281, 556 ) ( 292, 551.6 + lip ) top
        ++ [ top ]
        ++ segment ( 462, 538 ) ( 502, 534.8 ) ( 506, 591 ) ( 471, 605 )
        ++ segment ( 471, 605 ) ( 451, 613 ) ( 427, 617 ) ( 425, 625 )
        ++ segment ( 425, 625 ) ( 424, 636 ) ( 423, 641 ) ( 417, 644 )
        ++ segment ( 417, 644 ) ( 389, 654 ) ( 312, 647 ) ( 284, 650 )
        ++ segment ( 284, 650 ) ( 258, 647 ) ( 240, 600 ) ( 269, 570 )
    )
        |> List.map (\( x, y ) -> Layout.dialMm x y)



-- The two fingers have independent working radii and share one bore.


dayPointAt reach =
    register ( 74, 92 ) ( 100, 164 ) ( 0, 0 ) ( reach, 0 )


dayShoulder reach =
    dayPointAt reach ( 85, 139 )


dayFinger reach stop =
    let
        -- The working faces either side of the tip are traced; the hub is
        -- turned round. The short prong carries the heel face that meets
        -- the date pin, and stays well inside the star's tip circle.
        tip =
            dayPointAt reach ( 100, 164 )

        shoulder =
            dayShoulder reach

        back =
            dayPointAt reach ( 118, 102 )

        angleOf ( x, y ) =
            atan2 y x

        hub =
            sqrt (Tuple.first back ^ 2 + Tuple.second back ^ 2)

        relief =
            1.615

        ring r from to n =
            Geometry.arc r from to n

        blend from to a b n =
            List.range 1 (n - 1)
                |> List.map
                    (\i ->
                        let
                            t =
                                toFloat i / toFloat n

                            s =
                                eased t
                        in
                        polar (from + (to - from) * s) (a + (b - a) * t)
                    )

        prongTip =
            polar 2.03 stop

        -- The heel face is radial so the date pin bears squarely on it.
        -- The hub is relieved only over the pin's lost-motion arc.
        prongBack =
            Geometry.curve (polar hub (stop - degrees 40)) (polar 1.86 (stop - degrees 30)) (polar 1.98 (stop - degrees 12)) prongTip
                |> List.drop 1

        pocket =
            stop + degrees 28

        start =
            angleOf shoulder + degrees 8

        finish =
            angleOf back + tau
    in
    [ tip, shoulder ]
        ++ ring hub start (stop - degrees 40) 40
        ++ prongBack
        ++ [ polar relief stop ]
        ++ ring relief stop pocket 8
        ++ blend relief hub pocket (pocket + degrees 14) 8
        ++ ring hub (pocket + degrees 14) finish 24
        ++ [ back ]


datePoint reach p =
    if p == ( 48, 34 ) then
        ( reach, 0 )

    else
        register ( 89, 84 ) ( 48, 34 ) ( 0, 0 ) ( 2.535, 0 ) p



-- Locate the pin by offsetting the straight back of the finger along
-- its outward normal. The working corner remains free to enter the ring.


datePin reach radius =
    let
        ( x, y ) =
            datePoint reach ( 57, 70 )

        ( u, v ) =
            datePoint reach ( 46, 48 )

        dx =
            u - x

        dy =
            v - y

        scale =
            radius / sqrt (dx * dx + dy * dy)
    in
    ( x + 0.644 * dx + scale * dy, y + 0.644 * dy - scale * dx )


dateFinger reach =
    List.map (datePoint reach)
        ([ ( 48, 34 ), ( 99, 40 ) ]
            ++ segment ( 103, 41 ) ( 158, 58 ) ( 142, 135 ) ( 86, 132 )
            ++ segment ( 86, 132 ) ( 56, 129 ) ( 28, 100 ) ( 57, 70 )
            ++ [ ( 57, 70 ), ( 46, 48 ) ]
        )
