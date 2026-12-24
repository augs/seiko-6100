module Plates exposing (carrierOutline, centerOutline, cockOutline, forkOutline, forkPivot, trainSlot, trainWindow)

import BridgeSurvey
import Contact
import Cycloid
import Geometry exposing (..)
import Layout exposing (back)
import Lever
import Train



-- Use the same plate datum as the wheel train. The fork and balance are
-- registered as a rigid linkage, not independent holes picked from a photo.


forkPivot =
    let
        ( bx, by ) =
            Layout.balance

        ( dx, dy ) =
            Layout.difference Layout.escape Layout.balance

        k =
            Lever.distance / (Lever.distance + Contact.spacing)
    in
    ( bx + k * dx, by + k * dy )


point ( x, y ) =
    back x y


bezier a b c d =
    curve (point a) (point b) (point c) (point d)


centerOutline =
    bezier ( 166, 479 ) ( 166, 447 ) ( 244, 446 ) ( 343, 391 )
        ++ bezier ( 349, 388 ) ( 434, 350 ) ( 461, 412 ) ( 431, 464 )
        ++ bezier ( 429, 467 ) ( 386, 521 ) ( 393, 568 ) ( 425, 608 )
        ++ bezier ( 427, 612 ) ( 442, 642 ) ( 394, 679 ) ( 339, 654 )
        ++ bezier ( 335, 652 ) ( 217, 612 ) ( 151, 589 ) ( 166, 479 )



-- Register the loose 161 004 on both screw axes and the working jewel.


forkOutline =
    let
        register ( x, y ) =
            let
                u =
                    ((x - 235) * 258 + (y - 446) * 86) / (509 * 258 + 79 * 86)

                v =
                    ((x - 235) * 79 - (y - 446) * 509) / (509 * 258 + 79 * 86)

                ( ax, ay ) =
                    back 598 504

                ( dx, dy ) =
                    Layout.difference (back 659 357) ( ax, ay )

                ( fx, fy ) =
                    Layout.difference forkPivot ( ax, ay )
            in
            ( ax + u * dx + v * fx, ay + u * dy + v * fy )

        arcTo a b c d =
            curve a b c d |> List.take 20
    in
    (arcTo ( 144, 409 ) ( 171, 344 ) ( 222, 213 ) ( 249, 159 )
        ++ arcTo ( 249, 159 ) ( 300, 66 ) ( 401, 168 ) ( 522, 116 )
        ++ arcTo ( 522, 116 ) ( 562, 98 ) ( 592, 98 ) ( 627, 110 )
        ++ arcTo ( 627, 110 ) ( 804, 173 ) ( 905, 376 ) ( 846, 544 )
        ++ arcTo ( 846, 544 ) ( 836, 570 ) ( 792, 614 ) ( 756, 648 )
        ++ arcTo ( 756, 648 ) ( 731, 672 ) ( 686, 659 ) ( 677, 627 )
        ++ [ ( 677, 627 ) ]
        ++ arcTo ( 644, 518 ) ( 630, 472 ) ( 667, 449 ) ( 663, 386 )
        ++ arcTo ( 663, 386 ) ( 660, 322 ) ( 611, 254 ) ( 552, 284 )
        ++ arcTo ( 552, 284 ) ( 527, 297 ) ( 516, 309 ) ( 496, 295 )
        ++ arcTo ( 496, 295 ) ( 440, 247 ) ( 351, 242 ) ( 387, 337 )
        ++ arcTo ( 387, 337 ) ( 405, 386 ) ( 424, 383 ) ( 393, 405 )
        ++ arcTo ( 393, 405 ) ( 339, 445 ) ( 329, 447 ) ( 329, 483 )
        ++ [ ( 329, 483 ) ]
        ++ arcTo ( 326, 601 ) ( 325, 641 ) ( 265, 655 ) ( 239, 617 )
        ++ [ ( 239, 617 ) ]
        ++ arcTo ( 156, 488 ) ( 141, 464 ) ( 137, 438 ) ( 144, 409 )
    )
        |> List.map register


carrierOutline =
    BridgeSurvey.edge


trainSlot =
    BridgeSurvey.slot


trainWindow =
    BridgeSurvey.window


cockOutline =
    let
        ( wx, wy ) =
            Layout.automatic

        firstWheelOutline =
            Cycloid.cadOutline Train.automatic.pinion Train.automatic.wheel ((Train.pitch Train.automatic).pinion * 1.37)

        firstWheelRadius =
            List.maximum (List.map (\( x, y ) -> sqrt (x * x + y * y)) firstWheelOutline) |> Maybe.withDefault 0

        relief =
            (firstWheelRadius + 0.19) / 1.37

        collar =
            55 / 39

        -- The tail runs beside the train bridge at the photographed gap, so its
        -- inner edge is parallel to the bridge edge up to the wheel relief.
        ( b0x, b0y ) =
            BridgeSurvey.register ( 108, 194 )

        ( dx, dy ) =
            let
                ( ux, uy ) =
                    Layout.difference (BridgeSurvey.register ( 68, 178 )) ( b0x, b0y )

                length =
                    sqrt (ux * ux + uy * uy)
            in
            ( ux / length, uy / length )

        ( nx, ny ) =
            let
                ( sx, sy ) =
                    Layout.difference (back 347 707) ( b0x, b0y )
            in
            if sx * -dy + sy * dx > 0 then
                ( -dy, dx )

            else
                ( dy, -dx )

        gap =
            21 / 39

        ( lx, ly ) =
            ( b0x + gap * nx, b0y + gap * ny )

        heel =
            let
                ( sx, sy ) =
                    Layout.difference (back 347 707) ( lx, ly )

                t =
                    sx * dx + sy * dy
            in
            ( lx + t * dx, ly + t * dy )

        entry =
            let
                ( cx, cy ) =
                    Layout.difference Layout.automatic ( lx, ly )

                along =
                    cx * dx + cy * dy

                across =
                    cx * nx + cy * ny

                t =
                    along + sqrt (relief * relief - across * across)
            in
            atan2 (ly + t * dy - wy) (lx + t * dx - wx)

        -- A common internal tangent keeps the shoulder straight from the
        -- wheel scallop. It runs inside the staff surround, so the two meet
        -- at a corner, as on the photographed cock.
        tangent p radius offset =
            let
                ( x, y ) =
                    Layout.difference p Layout.automatic
            in
            atan2 y x + offset (acos (radius / sqrt (x * x + y * y)))

        reach =
            47 / 39

        shoulder =
            tangent Layout.balance (relief + reach) negate

        corner =
            let
                ( bx, by ) =
                    Layout.balance

                ( fx, fy ) =
                    ( wx + relief * cos shoulder, wy + relief * sin shoulder )

                ( gx, gy ) =
                    ( bx - reach * cos shoulder, by - reach * sin shoulder )

                run =
                    sqrt ((gx - fx) ^ 2 + (gy - fy) ^ 2)

                stepBack =
                    sqrt (collar * collar - reach * reach) / run

                angle =
                    atan2 (gy - stepBack * (gy - fy) - by) (gx - stepBack * (gx - fx) - bx)
            in
            angle + 2 * pi * toFloat (round ((shoulder + pi - angle) / (2 * pi)))

        -- The tail runs parallel to the main plate step beside it, so it is
        -- an arc about the movement centre until it rounds into the heel.
        tail =
            337 / 39

        bearing ( x, y ) =
            atan2 y x

        tailStart =
            bearing (point ( 635, 645 ))

        tailEnd =
            degrees (30 - 94)

        ( ex, ey ) =
            polar tail tailEnd

        ( hx, hy ) =
            heel

        tip =
            curve ( ex, ey )
                ( ex + 0.46 * sin tailEnd, ey - 0.46 * cos tailEnd )
                ( hx + 0.56 * dx, hy + 0.56 * dy )
                heel
    in
    [ heel ]
        ++ shift wx wy (arc relief (entry + 2 * pi * toFloat (round ((shoulder - entry) / (2 * pi)))) shoulder 36)
        ++ (arc collar corner (Layout.orientation - degrees 21) 96
                |> shift (Tuple.first Layout.balance) (Tuple.second Layout.balance)
           )
        ++ bezier ( 692, 550 ) ( 700, 573 ) ( 687, 583 ) ( 664, 593 )
        ++ bezier ( 662, 594 ) ( 641, 605 ) ( 642, 621 ) ( 635, 645 )
        ++ arc tail tailStart tailEnd 48
        ++ tip
