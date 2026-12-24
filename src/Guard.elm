module Guard exposing (holes, jumperLandmarks, jumperSeats, outline, screws, slot, thickness, z)

import Geometry exposing (Path, Point, arc, curve, segment, shift)
import Layout


{-| Register the 920 × 952 close-up on the hour pipe. The notch faces the
stem. Keep the source coordinates so each punch can be checked against it.
-}
angle : Float
angle =
    degrees 123.5


z : Float
z =
    0.156


thickness : Float
thickness =
    0.032


scale : Float
scale =
    0.0196


register : Point -> Point
register ( px, py ) =
    let
        x =
            (px - 531) * scale

        y =
            (457 - py) * scale
    in
    ( x * cos angle - y * sin angle, x * sin angle + y * cos angle )


balanceSeat =
    let
        ( x, y ) =
            Layout.balance
    in
    ( x * 1.37, y * 1.37 )


outline : Path
outline =
    let
        segment a b c d =
            curve a b c d |> List.take 20

        shoulder p =
            let
                ( x, y ) =
                    register p

                ( bx, by ) =
                    balanceSeat

                d =
                    sqrt ((x - bx) ^ 2 + (y - by) ^ 2)

                r =
                    sqrt (x * x + y * y)

                f =
                    clamp 0 1 ((2.25 - d) / 0.9)

                k =
                    1 + f * f * (3 - 2 * f) * (8.605 / r - 1) + (1 - f * f * (3 - 2 * f)) * clamp 0 1 ((r - 6.5) / 1.3) * 0.45 / r
            in
            ( x * k, y * k )
    in
    List.map shoulder
        (segment ( 510, 200 ) ( 515, 149 ) ( 523, 69 ) ( 493, 56 )
            ++ segment ( 493, 56 ) ( 367, 49 ) ( 194, 173 ) ( 145, 304 )
            ++ segment ( 145, 304 ) ( 105, 400 ) ( 107, 519 ) ( 140, 566 )
            ++ segment ( 140, 566 ) ( 157, 586 ) ( 206, 579 ) ( 215, 628 )
            ++ segment ( 215, 628 ) ( 220, 660 ) ( 192, 691 ) ( 226, 728 )
            ++ segment ( 226, 728 ) ( 399, 925 ) ( 761, 920 ) ( 896, 646 )
            ++ [ ( 896, 646 ), ( 899, 630 ), ( 882, 244 ) ]
            ++ segment ( 877, 231 ) ( 804, 124 ) ( 707, 79 ) ( 611, 65 )
            ++ segment ( 611, 65 ) ( 576, 62 ) ( 582, 90 ) ( 575, 200 )
            ++ [ ( 575, 200 ) ]
        )


slot : Path
slot =
    let
        end x y start =
            shift x y (arc 20 (degrees start) (degrees (start + 180)) 16)
    in
    List.map register (end 566 252 149 ++ end 614 330 -31)


screwCenters : List Point
screwCenters =
    [ ( 832, 273 ), ( 833, 523 ) ]


jumperLandmarks : ( Point, Point )
jumperLandmarks =
    ( register ( 311, 653 ), register ( 266, 227 ) )



-- The dial-side fixing sits below the pallet pivot seat. Leave a web
-- between the opposed bores without shifting the spring's working head.


jumperSeats : ( Point, Point )
jumperSeats =
    let
        ( x, y ) =
            ( (257 - 395) * 13.7 / 385, (549 - 398) * 13.7 / 385 )

        a =
            Layout.stemDirection
    in
    ( ( x * cos a - y * sin a, x * sin a + y * cos a ), Tuple.second jumperLandmarks )


screws : List Point
screws =
    List.map register screwCenters


holes : List ( Point, Float )
holes =
    let
        ( x, y ) =
            Layout.dateWheel
    in
    -- The drive pin must pass through this window for its entire orbit.
    ( ( x * 1.37, y * 1.37 ), 2.18 )
        :: ( balanceSeat, 1.205 )
        :: ( Tuple.first jumperSeats, 19 * scale )
        :: ( Tuple.second jumperSeats, 20 * scale )
        :: List.map (\( p, r ) -> ( register p, r * scale ))
            ([ ( ( 531, 457 ), 106 )
             , ( ( 727, 226 ), 64 )
             , ( ( 338, 397 ), 34 )
             , ( ( 410, 614 ), 67 )
             , ( ( 180, 444 ), 14 )
             , ( ( 357, 759 ), 21 )
             , ( ( 831, 374 ), 29 )
             ]
                ++ List.map (\p -> ( p, 20 )) screwCenters
            )
