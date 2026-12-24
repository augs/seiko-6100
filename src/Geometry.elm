module Geometry exposing (..)

import Json.Encode as E exposing (Value)


type alias Point =
    ( Float, Float )


type alias Path =
    List Point


type alias Material =
    ( Int, Int )


ruby : Material
ruby =
    ( 0x00EB82BD, 5 )


rubyEdge : Material
rubyEdge =
    ( 0x00984D82, 5 )


rubyGlint : Material
rubyGlint =
    ( 0x00FFC0E0, 5 )


type alias Node =
    Value


tau =
    2 * pi


polar r a =
    ( r * cos a, r * sin a )


repeat n f =
    List.range 0 (n - 1) |> List.map (\i -> f (tau * toFloat i / toFloat n) i)


arc radius start end steps =
    List.range 0 steps |> List.map (\i -> polar radius (start + (end - start) * toFloat i / toFloat steps))


circle r =
    repeat (clamp 72 320 (ceiling (r * 52))) (\a _ -> polar r a)


section inner outer mid width =
    let
        a =
            mid - width / 2

        b =
            mid + width / 2
    in
    arc outer a b 52 ++ arc inner b a 52


shift x y path =
    List.map (\( a, b ) -> ( x + a, y + b )) path


curve ( x0, y0 ) ( x1, y1 ) ( x2, y2 ) ( x3, y3 ) =
    let
        curveAt t a b c d =
            (1 - t) ^ 3 * a + 3 * (1 - t) ^ 2 * t * b + 3 * (1 - t) * t ^ 2 * c + t ^ 3 * d

        point i =
            let
                t =
                    toFloat i / 20
            in
            ( curveAt t x0 x1 x2 x3, curveAt t y0 y1 y2 y3 )
    in
    List.map point (List.range 0 20)


vec =
    E.list E.float


pathData =
    E.list (\( x, y ) -> vec [ x, y ])


group name x y z ry rz children =
    E.object
        [ ( "name", E.string name )
        , ( "position", vec [ x, y, z ] )
        , ( "rotation", vec [ 0, ry, rz ] )
        , ( "children", E.list identity children )
        ]


scaleXY factor children =
    E.object [ ( "scale", vec [ factor, factor, 1 ] ), ( "children", E.list identity children ) ]


at x y z =
    group "" x y z 0 0


radial r a =
    let
        ( x, y ) =
            polar r a
    in
    group "" x y 0 0 a


strokeOutline : Float -> Path -> Path
strokeOutline width points =
    let
        normal ( x, y ) ( u, v ) =
            atan2 (v - y) (u - x) + pi / 2

        offsets a b =
            let
                angle =
                    normal a b
            in
            ( cos angle, sin angle )

        adjacent =
            List.map2 offsets points (List.drop 1 points)

        edge side =
            let
                shiftVertex ( x, y ) ( a, b ) ( c, d ) =
                    let
                        q =
                            side * width / 2 / (1 + a * c + b * d)
                    in
                    ( x + q * (a + c), y + q * (b + d) )
            in
            List.map3 shiftVertex points (List.take 1 adjacent ++ adjacent) (adjacent ++ List.take 1 (List.reverse adjacent))
    in
    edge 1 ++ List.reverse (edge -1)


material ( color, finish ) =
    [ ( "color", E.int color ), ( "finish", E.int finish ) ]


plate x y z h bevel mat outline holes =
    extrude x y z h bevel 0 mat outline holes



-- Keep the outside edge on the calculated profile, including the bevel.


insetPlate h bevel mat outline holes =
    extrude 0 0 0 h bevel -bevel mat outline holes


extrude x y z h bevel offset mat outline holes =
    E.object
        (material mat
            ++ [ ( "position", vec [ x, y, z ] )
               , ( "depth", E.float h )
               , ( "bevel", E.float bevel )
               , ( "offset", E.float offset )
               , ( "path", pathData outline )
               , ( "holes", E.list pathData holes )
               ]
        )


ring x y z r h mat hole =
    plate x
        y
        z
        h
        (min 0.027 ((r - hole) * 0.18))
        mat
        (circle r)
        (if hole > 0 then
            [ circle hole ]

         else
            []
        )


disc x y z r h mat =
    ring x y z r h mat 0


band x y z r w mat =
    ring x y z r 0.016 mat (r - w)


bar x y z w h d mat angle =
    let
        a =
            w / 2

        b =
            h / 2

        r =
            min 0.06 (min a b * 0.4)

        points =
            [ ( a - r, b ), ( -a + r, b ), ( -a, b - r ), ( -a, -b + r ), ( -a + r, -b ), ( a - r, -b ), ( a, -b + r ), ( a, b - r ) ]

        rotate ( u, v ) =
            ( u * cos angle - v * sin angle, u * sin angle + v * cos angle )
    in
    plate x y z d (min 0.02 (h * 0.1)) mat (List.map rotate points) []


label x y z w h angle color font text =
    E.object
        [ ( "position", vec [ x, y, z ] )
        , ( "rotation", vec [ 0, 0, angle ] )
        , ( "size", vec [ w, h ] )
        , ( "text", E.string text )
        , ( "ink", E.string color )
        , ( "font", E.string font )
        ]


rotatePoint : Float -> Point -> Point
rotatePoint a ( x, y ) =
    ( x * cos a - y * sin a, x * sin a + y * cos a )


{-| A traced Bézier edge, open at its far end so the next one can start there.
-}
segment : Point -> Point -> Point -> Point -> Path
segment a b c d =
    curve a b c d |> List.take 20


{-| Ease between two rests: 0 below 0, 1 above 1, flat at both ends.
-}
eased : Float -> Float
eased value =
    let
        t =
            clamp 0 1 value
    in
    t * t * (3 - 2 * t)
