module DatePrint exposing (dayMarks, number)

import Geometry exposing (..)



-- Wide date figures with a short flag on the one and a flat-footed two.


stroke points =
    insetPlate 0.003 0.0009 ink (strokeOutline 0.116 points) []


ink =
    ( 0x001C1721, 9 )


oval x y w h =
    circle 1 |> List.map (\( a, b ) -> ( x + a * w, y + b * h ))


loop x y w h =
    insetPlate 0.003 0.0009 ink (oval x y w h) [ oval x y (w - 0.114) (h - 0.108) ]



-- Widen the paths before stroking so the verticals keep the same ink weight.


figure width pen digit =
    let
        stretch =
            List.map (\( x, y ) -> ( x * width, y ))

        line path =
            insetPlate 0.003 0.0009 ink (strokeOutline pen (stretch path)) []

        ring x y w h =
            insetPlate 0.003 0.0009 ink (oval (x * width) y (w * width) h) [ oval (x * width) y (w * width - pen) (h - pen) ]

        six =
            [ ring 0 -0.176 0.389 0.32, line (curve ( -0.389 + pen / (2 * width), -0.19 ) ( -0.36, 0.358 ) ( 0.036, 0.565 ) ( 0.289, 0.397 )) ]

        -- One outline and two counters keep the waist continuous.
        eight =
            let
                side =
                    curve ( 0, 0.5 ) ( 0.39, 0.5 ) ( 0.466, 0.17 ) ( 0.233, 0.043 )
                        |> (\top -> connect top (curve ( 0.233, 0.043 ) ( 0.53, -0.04 ) ( 0.445, -0.5 ) ( 0, -0.5 )))

                outline =
                    side ++ (List.reverse side |> List.drop 1 |> List.map (\( x, y ) -> ( -x, y )) |> List.take (List.length side - 2))
            in
            insetPlate 0.003
                0.0009
                ink
                (stretch outline)
                [ oval 0 0.241 (0.346 * width - pen) (0.259 - pen)
                , oval 0 -0.19 (0.393 * width - pen) (0.31 - pen)
                ]

        connect a b =
            a ++ List.drop 1 b

        two =
            connect (curve ( -0.355, 0.307 ) ( -0.062, 0.547 ) ( 0.354, 0.482 ) ( 0.354, 0.243 )) (curve ( 0.354, 0.243 ) ( 0.345, -0.036 ) ( -0.347, -0.039 ) ( -0.347, -0.437 ))

        threeTop =
            connect (curve ( -0.32, 0.28 ) ( -0.13, 0.51 ) ( 0.293, 0.47 ) ( 0.293, 0.254 ))
                (curve ( 0.293, 0.254 ) ( 0.293, 0.108 ) ( 0.148, 0.058 ) ( -0.072, 0.058 ))

        threeBottom =
            connect (curve ( -0.072, 0.058 ) ( 0.14, 0.058 ) ( 0.33, 0.036 ) ( 0.33, -0.168 ))
                (curve ( 0.33, -0.168 ) ( 0.33, -0.447 ) ( -0.061, -0.538 ) ( -0.355, -0.272 ))

        five =
            connect (curve ( -0.31, -0.036 ) ( -0.091, 0.124 ) ( 0.34, 0.14 ) ( 0.34, -0.158 ))
                (curve ( 0.34, -0.158 ) ( 0.34, -0.468 ) ( -0.124, -0.51 ) ( -0.365, -0.305 ))
    in
    case digit of
        1 ->
            [ insetPlate 0.003 0.0009 ink (stretch [ ( -0.18, 0.276 ), ( 0.013, 0.49 ), ( 0.138, 0.49 ), ( 0.138, -0.49 ), ( -0.04, -0.49 ), ( -0.04, 0.298 ), ( -0.18, 0.188 ) ]) [] ]

        2 ->
            [ scaleXY 1.025 [ line (two ++ [ ( 0.382, -0.437 ) ]) ] ]

        3 ->
            [ line threeTop, line threeBottom ]

        4 ->
            [ line [ ( 0.185, -0.49 ), ( 0.185, 0.424 ), ( -0.085, 0.424 ), ( -0.345, -0.26 ), ( 0.402, -0.26 ) ] ]

        5 ->
            [ line ([ ( 0.34, 0.425 ), ( -0.24, 0.425 ) ] ++ five) ]

        6 ->
            six

        7 ->
            [ line ([ ( -0.38, 0.43 ) ] ++ curve ( 0.32, 0.43 ) ( 0.29, 0.15 ) ( -0.045, 0.012 ) ( -0.092, -0.49 )) ]

        8 ->
            [ eight ]

        9 ->
            [ group "" 0 0 0 0 pi six ]

        _ ->
            [ ring 0 0 0.379 0.498 ]



-- The Spanish 870090Y service disk is registered with LUN at three.
-- Both inscriptions turn with the print, not with the fixed snap.


dayMarks : List Node
dayMarks =
    let
        mark radius angle height glyph =
            radial radius
                -(degrees angle + tau / 14)
                [ group "" 0 0 1.454 0 (-pi / 2) [ scaleXY height glyph ] ]

        code =
            [ figure 1 0.112 8
            , figure 1 0.112 7
            , figure 1 0.112 0
            , figure 1 0.112 0
            , figure 1 0.112 9
            , figure 1 0.112 0
            , [ stroke [ ( -0.35, 0.46 ), ( 0, -0.04 ), ( 0.35, 0.46 ) ], stroke [ ( 0, -0.04 ), ( 0, -0.47 ) ] ]
            ]

        -- スペイン
        language =
            [ [ stroke [ ( -0.35, 0.32 ), ( 0.29, 0.32 ), ( 0.09, -0.02 ), ( -0.12, -0.26 ), ( -0.42, -0.43 ) ]
              , stroke [ ( 0.06, -0.05 ), ( 0.41, -0.41 ) ]
              ]
            , [ stroke [ ( -0.46, -0.04 ), ( -0.18, 0.26 ), ( 0.45, -0.28 ) ], loop 0.27 0.29 0.17 0.17 ]
            , [ stroke [ ( -0.44, -0.06 ), ( 0.02, 0.16 ), ( 0.36, 0.45 ) ], stroke [ ( 0.06, 0.17 ), ( 0.06, -0.46 ) ] ]
            , [ stroke [ ( -0.37, 0.32 ), ( -0.13, 0.1 ) ], stroke [ ( -0.34, -0.4 ), ( 0.04, -0.28 ), ( 0.31, -0.03 ), ( 0.46, 0.26 ) ] ]
            ]
    in
    List.indexedMap (\i -> mark 2.82 (16.5 + toFloat i * 5.7) 0.302) code
        ++ List.indexedMap (\i -> mark 2.68 (150 + toFloat i * 10.8) 0.271) language


number : Float -> Int -> Node
number angle index =
    let
        value =
            index + 1

        digit x n =
            let
                width =
                    if value == 1 then
                        1.16

                    else if value < 10 then
                        1.62

                    else if value < 20 && n /= 1 then
                        1.21

                    else if n == 1 then
                        1

                    else
                        0.94
            in
            at x 0 1.452 [ scaleXY 1.025 (figure width 0.14 n) ]
    in
    radial 7.415
        angle
        (if value < 10 then
            [ digit 0 value ]

         else if modBy 10 value == 1 then
            [ digit
                (if value == 11 then
                    -0.31

                 else
                    -0.335
                )
                (value // 10)
            , digit
                (if value == 11 then
                    0.31

                 else
                    0.592
                )
                1
            ]

         else if value // 10 == 1 then
            [ digit -0.625 1, digit 0.246 (modBy 10 value) ]

         else
            [ digit -0.461 (value // 10), digit 0.461 (modBy 10 value) ]
        )
