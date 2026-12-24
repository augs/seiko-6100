module DialType exposing (automatic, jewels, weekday)

import Geometry exposing (..)



-- Letter outlines are composed in cap-height units; the two inscriptions have
-- different tracking, proportions and stroke weights on the 809LR dial.


type alias Glyph =
    ( Float, List Node )


type alias Pen =
    { width : Float, ink : Material }


solid pen path =
    insetPlate 0.004 0.0005 pen.ink path []


line pen ( x, y ) ( u, v ) =
    let
        a =
            atan2 (v - y) (u - x)

        off =
            polar (pen.width / 2) (a + pi / 2)

        point ( dx, dy ) k xx yy =
            ( xx + k * dx, yy + k * dy )
    in
    solid pen [ point off 1 x y, point off -1 x y, point off -1 u v, point off 1 u v ]


poly pen path =
    List.map2 (line pen) path (List.drop 1 path)


oval pen w =
    let
        rim gap =
            let
                r =
                    min w 1 / 2 - gap

                x =
                    w / 2 - gap - r

                y =
                    0.5 - gap - r

                corner h k start =
                    shift (w / 2 + h * x) (0.5 + k * y) (arc r start (start + pi / 2) 14)
            in
            corner 1 1 0 ++ corner -1 1 (pi / 2) ++ corner -1 -1 pi ++ corner 1 -1 (3 * pi / 2)
    in
    ( w, [ insetPlate 0.004 0.0005 pen.ink (rim 0) [ rim pen.width ] ] )


uShape stroke pen w hook =
    let
        r =
            pen.width / 2

        bottom =
            curve ( r, 0.38 ) ( r, 0.17 ) ( 0.17, r ) ( w / 2, r ) ++ List.drop 1 (curve ( w / 2, r ) ( w - 0.17, r ) ( w - r, 0.17 ) ( w - r, 0.38 ))

        points =
            if hook then
                List.drop 6 bottom

            else
                ( r, 1 ) :: bottom
    in
    ( w, stroke (points ++ [ ( w - r, 1 ) ]) )


letter stroke pen w char =
    let
        t =
            pen.width

        h =
            t / 2

        left =
            line pen ( h, 0 ) ( h, 1 )

        right =
            line pen ( w - h, 0 ) ( w - h, 1 )

        top =
            line pen ( 0, 1 - h ) ( w, 1 - h )

        bottom =
            line pen ( 0, h ) ( w, h )

        mid =
            line pen ( 0, 0.49 ) ( w * 0.81, 0.49 )

        outline =
            solid pen

        shape ps =
            ( w, ps )
    in
    case char of
        'A' ->
            shape [ outline [ ( 0, 0 ), ( w / 2 - 0.048, 1 ), ( w / 2 + 0.048, 1 ), ( w, 0 ), ( w - t * 1.13, 0 ), ( w / 2, 0.718 ), ( t * 1.13, 0 ) ], line pen ( w * 0.24, 0.309 ) ( w * 0.76, 0.309 ) ]

        'U' ->
            uShape stroke pen w False

        'J' ->
            uShape stroke pen w True

        'T' ->
            shape [ top, line pen ( w / 2, 0 ) ( w / 2, 1 ) ]

        'O' ->
            oval pen w

        'I' ->
            shape [ left ]

        'M' ->
            shape [ left, right, outline [ ( 0, 1 ), ( t * 1.28, 1 ), ( w / 2, 0.3 ), ( w - t * 1.28, 1 ), ( w, 1 ), ( w / 2 + 0.047, 0 ), ( w / 2 - 0.047, 0 ) ] ]

        'C' ->
            shape
                (stroke
                    (List.map
                        (\i ->
                            let
                                a =
                                    0.72 + (tau - 1.44) * toFloat i / 52
                            in
                            ( w / 2 + (w / 2 - h) * cos a, 0.5 + (0.5 - h) * sin a )
                        )
                        (List.range 0 52)
                    )
                )

        '1' ->
            shape [ outline [ ( 0, 0.9 ), ( 0.106, 1 ), ( w, 1 ), ( w, 0 ), ( w - t, 0 ), ( w - t, 0.83 ), ( 0, 0.8 ) ] ]

        '7' ->
            shape [ top, outline [ ( w - t, 1 - h ), ( w, 1 - t ), ( w * 0.55, 0 ), ( w * 0.55 - 1.16 * t, 0 ) ] ]

        'E' ->
            shape [ top, left, bottom, mid ]

        'L' ->
            shape [ left, bottom ]

        'W' ->
            shape (stroke [ ( h, 0.966 ), ( 0.27 * w, 0.084 ), ( 0.5 * w, 0.86 ), ( 0.73 * w, 0.084 ), ( w - h, 0.966 ) ])

        'H' ->
            shape [ left, right, line pen ( 0, 0.5 ) ( w, 0.5 ) ]

        'N' ->
            shape [ left, right, outline [ ( 0, 1 ), ( t * 1.2, 1 ), ( w, 0 ), ( w - t * 1.2, 0 ) ] ]

        'F' ->
            shape [ left, top, mid ]

        'V' ->
            shape [ outline [ ( 0, 1 ), ( t, 1 ), ( w / 2, 0.21 ), ( w - t, 1 ), ( w, 1 ), ( w / 2 + h, 0 ), ( w / 2 - h, 0 ) ] ]

        'D' ->
            shape [ insetPlate 0.004 0.0005 pen.ink (( 0, 1 ) :: curve ( w * 0.31, 1 ) ( w * 1.2, 1 ) ( w * 1.2, 0 ) ( w * 0.31, 0 ) ++ [ ( 0, 0 ) ]) [ ( t, 1 - t ) :: curve ( w * 0.31, 1 - t ) ( w * 1.2 - t * 1.34, 1 - t ) ( w * 1.2 - t * 1.34, t ) ( w * 0.31, t ) ++ [ ( t, t ) ] ] ]

        'R' ->
            shape ([ left, line pen ( w * 0.49, 0.505 ) ( w - h, 0.028 ) ] ++ stroke ([ ( 0, 1 - h ) ] ++ curve ( w * 0.52, 1 - h ) ( 1.063 * w, 1 - h ) ( 1.063 * w, 0.48 ) ( w * 0.52, 0.48 ) ++ [ ( 0, 0.48 ) ]))

        'B' ->
            let
                bowl y =
                    stroke ([ ( 0, y + 0.22 ) ] ++ curve ( 0.48 * w, y + 0.22 ) ( w * 1.044, y + 0.22 ) ( w * 1.044, y - 0.22 ) ( w * 0.48, y - 0.22 ) ++ [ ( 0, y - 0.22 ) ])
            in
            shape (left :: bowl 0.72 ++ bowl 0.28)

        'S' ->
            shape (stroke (curve ( 0.92 * w, 0.81 ) ( 0.74 * w, 1.027 ) ( 0.1 * w, 0.945 ) ( h, 0.752 ) ++ List.drop 1 (curve ( h, 0.752 ) ( h, 0.423 ) ( w - h, 0.59 ) ( w - h, 0.263 )) ++ List.drop 1 (curve ( w - h, 0.263 ) ( w - h, 0.022 ) ( 0.257 * w, 0.03 ) ( 0.061 * w, 0.211 ))))

        _ ->
            shape []


compose : Float -> Float -> List ( Float, Glyph ) -> Node
compose height y letters =
    let
        place ( gap, ( width, parts ) ) ( x, items ) =
            ( x + gap + width, at (x + gap) 0 0 parts :: items )

        ( total, nodes ) =
            List.foldl place ( 0, [] ) letters
    in
    at 0 y 0 [ scaleXY height [ at (-total / 2) -0.5 0 nodes ] ]


inscription height y weight glyphs =
    let
        pen =
            Pen weight ( 0x00201D21, 9 )
    in
    at 0 0 1.413 [ compose height y (List.map (\( c, w, gap ) -> ( gap, letter (poly pen) pen w c )) glyphs) ]


automatic =
    inscription 0.392
        3.56
        0.14
        [ ( 'A', 1.076, 0 ), ( 'U', 0.915, 0.025 ), ( 'T', 0.93, 0.07 ), ( 'O', 1.096, 0.013 ), ( 'M', 1.135, 0.108 ), ( 'A', 1.076, 0.049 ), ( 'T', 0.93, -0.068 ), ( 'I', 0.14, 0.115 ), ( 'C', 1.03, 0.077 ) ]


jewels =
    inscription 0.354
        -4.484
        0.169
        [ ( '1', 0.29, 0 ), ( '7', 0.905, 0.293 ), ( 'J', 0.878, 0.75 ), ( 'E', 0.92, 0.371 ), ( 'W', 1.472, 0.255 ), ( 'E', 0.921, 0.324 ), ( 'L', 0.889, 0.303 ), ( 'S', 0.981, 0.145 ) ]


weekday index name =
    let
        color =
            if index >= 12 then
                0x00BD3655

            else if index >= 10 then
                0x00326699

            else
                0x00211D20

        pen =
            Pen 0.135 ( color, 9 )

        width ch =
            case ch of
                'I' ->
                    pen.width

                'M' ->
                    0.81

                'W' ->
                    0.92

                'T' ->
                    0.685

                'L' ->
                    0.55

                'A' ->
                    0.71

                _ ->
                    0.636

        -- A single ink outline avoids hairline gaps along the curved strokes.
        joined path =
            [ solid pen (strokeOutline pen.width path) ]

        glyph i c =
            ( if i == 0 then
                0

              else
                0.116
            , if c == 'W' then
                let
                    w =
                        width c
                in
                ( w, [ solid pen [ ( 0, 1 ), ( 0.14, 1 ), ( 0.25, 0.34 ), ( 0.393, 0.91 ), ( 0.527, 0.91 ), ( 0.67, 0.34 ), ( w - 0.14, 1 ), ( w, 1 ), ( 0.745, 0 ), ( 0.608, 0 ), ( 0.46, 0.57 ), ( 0.312, 0 ), ( 0.175, 0 ) ] ] )

              else
                letter joined pen (width c) c
            )
    in
    radial 4.825 (-tau * toFloat index / 14) [ at 0 0 1.454 [ compose 0.979 0 (List.indexedMap glyph (String.toList name)) ] ]
