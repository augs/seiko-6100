module BridgeSurvey exposing (edge, faceZ, register, reversePoint, slot, window)

import Geometry exposing (Path, Point, circle, segment, shift)
import Layout


faceZ : Float
faceZ =
    2.82


{-| The three screw centres on the 358 × 252 tray crop define an affine
registration. Keep the working pivots in movement coordinates.
-}
register : Point -> Point
register ( px, py ) =
    let
        x =
            px - 113

        y =
            py - 54

        south =
            (193 * y - 95 * x) / 23771

        north =
            (102 * x + 43 * y) / 23771
    in
    Layout.back (108 + 177 * south + 435 * north) (476 + 202 * south - 337 * north)


{-| Reverse face, 800 × 553 photo. The fourth pivot and first reduction
centre give the scale and reflection. The two sweeps meet at the slot.
-}
reversePoint : Point -> Point
reversePoint ( px, py ) =
    let
        a =
            degrees 86.7

        x =
            px - 441

        y =
            204 - py
    in
    ( (x * cos a + y * sin a) / 29.2, (x * sin a - y * cos a) / 29.2 )


edge : Path
edge =
    List.map register
        (segment ( 57, 151 ) ( 57, 119 ) ( 65, 80 ) ( 81, 74 )
            ++ segment ( 81, 74 ) ( 93, 70 ) ( 84, 62 ) ( 96, 51 )
            ++ segment ( 96, 51 ) ( 114, 32 ) ( 143, 17 ) ( 174, 13 )
            ++ segment ( 174, 13 ) ( 196, 10 ) ( 193, 22 ) ( 201, 30 )
            ++ segment ( 201, 30 ) ( 206, 36 ) ( 213, 30 ) ( 220, 35 )
            ++ [ ( 220, 35 ) ]
            ++ segment ( 286, 96 ) ( 292, 102 ) ( 295, 108 ) ( 291, 116 )
            ++ segment ( 291, 116 ) ( 286, 127 ) ( 273, 138 ) ( 258, 141 )
            ++ segment ( 258, 141 ) ( 278, 139 ) ( 292, 122 ) ( 299, 103 )
            ++ segment ( 299, 103 ) ( 301, 97 ) ( 313, 99 ) ( 315, 108 )
            ++ segment ( 315, 108 ) ( 320, 124 ) ( 322, 154 ) ( 318, 164 )
            ++ segment ( 318, 164 ) ( 311, 170 ) ( 313, 175 ) ( 313, 182 )
            ++ segment ( 313, 182 ) ( 312, 202 ) ( 302, 209 ) ( 290, 205 )
            ++ segment ( 290, 205 ) ( 282, 202 ) ( 284, 195 ) ( 272, 191 )
            ++ [ ( 272, 191 ) ]
            ++ segment ( 206, 170 ) ( 185, 165 ) ( 185, 174 ) ( 181, 185 )
            ++ segment ( 181, 185 ) ( 177, 199 ) ( 155, 198 ) ( 141, 200 )
            ++ segment ( 141, 200 ) ( 128, 201 ) ( 120, 198 ) ( 108, 194 )
            ++ [ ( 108, 194 ) ]
            ++ segment ( 68, 178 ) ( 59, 175 ) ( 57, 167 ) ( 57, 151 )
        )


slot : Path
slot =
    List.map register
        (segment ( 176, 109 ) ( 172, 103 ) ( 177, 95 ) ( 186, 97 )
            ++ segment ( 186, 97 ) ( 208, 100 ) ( 223, 116 ) ( 234, 134 )
            ++ segment ( 234, 134 ) ( 239, 142 ) ( 231, 150 ) ( 224, 146 )
            ++ [ ( 224, 146 ) ]
        )


window : Path
window =
    let
        ( x, y ) =
            register ( 124, 117 )
    in
    shift x y (circle 0.815)
