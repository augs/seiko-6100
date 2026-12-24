module PalletFork exposing (channels, cheek, dart, dartFoot, dartX, eyes, outline, safety)

{-| 301 009 in the same staff-centred frame as Contact. Positive X points
at the escape wheel. The 17jewels macro shows the hollowed face; the two
loose-part photos distinguish the blind channels from the pierced eyes.
-}

import Contact
import Geometry exposing (Path, arc, curve, shift)
import Machining


bend a b c d =
    List.take 20 (curve a b c d)



-- The locking flank and the back of each stone locate its own setting.
-- Positive v is the side of the socket facing the fork shank.


station side u v =
    let
        stone =
            Contact.stone side

        ( x, y ) =
            stone.locking

        ( a, b ) =
            stone.axis

        across =
            if side > 0 then
                v

            else
                -stone.width - v
    in
    ( x + u * a - across * b, y + u * b + across * a )



-- A U-shaped cheek remains below the plane of the shank to hold the ruby.


setting side =
    let
        p =
            station side

        w =
            (Contact.stone side).width

        back =
            (Contact.stone side).length

        end =
            back + 0.1

        low =
            -w - 0.1
    in
    bend (p 0.49 0.1) (p 0.55 0.1) (p end 0.12) (p end 0.023)
        ++ bend (p end 0.023) (p end -0.044) (p end (low + 0.11)) (p end (low + 0.078))
        ++ bend (p end (low + 0.078)) (p end (low + 0.02)) (p (end - 0.027) low) (p (end - 0.081) low)
        ++ [ p (end - 0.081) low ]
        ++ bend (p 0.316 low) (p 0.26 low) (p 0.26 (low + 0.025)) (p 0.26 -w)
        ++ [ p 0.26 -w, p back -w, p back 0, p 0.275 0 ]


cheek side =
    let
        p =
            station side
    in
    setting side ++ (bend (p 0.275 0) (p 0.275 0.112) (p 0.31 0.1) (p 0.49 0.1) |> List.drop 1)



-- The two grooves follow their own stone axes, not the angle of the branch.


seatGroove side =
    let
        depth =
            (Contact.stone side).length

        w =
            (Contact.stone side).width

        path =
            [ ( 0.286, -w - 0.048 )
            , ( 0.29, -w - 0.073 )
            , ( depth + 0.032, -w - 0.073 )
            , ( depth + 0.071, -w - 0.043 )
            , ( depth + 0.071, 0.038 )
            , ( depth + 0.04, 0.069 )
            , ( depth - 0.093, 0.069 )
            , ( depth - 0.156, 0.036 )
            , ( depth + 0.034, 0.036 )
            , ( depth + 0.034, -w - 0.035 )
            , ( 0.29, -w - 0.035 )
            ]
    in
    List.map (\( u, v ) -> station side u v) (Machining.roundCorners 0.088 path)



-- Preserve the working slot, then flare the two thin horns around the dart.


hornHalf =
    bend ( -1.385, 0.032 ) ( -1.385, 0.052 ) ( -1.397, 0.061 ) ( -1.414, 0.061 )
        ++ [ ( -1.414, 0.061 ) ]
        ++ bend ( -1.562, 0.061 ) ( -1.582, 0.11 ) ( -1.661, 0.179 ) ( -1.689, 0.225 )
        ++ bend ( -1.689, 0.225 ) ( -1.692, 0.249 ) ( -1.635, 0.22 ) ( -1.57, 0.174 )
        ++ bend ( -1.57, 0.174 ) ( -1.488, 0.158 ) ( -1.428, 0.166 ) ( -1.351, 0.207 )
        ++ bend ( -1.351, 0.207 ) ( -1.215, 0.283 ) ( -1.138, 0.088 ) ( -1.05, 0.086 )
        ++ [ ( -1.05, 0.086 ), ( -0.402, 0.084 ) ]


mirror =
    List.map (\( x, y ) -> ( x, -y ))


outline : Path
outline =
    let
        exit =
            station 1

        entry =
            station -1
    in
    hornHalf
        ++ bend ( -0.354, 0.084 ) ( -0.21, 0.084 ) ( -0.143, 0.15 ) ( -0.113, 0.285 )
        ++ bend ( -0.113, 0.285 ) ( -0.059, 0.53 ) ( 0.02, 0.685 ) ( -0.003, 0.805 )
        ++ bend ( -0.003, 0.805 ) ( -0.015, 0.864 ) ( -0.05, 0.917 ) (exit 0.49 0.1)
        ++ setting 1
        ++ List.drop 1 (bend (exit 0.275 0) ( 0.205, 0.667 ) ( 0.057, 0.418 ) ( 0.131, 0.14 ))
        ++ bend ( 0.131, 0.14 ) ( 0.176, -0.03 ) ( 0.154, -0.07 ) ( 0.112, -0.197 )
        ++ bend ( 0.112, -0.197 ) ( 0.049, -0.389 ) ( 0.147, -0.58 ) (entry 0.275 0)
        ++ List.reverse (setting -1)
        ++ List.drop 1 (bend (entry 0.49 0.1) ( -0.161, -0.594 ) ( -0.082, -0.48 ) ( -0.111, -0.341 ))
        ++ bend ( -0.111, -0.341 ) ( -0.156, -0.125 ) ( -0.268, -0.084 ) ( -0.402, -0.084 )
        ++ List.reverse (mirror hornHalf)


dartX =
    -1.266


eye =
    bend ( -1.357, 0.105 ) ( -1.349, 0.163 ) ( -1.27, 0.179 ) ( -1.188, 0.128 )
        ++ bend ( -1.188, 0.128 ) ( -1.23, 0.08 ) ( -1.305, 0.124 ) ( -1.357, 0.105 )


eyes =
    [ eye, mirror eye ]


dart : Path
dart =
    bend ( -1.635, 0.03 ) ( -1.68, 0.026 ) ( -1.68, -0.026 ) ( -1.635, -0.03 ) ++ [ ( -1.635, -0.03 ), ( -1.33, -0.061 ), ( -1.33, 0.061 ) ]



-- The flared foot is visible beneath the two openings on the staff side.


dartFoot : Path
dartFoot =
    let
        wing =
            bend ( -1.366, 0.087 ) ( -1.372, 0.146 ) ( -1.363, 0.196 ) ( -1.326, 0.19 )
                ++ bend ( -1.326, 0.19 ) ( -1.224, 0.18 ) ( -1.143, 0.112 ) ( -1.135, 0.046 )
                ++ [ ( -1.135, 0.046 ) ]
    in
    wing ++ List.reverse (mirror wing)


channels : List Path
channels =
    let
        slot =
            bend ( -1.146, 0 ) ( -1.146, 0.035 ) ( -1.107, 0.028 ) ( -1.058, 0.028 )
                ++ bend ( -1.058, 0.028 ) ( -0.43, 0.028 ) ( -0.345, 0.007 ) ( -0.21, 0.069 )
                ++ [ ( -0.21, 0.069 ), ( -0.182, 0 ) ]
    in
    [ slot ++ (slot |> List.drop 1 |> List.reverse |> List.drop 1 |> mirror)
    , bend ( -0.024, 0.23 ) ( 0.006, 0.426 ) ( 0.145, 0.733 ) ( 0.115, 0.824 )
        ++ [ ( 0.115, 0.824 ) ]
        ++ bend ( 0.036, 0.859 ) ( 0.101, 0.704 ) ( -0.068, 0.364 ) ( -0.024, 0.23 )
    , bend ( -0.047, -0.243 ) ( 0.044, -0.338 ) ( 0.032, -0.489 ) ( -0.083, -0.554 )
        ++ bend ( -0.083, -0.554 ) ( -0.012, -0.457 ) ( -0.093, -0.358 ) ( -0.047, -0.243 )
    , seatGroove -1
    , seatGroove 1
    ]


safety : Path
safety =
    arc 0.209 (degrees 32) (degrees 328) 92 ++ shift 0.177 0 (arc 0.111 (-pi / 2) (-3 * pi / 2) 36)
