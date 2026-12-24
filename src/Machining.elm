module Machining exposing (bevelRing, calendarScrew, dialScrew, dialSeat, driverSlot, roundCorners, screwMeridian, spotface, springScrew, thread)

import Cad exposing (Solid(..))
import Geometry exposing (Path, Point)


{-| A straight blade bears on parallel walls below the broken edges.
The floor is above the face on the dial side, below it on the back.
-}
driverSlot : Point -> Float -> { radius : Float, width : Float, face : Float, floor : Float } -> Solid
driverSlot ( x, y ) angle cut =
    let
        depth =
            abs (cut.face - cut.floor)

        half =
            cut.width / 2

        bevel =
            min (depth * 0.16) (cut.width * 0.09)

        wall side =
            let
                inward =
                    if cut.floor > cut.face then
                        -1

                    else
                        1
            in
            [ ( inward * depth, side * half )
            , ( inward * bevel, side * half )
            , ( 0, side * (half + bevel) )
            , ( -inward * 0.04, side * (half + bevel) )
            ]
    in
    Transform
        { x = x
        , y = y
        , z = cut.face
        , rz = angle
        , solid =
            AlongX 0
                (Prism
                    { outline = wall -1 ++ List.reverse (wall 1)
                    , holes = []
                    , zMin = -cut.radius - 0.07
                    , height = 2 * cut.radius + 0.14
                    }
                )
        }


{-| Revolved thread envelope. Fit whole pitches to the bearing face so
the final flank meets the head even on a short or inverted shank.
-}
thread : Float -> Float -> Float -> Float -> Float -> List Point
thread tip clampZ minor major nominalPitch =
    let
        count =
            max 1 (round (abs (clampZ - tip) / nominalPitch))

        pitch =
            (clampZ - tip) / toFloat count

        ridge i =
            let
                z =
                    tip + toFloat i * pitch
            in
            [ ( minor, z ), ( major, z + 0.45 * pitch ), ( major, z + 0.55 * pitch ) ]
    in
    List.concatMap ridge (List.range 0 (count - 1)) ++ [ ( minor, clampZ ) ]



-- Catalogue p. 4 identifies shared fasteners; sizes are fitted estimates.


calendarScrew : Point -> Float -> Solid
calendarScrew point face =
    dialScrew point { face = face, seat = face + 0.125, tip = face + 0.55, head = 0.55, major = 0.225, pitch = 0.1 }


springScrew : Point -> Float -> Solid
springScrew point face =
    dialScrew point { face = face, seat = face + 0.071, tip = face + 0.84, head = 0.56, major = 0.3, pitch = 0.14 }


{-| A single meridian joins the head to the thread, facing the dial.
-}
dialScrew : Point -> { face : Float, seat : Float, tip : Float, head : Float, major : Float, pitch : Float } -> Solid
dialScrew ( x, y ) s =
    let
        h =
            s.seat - s.face

        r =
            s.head

        edge =
            min 0.024 (0.22 * h)

        minor =
            s.major * 0.82

        neck =
            if r == 0.55 then
                [ ( 0.334, s.seat ), ( 0.368, s.seat - 0.054 ), ( r - edge, s.seat - 0.054 ), ( r, s.seat - 0.061 ) ]

            else
                [ ( r - edge, s.seat ), ( r, s.seat - edge ) ]

        body =
            Revolve
                { x = x
                , y = y
                , z = 0
                , profile =
                    [ ( 0, s.tip ), ( minor * 0.88, s.tip ) ]
                        ++ thread (s.tip - 0.028) s.seat minor s.major s.pitch
                        ++ neck
                        ++ [ ( r, s.face + edge ), ( r - edge, s.face + 0.004 ), ( r - 2 * edge, s.face ), ( 0, s.face ) ]
                }

        depth =
            if r == 0.55 then
                0.063

            else
                h * 0.74

        slot =
            driverSlot ( x, y ) 0 { radius = r, width = 0.31 * r, face = s.face, floor = s.face + depth }
    in
    Cut body [ slot ]


screwMeridian : { zTip : Float, zClamp : Float, zTop : Float, rMajor : Float, rMinor : Float, pitch : Float, rHead : Float, chamfer : Float } -> List Point
screwMeridian cfg =
    [ ( 0, cfg.zTip ), ( cfg.rMinor * 0.85, cfg.zTip ) ]
        ++ thread (cfg.zTip + 0.06) cfg.zClamp cfg.rMinor cfg.rMajor cfg.pitch
        ++ [ ( cfg.rHead - 0.02, cfg.zClamp )
           , ( cfg.rHead, cfg.zClamp + 0.02 )
           , ( cfg.rHead, cfg.zTop - cfg.chamfer )
           , ( cfg.rHead - cfg.chamfer * 0.4, cfg.zTop - cfg.chamfer * 0.25 )
           , ( cfg.rHead - cfg.chamfer * 1.3, cfg.zTop )
           , ( 0, cfg.zTop )
           ]


{-| Tangent arcs at the survey stations of non-mating, stamped outlines.
Keep precisely located bearing bores independent of the blends.
-}
roundCorners : Float -> Path -> Path
roundCorners fraction points =
    let
        blend ( ax, ay ) ( x, y ) ( bx, by ) =
            let
                point i =
                    let
                        t =
                            toFloat i / 7

                        s =
                            1 - t
                    in
                    ( x + fraction * (s * s * (ax - x) + t * t * (bx - x)), y + fraction * (s * s * (ay - y) + t * t * (by - y)) )
            in
            List.map point (List.range 0 7)
    in
    List.map3 blend (List.drop (List.length points - 1) points ++ points) points (List.drop 1 points ++ List.take 1 points)
        |> List.concat


bevelRing : Point -> Float -> Float -> Float -> Float -> Float -> Solid
bevelRing ( x, y ) z bore radius height bevel =
    Revolve
        { x = x
        , y = y
        , z = z
        , profile =
            [ ( bore, bevel )
            , ( bore + bevel, 0 )
            , ( radius - bevel, 0 )
            , ( radius, bevel )
            , ( radius, height - bevel )
            , ( radius - bevel, height )
            , ( bore + bevel, height )
            , ( bore, height - bevel )
            ]
        }


dialSeat : Point -> Float -> Float -> Float -> Solid
dialSeat ( x, y ) face pilot rim =
    Revolve { x = x, y = y, z = 0, profile = [ ( 0, face - 0.04 ), ( rim, face - 0.04 ), ( rim, face ), ( rim - 0.04, face + 0.04 ), ( rim - 0.04, face + 0.062 ), ( pilot + 0.06, face + 0.062 ), ( pilot, face + 0.122 ), ( 0, face + 0.122 ) ] }


spotface : Point -> Float -> Float -> Float -> Solid
spotface ( x, y ) top radius depth =
    Cylinder { x = x, y = y, zMin = top - depth, height = depth + 0.02, radius = radius, bore = 0 }
