module CadFrame exposing (autoXY, backMm, barrelXY, circlePath, congeArc, crownXY, escXY, reductionXY, roundedRect, sampleEvery, scaleMm, scalePath, thirdXY, toMm, translatePath)

{-| The movement frame in millimetres, shared by every CAD subsystem.
-}

import Geometry exposing (Path, Point, polar, tau)
import Layout


scaleMm : Float
scaleMm =
    27.4 / 20.0


toMm : Point -> Point
toMm ( x, y ) =
    ( x * scaleMm, y * scaleMm )


backMm : Float -> Float -> Point
backMm x y =
    toMm (Layout.back x y)


barrelXY : Point
barrelXY =
    toMm Layout.barrel


thirdXY : Point
thirdXY =
    toMm Layout.third


escXY : Point
escXY =
    toMm Layout.escape


autoXY : Point
autoXY =
    toMm Layout.automatic


reductionXY : Point
reductionXY =
    toMm Layout.reduction


crownXY : Point
crownXY =
    toMm Layout.crownWheel


scalePath : Float -> Path -> Path
scalePath s =
    List.map (\( x, y ) -> ( x * s, y * s ))


translatePath : Point -> Path -> Path
translatePath ( dx, dy ) =
    List.map (\( x, y ) -> ( x + dx, y + dy ))


circlePath : Int -> Float -> Path
circlePath n r =
    List.range 0 (n - 1)
        |> List.map (\i -> polar r (tau * toFloat i / toFloat n))


sampleEvery : Int -> List a -> List a
sampleEvery step xs =
    xs
        |> List.indexedMap Tuple.pair
        |> List.filter (\( i, _ ) -> modBy step i == 0)
        |> List.map Tuple.second


congeArc : Int -> Float -> Float -> Float -> Float -> Float -> Path
congeArc steps rCenter zCenter radius a0 a1 =
    List.range 0 steps
        |> List.map
            (\i ->
                let
                    a =
                        a0 + (a1 - a0) * toFloat i / toFloat steps
                in
                ( rCenter + radius * cos a, zCenter + radius * sin a )
            )


roundedRect : Int -> Float -> Float -> Float -> Path
roundedRect steps w h r =
    let
        a =
            w / 2 - r

        b =
            h / 2 - r

        arcPts cx cy start =
            List.range 0 steps
                |> List.map
                    (\i ->
                        let
                            t =
                                start + (pi / 2) * toFloat i / toFloat steps
                        in
                        ( cx + r * cos t, cy + r * sin t )
                    )
    in
    arcPts a b 0 ++ arcPts -a b (pi / 2) ++ arcPts -a -b pi ++ arcPts a -b (3 * pi / 2)
