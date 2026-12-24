module Wheel exposing (cut, face, window)

import Cycloid
import Geometry exposing (..)



-- A tangent blend at each corner keeps the webs wide at their roots.


window : Float -> Int -> Float -> Path
window r count center =
    let
        inner =
            (if count == 4 then
                0.3

             else
                0.29
            )
                * r

        outer =
            0.835 * r

        half =
            pi / toFloat count

        a =
            half - 0.27

        b =
            half - 0.085

        p d angle =
            polar d (center + angle)

        edge sign =
            curve (p inner (sign * (a - 0.11))) (p inner (sign * a)) (p (inner + 0.012 * r) (sign * a)) (p (inner + 0.066 * r) (sign * a))
                ++ curve (p (outer - 0.08 * r) (sign * b)) (p (outer - 0.022 * r) (sign * b)) (p outer (sign * b)) (p outer (sign * (b - 0.071)))
    in
    edge -1
        ++ (arc outer (center - b + 0.071) (center + b - 0.071) 40 |> List.drop 1 |> List.take 39)
        ++ List.reverse (edge 1)
        ++ (arc inner (center + a - 0.11) (center - a + 0.11) 20 |> List.drop 1 |> List.take 19)


cut : Int -> Int -> Float -> Float -> Material -> Int -> Node
cut n mate r h mat spokes =
    let
        unit =
            2 * r / toFloat n
    in
    insetPlate h
        (0.038 * unit)
        mat
        (Cycloid.outline n mate r)
        (repeat spokes (\a _ -> window r spokes a))


face : Float -> Float -> Material -> Material -> List Node
face radius z shadow light =
    let
        groove r w material =
            at 0 0 z [ insetPlate 0.003 (0.12 * w) material (circle r) [ circle (r - w) ] ]
    in
    [ groove (radius * 0.866) (radius * 0.007) shadow, groove (radius * 0.876) (radius * 0.004) light, groove (radius * 0.222) (radius * 0.009) light ]
