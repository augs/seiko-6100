module MeshTest exposing (suite)

import Cycloid
import Expect
import Geometry exposing (Path, Point, tau)
import Test exposing (..)
import Train exposing (Pair)



-- Work in modules so the same clearance tolerance applies to every arbor pair.


segment ( x, y ) ( a, b ) =
    { x = x, y = y, dx = a - x, dy = b - y, left = min x a, right = max x a, low = min y b, high = max y b }


segments path =
    List.map2 segment path (List.drop 1 path)


squaredDistance s x y =
    let
        t =
            clamp 0 1 (((x - s.x) * s.dx + (y - s.y) * s.dy) / (s.dx * s.dx + s.dy * s.dy))
    in
    (x - s.x - s.dx * t) ^ 2 + (y - s.y - s.dy * t) ^ 2


check a b gap =
    if a.right + 0.05 < b.left || a.left - 0.05 > b.right || a.high + 0.05 < b.low || a.low - 0.05 > b.high then
        gap

    else
        let
            den =
                a.dx * b.dy - a.dy * b.dx

            u =
                ((b.x - a.x) * b.dy - (b.y - a.y) * b.dx) / den

            v =
                ((b.x - a.x) * a.dy - (b.y - a.y) * a.dx) / den
        in
        if abs den > 1.0e-12 && u >= 0 && u <= 1 && v >= 0 && v <= 1 then
            -1

        else
            min gap (min (squaredDistance a b.x b.y) (squaredDistance b a.x a.y))



-- Only edges near the other wheel's addendum can engage.


nearby teeth mate sign angle outline =
    let
        r =
            toFloat teeth / 2

        other =
            toFloat mate / 2

        limit =
            (Cycloid.dimensions mate teeth).tip + 0.09

        transform ( x, y ) =
            ( sign * (cos angle * x - sin angle * y - r), sign * (sin angle * x + cos angle * y) )

        close ( x, y ) =
            (x - sign * other) ^ 2 + y ^ 2 < limit ^ 2
    in
    List.map transform outline |> segments |> List.filter (\s -> close ( s.x, s.y ) || close ( s.x + s.dx, s.y + s.dy ))


cycle : Pair -> List Float
cycle pair =
    let
        a =
            pair.wheel

        b =
            pair.pinion

        strip n other =
            let
                shape =
                    Cycloid.tooth n other |> List.drop 1

                turn i =
                    let
                        t =
                            tau * toFloat i / toFloat n
                    in
                    List.map (\( x, y ) -> ( x * cos t - y * sin t, x * sin t + y * cos t )) shape
            in
            List.concatMap turn (List.range -3 3)

        first =
            strip a b

        second =
            strip b a

        sample i =
            let
                angle =
                    tau * (toFloat i / 96 - 0.5) / toFloat a

                driven =
                    Train.mesh { pair | offset = ( 1, 0 ) } angle - pi

                left =
                    nearby a b 1 angle first

                right =
                    nearby b a -1 driven second
            in
            List.foldl (\s best -> List.foldl (check s) best right) 100 left
    in
    List.map sample (List.range 0 95)


verify pair =
    test
        ((if pair == Train.dateWheel then
            "Date drive "

          else
            ""
         )
            ++ String.fromInt pair.wheel
            ++ " : "
            ++ String.fromInt pair.pinion
            ++ " — no interference or lost contact over one pitch"
        )
    <|
        \_ ->
            let
                gaps =
                    cycle pair

                collisions =
                    List.indexedMap Tuple.pair gaps |> List.filter (\( _, gap ) -> gap < 0) |> List.map Tuple.first

                worst =
                    List.maximum gaps |> Maybe.withDefault 100 |> sqrt
            in
            Expect.all [ \_ -> Expect.equal [] collisions, \_ -> Expect.lessThan 0.03 worst ] ()


suite =
    describe "Cycloidal engagement" (List.map verify [ Train.barrel, Train.center, Train.third, Train.fourth 21600, Train.fourth 28800, Train.cannon, Train.hour, Train.calendar, Train.dateWheel, Train.automatic, Train.winding ])
