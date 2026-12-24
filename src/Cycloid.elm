module Cycloid exposing (cadOutline, dimensions, outline, tooth)

import Geometry exposing (Path, Point, polar, repeat, rotatePoint)


{-| The two flanks must use the SAME rolling circle. Its outside trace on
one pitch circle is conjugate to its inside trace on the other. Distances
in this module are in modules (pitch diameter / tooth count).
-}
trace : Float -> Float -> Float -> Point
trace radius roller s =
    let
        a =
            s / radius

        b =
            a + s / roller
    in
    ( (radius + roller) * cos a - roller * cos b
    , (radius + roller) * sin a - roller * sin b
    )


length ( x, y ) =
    sqrt (x * x + y * y)


travel teeth =
    if teeth < 10 then
        1.58

    else
        1.85


dimensions : Int -> Int -> { pitch : Float, roller : Float, tip : Float, root : Float, roll : Float, rootRoll : Float }
dimensions teeth mate =
    let
        pitch =
            toFloat teeth / 2

        other =
            toFloat mate / 2

        roller =
            min 2 (min pitch other / 2)

        tip =
            length (trace pitch roller (travel teeth))

        clearance =
            0.13

        root =
            pitch - (length (trace other roller (travel mate)) - other) - clearance

        rootRoll =
            roller * acos (1 - (pitch ^ 2 - root ^ 2) / (2 * roller * (pitch - roller)))
    in
    { pitch = pitch, roller = roller, tip = tip, root = root, roll = travel teeth, rootRoll = rootRoll }



-- Blend the tip and the bottom land into the working flanks, away from contact.


blend : Point -> Point -> Point -> Path
blend ( ax, ay ) ( bx, by ) ( cx, cy ) =
    let
        point i =
            let
                t =
                    toFloat i / 4

                coord a b c =
                    (1 - t) ^ 2 * a + 2 * t * (1 - t) * b + t ^ 2 * c
            in
            ( coord ax bx cx, coord ay by cy )
    in
    List.map point (List.range 0 4)


angle ( x, y ) =
    atan2 y x



-- A half-tooth runs from the crown to the middle of the next space.


profile : Int -> Int -> Path
profile teeth mate =
    let
        d =
            dimensions teeth mate

        half =
            (pi / 4 - 0.003) / d.pitch

        head s =
            trace d.pitch d.roller s |> (\( x, y ) -> rotatePoint half ( x, -y ))

        foot s =
            trace d.pitch -d.roller s |> rotatePoint half

        topAngle =
            angle (head d.roll)

        endAngle =
            angle (foot d.rootRoll)

        end =
            pi / toFloat teeth

        atTop =
            polar d.tip (topAngle - min (topAngle * 0.42) (0.092 / d.tip))

        atRoot =
            polar d.root (endAngle + min ((end - endAngle) * 0.48) (0.1 / d.root))

        headLimit =
            d.roll - 0.065

        footLimit =
            d.rootRoll - 0.085

        crown =
            blend atTop (head d.roll) (head headLimit)

        fillet =
            blend (foot footLimit) (foot d.rootRoll) atRoot
    in
    [ polar d.tip 0, polar d.tip (angle atTop / 2) ]
        ++ crown
        ++ List.map (\i -> head (headLimit * toFloat (10 - i) / 10)) (List.range 1 10)
        ++ List.map (\i -> foot (footLimit * toFloat i / 10)) (List.range 1 9)
        ++ fillet
        ++ [ polar d.root ((angle atRoot + end) / 2), polar d.root end ]


tooth teeth mate =
    let
        half =
            profile teeth mate
    in
    List.reverse (List.map (\( x, y ) -> ( x, -y )) (List.drop 1 half)) ++ half


{-| Keep the diagram's tip, pitch, root and curved flanks. Each chord
becomes a separate ruled face in the STEP export.
-}
cadOutline : Int -> Int -> Float -> Path
cadOutline teeth mate pitchRadius =
    let
        half =
            profile teeth mate
                |> List.indexedMap Tuple.pair
                |> List.filter (\( i, _ ) -> List.member i [ 0, 3, 6, 10, 13, 16, 21, 25, 28, 31, 32 ])
                |> List.map Tuple.second

        section =
            List.reverse (List.map (\( x, y ) -> ( x, -y )) (List.drop 1 half)) ++ half
    in
    repeatProfile teeth pitchRadius section


outline : Int -> Int -> Float -> Path
outline teeth mate pitchRadius =
    repeatProfile teeth pitchRadius (tooth teeth mate)


repeatProfile teeth pitchRadius points =
    let
        unit =
            2 * pitchRadius / toFloat teeth

        section =
            points |> List.drop 1 |> List.map (\( x, y ) -> ( x * unit, y * unit ))
    in
    repeat teeth (\a _ -> List.map (rotatePoint a) section) |> List.concat
