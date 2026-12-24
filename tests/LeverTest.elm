module LeverTest exposing (suite)

import Contact
import Expect
import Geometry exposing (Path, Point, polar, repeat, tau)
import Lever exposing (Phase(..))
import PalletFork
import Test exposing (..)
import Train


rotate a ( x, y ) =
    ( x * cos a - y * sin a, x * sin a + y * cos a )


edges points =
    List.map2 Tuple.pair points (List.drop 1 points ++ List.take 1 points)


distance ( x, y ) ( ( a, b ), ( c, d ) ) =
    let
        dx =
            c - a

        dy =
            d - b

        t =
            clamp 0 1 (((x - a) * dx + (y - b) * dy) / (dx * dx + dy * dy))
    in
    sqrt ((x - a - dx * t) ^ 2 + (y - b - dy * t) ^ 2)


clearance path p =
    List.map (distance p) path |> List.minimum |> Maybe.withDefault 999


inside path ( x, y ) =
    let
        crossing ( ( a, b ), ( c, d ) ) =
            (b > y) /= (d > y) && x < a + (y - b) * (c - a) / (d - b)
    in
    modBy 2 (List.length (List.filter crossing path)) == 1



-- Sample actual polygon vertices in the mating part's local coordinates.
-- Contact between facets is allowed within 0.00001 movement units.


penetrates path point =
    inside path point && clearance path point > 0.00001


inFork sample ( x, y ) =
    rotate -sample.fork ( x + Contact.spacing, y )


wheel sample =
    repeat 15 (\a _ -> Lever.tooth (sample.escape + a)) |> List.concat |> List.map (inFork sample)


entry =
    edges (Lever.pallet -1)


exit =
    edges (Lever.pallet 1)


clearStones sample =
    let
        profile =
            wheel sample

        outline =
            edges profile
    in
    not (List.any (\point -> penetrates entry point || penetrates exit point) profile || List.any (penetrates outline) (Lever.pallet -1 ++ Lever.pallet 1))


clearSettings sample =
    let
        profile =
            wheel sample

        blade =
            edges profile

        clear side =
            let
                setting =
                    PalletFork.cheek side

                rim =
                    edges setting
            in
            not (List.any (penetrates rim) profile || List.any (penetrates blade) setting)
    in
    clear -1 && clear 1


touch sample =
    let
        shape =
            edges (wheel sample)

        tips =
            repeat 15 (\a _ -> inFork sample (rotate (sample.escape + a) Contact.leading))

        on side =
            let
                faces =
                    if side < 0 then
                        entry

                    else
                        exit
            in
            List.any (\p -> clearance faces p < 0.00001) tips || clearance shape (Contact.stone side).discharge < 0.00001
    in
    case sample.phase of
        Drop ->
            not (on sample.side || on -sample.side)

        Locked ->
            on -sample.side && not (on sample.side)

        _ ->
            on sample.side && not (on -sample.side)


pinClears sample =
    let
        center =
            Lever.pin sample.balance |> rotate -sample.fork
    in
    clearance (edges PalletFork.outline) center >= 0.04 && not (inside (edges PalletFork.outline) center)


guardClears sample =
    let
        fixed =
            edges PalletFork.safety

        point p =
            let
                ( x, y ) =
                    rotate sample.fork p
            in
            rotate -sample.balance ( x + Lever.distance, y )
    in
    not (List.any (penetrates fixed) (List.map point PalletFork.dart))


sampled arc count predicate =
    let
        times =
            List.range 0 count |> List.map (\i -> Lever.studyTime arc (2 * toFloat i / toFloat count))
    in
    List.filter (\t -> not (predicate (Lever.sample arc t))) times |> List.take 3 |> Expect.equal []


close =
    Expect.within (Expect.Absolute 1.0e-8)


suite =
    describe "Seiko study · roller and escapement"
        [ test "roller stays clear of the horns through both unlocked arcs at 300°" <| \_ -> sampled (degrees 300) 2400 pinClears
        , test "the guard dart passes only through the crescent" <| \_ -> sampled (degrees 300) 1200 guardClears
        , test "one pallet remains in contact except during the two drops" <| \_ -> sampled Lever.amplitude 600 touch
        , test "club teeth clear both pallet outlines throughout the cycle" <| \_ -> sampled Lever.amplitude 500 clearStones
        , test "club teeth clear both metal settings throughout the cycle" <| \_ -> sampled Lever.amplitude 500 clearSettings
        , test "each bank is exactly five degrees from neutral at 53° lift" <| \_ -> Expect.all [ \_ -> close 0 (Lever.strokeAt -1 (degrees -26.5)), \_ -> close 1 (Lever.strokeAt -1 (degrees 26.5)), \_ -> close 0.5 (Lever.strokeAt 1 0) ] ()
        , test "the wheel recoils on unlock, impulses ten degrees, then drops two" <| \_ -> Expect.all [ \_ -> close -0.22 (Lever.advance 1 0.14), \_ -> close 10 (Lever.advance -1 0.94), \_ -> close 12 (Lever.advance 1 1) ] ()
        , test "the pinion and escape wheel share the same arbor throughout lift" <|
            \_ ->
                let
                    start =
                        (Train.angles 21600 0).escape

                    matches t =
                        abs (((Train.angles 21600 t).escape - start) - ((Lever.sample Lever.amplitude t).escape - Lever.reference)) < 1.0e-8
                in
                List.all (\i -> matches (Lever.studyTime Lever.amplitude (toFloat i / 120))) (List.range 0 240) |> Expect.equal True
        , test "after 30 beats the escape wheel has made one turn" <| \_ -> close tau (Lever.reference - (Lever.sample Lever.amplitude 30).escape)
        ]
