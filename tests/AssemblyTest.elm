module AssemblyTest exposing (suite)

import CadScene
import Catalogue
import Dict
import Expect
import Exploded
import Json.Decode as D
import Json.Encode as E
import Movement
import Test exposing (..)
import Viewport


near a b =
    abs (a - b) < 0.00001


suite =
    describe "Scene assembly"
        [ test "reference views request each modeled service step exactly once" <|
            \_ ->
                CadScene.layers
                    |> List.concatMap (\( _, _, items ) -> List.filterMap (D.decodeValue (D.field "cadStep" D.int) >> Result.toMaybe) items)
                    |> Expect.equal (0 :: List.filter ((/=) 1) Catalogue.numbers)
        , test "guide metadata and both page sets cover the 32 retained 61A parts" <|
            \_ ->
                List.map .number Catalogue.entries
                    |> Expect.equal [ 1, 2, 3, 14, 23, 24, 28, 29, 30, 31, 32, 33, 34, 35, 36, 37, 38, 39, 42, 43, 44, 45, 46, 47, 48, 49, 50, 51, 52, 53, 55, 56 ]
        , test "service navigation follows the winding-stem figure number and 61A part code" <| \_ -> Expect.equal ( 55, 53, "354 615" ) ( Catalogue.next 53, Catalogue.previous 55, (Catalogue.get 55).code )
        , test "full stack keeps fine control and doubles the maximum layer spacing" <|
            \_ ->
                let
                    v =
                        Viewport.initial

                    spacing i =
                        let
                            frame =
                                Exploded.frame { v | spread = toFloat i / 100 } Exploded.initial
                        in
                        D.decodeValue (D.field "spacing" D.float) (E.object frame) |> Result.withDefault -1

                    samples =
                        List.map spacing (List.range 0 100)
                in
                Expect.equal True
                    (near (spacing 0) 0
                        && near (spacing 60) 0.6
                        && near (spacing 100) 2
                        && List.all identity (List.map2 (<) samples (List.drop 1 samples))
                    )
        , test "seat action closes all gaps and the fasteners always clear the cock during withdrawal" <|
            \_ ->
                let
                    valid i =
                        let
                            offsets =
                                Exploded.layout Exploded.Seat (toFloat i / 100) |> Dict.fromList

                            z n =
                                Dict.get n offsets |> Maybe.withDefault -100
                        in
                        z 32 >= z 33 && z 33 >= z 34 && z 34 >= z 46 && z 46 >= z 0 && (i > 0 || z 32 == 0)
                in
                List.all valid (List.range 0 100) |> Expect.equal True
        , test "the lamp eases to the pointer and stays put without further motion" <|
            \_ ->
                let
                    aim x state =
                        Viewport.update 0 (Viewport.Light x 400) False "all" state |> Tuple.first

                    tick =
                        Viewport.advance 0.016 False

                    start =
                        Viewport.initial |> aim 900

                    first =
                        tick start

                    settled =
                        List.foldl (\_ -> tick) first (List.range 1 64)

                    returning =
                        settled |> aim 100 |> tick
                in
                Expect.all
                    [ \_ -> Expect.equal True (first.spot.x > 0 && first.spot.x < 0.8)
                    , \_ -> Expect.equal settled.lightTarget (tick settled).spot
                    , \_ -> Expect.equal True (returning.spot.x > 0 && returning.spot.x < settled.spot.x)
                    ]
                    ()
        , test "a running or paused flip converges instead of alternating at the half-turn" <|
            \_ ->
                let
                    settle elapsed v =
                        Viewport.advance elapsed False v

                    start =
                        Viewport.reset False Viewport.initial

                    end =
                        List.foldl settle start (List.repeat 15 [ 0.013, 0.025, 0.01, 0.021, 0.016 ] |> List.concat)
                in
                Expect.equal True (near end.x 0 && near end.y 0 && end.aim == Nothing)
        ]
