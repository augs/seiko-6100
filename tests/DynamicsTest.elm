module DynamicsTest exposing (suite)

import Dynamics as D
import Expect
import Lever
import Test exposing (..)


run =
    D.advance 21600


at amplitude =
    D.setAmplitude (degrees amplitude) D.initial


coast =
    D.tuning False 1 D.initial


suite : Test
suite =
    describe "Balance dynamics"
        [ test "undriven amplitude follows the Q=180 decay envelope" <|
            \_ ->
                let
                    observed =
                        D.amplitude (run 3 coast)

                    expected =
                        Lever.amplitude * e ^ (-18 * pi / 360)
                in
                Expect.within (Expect.Absolute 0.001) expected observed
        , test "a powered 3 Hz movement settles near 250° without clamping" <|
            \_ ->
                let
                    low =
                        D.amplitude (run 42 (at 90))

                    high =
                        D.amplitude (run 42 (at 300))
                in
                Expect.all [ \_ -> Expect.greaterThan (degrees 247) low, \_ -> Expect.lessThan (degrees 253) high, \_ -> Expect.lessThan high low ] ()
        , test "excess friction reduces the equilibrium amplitude" <|
            \_ ->
                D.tuning True 4 D.initial |> run 18 |> D.amplitude |> Expect.within (Expect.Absolute (degrees 1)) (degrees 125)
        , test "no drive work before unlock, and negative work during draw" <|
            \_ ->
                let
                    free =
                        run (0.43 / 6) D.initial

                    unlock =
                        run (0.47 / 6) D.initial

                    impulse =
                        run (0.51 / 6) D.initial

                    drop =
                        run (0.54 / 6) D.initial

                    locked =
                        run (0.9 / 6) D.initial
                in
                Expect.all [ \_ -> Expect.within (Expect.Absolute 0.000001) 0 free.work, \_ -> Expect.lessThan 0 unlock.work, \_ -> Expect.greaterThan 0 impulse.work, \_ -> Expect.within (Expect.Absolute 0.000001) drop.work locked.work ] ()
        , test "angular energy balances drive input and losses across turns" <|
            \_ ->
                let
                    final =
                        run 6 (at 120)

                    change =
                        List.foldl (\beat sum -> sum + beat.work - beat.lost) (final.work - final.lost) final.history
                in
                Expect.within (Expect.Absolute 1.0e-7) change (D.totalEnergy final - D.totalEnergy (at 120))
        , test "drive restoration reverses decay" <|
            \_ ->
                let
                    weak =
                        run 12 coast

                    recovered =
                        run 3 (D.tuning True 1 weak)
                in
                Expect.greaterThan (D.amplitude weak) (D.amplitude recovered)
        , test "insufficient amplitude stops the train at a bank; a nudge restarts it" <|
            \_ ->
                let
                    stopped =
                        run 10 (D.tuning False 6 coast)

                    restored =
                        run 1 (D.tuning True 1 stopped)

                    running =
                        run 1 (D.nudge restored)
                in
                Expect.all [ \_ -> Expect.equal True stopped.stalled, \_ -> Expect.equal (D.sample stopped) (D.sample restored), \_ -> Expect.greaterThan stopped.half running.half ] ()
        , test "changing frame boundaries does not skip impulse work" <|
            \_ ->
                let
                    many =
                        List.foldl (\_ s -> run (1 / 60) s) D.initial (List.range 1 180)

                    once =
                        run 3 D.initial
                in
                Expect.within (Expect.Absolute 0.0001) (D.amplitude once) (D.amplitude many)
        ]
