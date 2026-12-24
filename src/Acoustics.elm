module Acoustics exposing (State, advance, bank, crownClick, events, initial, toggle)

import Dynamics
import Geometry exposing (tau)
import Json.Encode as E


type alias State =
    { enabled : Bool, seq : Int, queue : E.Value }


initial : State
initial =
    { enabled = False, seq = 0, queue = E.object [ ( "seq", E.int 0 ), ( "events", E.list identity [] ) ] }


toggle s =
    { initial | enabled = not s.enabled, seq = s.seq }


sampleRate =
    44100



-- Damped partials for the jewel, pallet and banking impacts. The two banks
-- differ slightly in pitch and decay; these are synthesized, not recordings.


voice index =
    let
        ( fundamental, decay, brightness ) =
            case modBy 3 index of
                0 ->
                    ( 3010, 0.0032, 0.6 )

                1 ->
                    ( 5370, 0.0013, 0.83 )

                _ ->
                    ( 1970, 0.0068, 0.4 )

        pitch =
            if index < 3 then
                1

            else
                0.878

        sample i =
            let
                t =
                    toFloat i / sampleRate

                phase =
                    tau * t * fundamental * pitch

                ring harmonic damping =
                    sin (phase * harmonic) * e ^ (-t * damping / decay)

                body =
                    ring 1 1 + brightness * ring 1.72 1.65 + 0.46 * ring 2.43 2.3 + 0.24 * ring 0.49 0.91
            in
            0.32 * body * (1 - e ^ (-t * 64000))
    in
    E.list (E.float << sample) (List.range 0 2204)



-- Synthesized metallic detent clicks for crown pull-out (6), push-in (7), and day/date jumper (8).


detentVoice index =
    let
        cfg =
            case index of
                6 ->
                    -- Pull OUT: crisp bright setting-lever spring detent snap
                    { f1 = 3850, f2 = 1680, d1 = 0.0024, d2 = 0.0042, amp = 0.52 }

                7 ->
                    -- Push IN: deeper solid metallic case-tube detent click
                    { f1 = 2240, f2 = 920, d1 = 0.003, d2 = 0.0058, amp = 0.58 }

                _ ->
                    -- Push Day / Date jumper: snappy spring-loaded star click
                    { f1 = 4420, f2 = 2180, d1 = 0.0018, d2 = 0.0034, amp = 0.48 }

        sample i =
            let
                t =
                    toFloat i / sampleRate

                attack =
                    1 - e ^ (-t * 95000)

                primary =
                    sin (tau * cfg.f1 * t) * e ^ (-t / cfg.d1) + 0.55 * sin (tau * cfg.f1 * 1.63 * t) * e ^ (-t / (cfg.d1 * 0.65))

                body =
                    0.48 * sin (tau * cfg.f2 * t) * e ^ (-t / cfg.d2)
            in
            cfg.amp * attack * (primary + body)
    in
    E.list (E.float << sample) (List.range 0 2204)


bank : E.Value
bank =
    E.object [ ( "rate", E.float sampleRate ), ( "samples", E.list identity (List.map voice (List.range 0 5) ++ List.map detentVoice [ 6, 7, 8 ]) ) ]


crownClick : Int -> State -> State
crownClick clip sound =
    if not sound.enabled then
        sound

    else
        let
            nextSeq =
                sound.seq + 1

            hit c delay gain =
                E.object [ ( "clip", E.int c ), ( "delay", E.float delay ), ( "gain", E.float gain ) ]

            seq =
                case clip of
                    6 ->
                        [ hit 6 0.0 0.72, hit 8 0.012 0.24 ]

                    7 ->
                        [ hit 7 0.0 0.8 ]

                    _ ->
                        [ hit 8 0.0 0.65 ]
        in
        { sound | seq = nextSeq, queue = E.object [ ( "seq", E.int nextSeq ), ( "events", E.list identity seq ) ] }


events : Float -> Dynamics.State -> Dynamics.State -> List { clip : Int, delay : Float, gain : Float }
events seconds before after =
    let
        position s =
            toFloat s.half + (Dynamics.sample s).stroke

        start =
            position before

        end =
            position after

        strength =
            clamp 0.16 1 (Dynamics.amplitude after / degrees 250)

        strike half ( index, phase, volume ) =
            let
                t =
                    toFloat half + phase
            in
            if start < t && end >= t then
                Just { clip = 3 * modBy 2 half + index, delay = seconds * (t - start) / (end - start), gain = strength * volume }

            else
                Nothing

        contacts half =
            List.filterMap (strike half)
                [ ( 0, 0.01, 0.18 )
                , ( 1
                  , 0.14
                  , if after.drive && after.reserve > 0 then
                        0.135

                    else
                        0.025
                  )
                , ( 2, 0.9999, 0.29 )
                ]
    in
    if end <= start then
        []

    else
        List.concatMap contacts (List.range before.half after.half)


advance seconds before after sound =
    if not sound.enabled then
        sound

    else
        let
            encode event =
                E.object [ ( "clip", E.int event.clip ), ( "delay", E.float event.delay ), ( "gain", E.float event.gain ) ]
        in
        case events seconds before after of
            [] ->
                sound

            hits ->
                let
                    nextSeq =
                        sound.seq + 1
                in
                { sound | seq = nextSeq, queue = E.object [ ( "seq", E.int nextSeq ), ( "events", E.list encode hits ) ] }
