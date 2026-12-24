module BenchTest exposing (suite)

import CalendarStudy
import Crown
import Dynamics
import Expect
import Test exposing (..)
import Time
import Timing
import Train


local offset epoch =
    Crown.initial |> Crown.synchronize (Time.customZone offset []) (Time.millisToPosix epoch) 21600 37.25 |> Crown.readout 37.25


suite =
    describe "Local time, calendar and timing bench"
        [ test "browser time west of UTC reads Sunday 31, 16:00 at the UTC new year" <|
            \_ ->
                let
                    a =
                        local -480 1704067200000
                in
                Expect.equal ( 16, 12, 30 ) ( a.hour, a.day, a.date )
        , test "half-hour offset rolls over to Monday 1 at midnight, not the second language" <|
            \_ ->
                let
                    a =
                        local 330 1704047400000
                in
                Expect.equal ( 0, 0, 0 ) ( a.hour, a.day, a.date )
        , test "one push advances one language and a day advances two" <|
            \_ ->
                let
                    start =
                        Crown.initial

                    update =
                        Crown.update 36000

                    pushed =
                        update Crown.Press start

                    next =
                        Crown.readout (86400 + 36000) pushed
                in
                Expect.equal ( 1, 3, 1 ) ( pushed.days, next.day, next.date )
        , test "the weekday advances on the inward stroke and stays indexed on release" <|
            \_ ->
                let
                    pushed =
                        Crown.initial |> Crown.update 36000 Crown.Press

                    sample n =
                        let
                            state =
                                List.foldl (\_ -> Crown.advance 0.01) pushed (List.repeat n ())

                            face =
                                Crown.readout 36000 state
                        in
                        ( round (100 * Crown.pushTravel state), round (100 * face.dayWheel), face.date )
                in
                Expect.equal [ ( 0, 0, 0 ), ( 100, 100, 0 ), ( 0, 100, 0 ) ] (List.map sample [ 0, 11, 23 ])
        , test "preload springs back or snaps into a detent without chattering at the threshold" <|
            \_ ->
                let
                    drag x y =
                        Crown.update 36000 (Crown.Drag x y)

                    tick =
                        Crown.advance 0.03

                    start =
                        Crown.initial

                    loaded =
                        start |> drag 24 12 |> tick

                    cancelled =
                        loaded |> Crown.update 36000 (Crown.Release False) |> tick

                    clicked =
                        loaded |> drag 38 20

                    settled =
                        clicked |> tick |> tick
                in
                Expect.all
                    [ \_ -> Expect.equal True (loaded.slide < -0.3 && loaded.position == Crown.In)
                    , \_ -> Expect.equal 0 cancelled.slide
                    , \_ -> Expect.equal ( Crown.Date, 1 ) ( clicked.position, clicked.snap )
                    , \_ -> Expect.equal ( Crown.Date, 0 ) ( settled.position, settled.slide )
                    , \_ -> Expect.equal Crown.Date (drag 32 24 settled).position
                    , \_ -> Expect.equal Crown.In (drag 14 25 settled).position
                    , \_ -> Expect.equal Crown.Time (drag 76 50 settled).position
                    ]
                    ()
        , test "a turn tolerates wobble, a pull tolerates a false start, and an inward drag presses once" <|
            \_ ->
                let
                    drag x y =
                        Crown.update 36000 (Crown.Drag x y)

                    start =
                        Crown.initial

                    press =
                        start |> drag -42 1 |> drag -90 1 |> Crown.update 36000 (Crown.Release False)

                    turn =
                        start |> Crown.update 36000 (Crown.Pull Crown.Time) |> drag 4 10 |> drag -47 55

                    pull =
                        start |> drag 2 6 |> drag 39 22
                in
                Expect.equal ( 1, ( Crown.Time, 3300 ), Crown.Date ) ( press.days, ( turn.position, turn.time ), pull.position )
        , test "the ring follows the crown within a pitch, then finishes on the next index" <|
            \_ ->
                let
                    date =
                        Crown.initial |> Crown.update 36000 (Crown.Pull Crown.Date)

                    half =
                        Crown.update 36000 (Crown.Turn 22) date

                    end =
                        Crown.update 36000 (Crown.Turn 22) half
                in
                Expect.equal ( 0, 0.5, 1 ) ( half.dates, Crown.datePhase half, end.dates )
        , test "animated date turns queue across the 31st without skipping a tooth or moving the hands" <|
            \_ ->
                let
                    date =
                        Crown.initial |> Crown.update 36000 (Crown.Pull Crown.Date)

                    click =
                        Crown.update 36000 Crown.IndexDate

                    start =
                        click { date | localDate = 30 }

                    moving =
                        Crown.advance 0.05 start

                    end =
                        List.foldl (\_ -> Crown.advance 0.05) (click moving) (List.range 1 18)
                in
                Expect.all
                    [ \_ -> Expect.equal True (Crown.datePhase moving > 0 && Crown.datePhase moving < 1)
                    , \_ -> Expect.equal ( 2, 0, 0 ) ( end.dates, end.queued, end.time )
                    , \_ -> Expect.equal 1 (modBy 31 (Crown.readout 36000 end).date)
                    , \_ -> Expect.equal date (Crown.update 79200 Crown.IndexDate date)
                    ]
                    ()
        , test "Sunday 31 changes to DOM 1 then MON 1 on the mechanical discs" <|
            \_ ->
                let
                    at minute =
                        let
                            state =
                                CalendarStudy.at 0 (CalendarStudy.State minute Crown.Dial False)

                            face =
                                Crown.readout 0 state
                        in
                        ( modBy 14 face.star, 1 + modBy 31 face.date )
                in
                Expect.equal [ ( 12, 31 ), ( 13, 1 ), ( 13, 1 ), ( 0, 1 ) ] (List.map at [ -60, 0, 60, 120 ])
        , test "backing up the hands mid-stroke holds both fractional pitches until caught" <|
            \_ ->
                let
                    start =
                        Crown.initial

                    t =
                        86400 - 600

                    reverse =
                        Crown.setHands t -1800 start

                    before =
                        Crown.readout t start

                    held =
                        Crown.readout t reverse

                    next =
                        Crown.readout (t + 2400) reverse
                in
                Expect.all
                    [ \_ -> Expect.equal True (before.datePart > 0 && before.dayPart > 0)
                    , \_ -> Expect.equal ( before.dateWheel, before.dayWheel ) ( held.dateWheel, held.dayWheel )
                    , \_ -> Expect.equal ( 1, 1 ) ( next.dateWheel, next.dayWheel )
                    ]
                    ()
        , test "playback stops at the end of the turnover study" <|
            \_ ->
                let
                    end =
                        List.foldl (\_ -> CalendarStudy.advance 0.05) (CalendarStudy.State -120 Crown.Works True) (List.range 1 600)
                in
                Expect.equal ( 150, False ) ( end.minute, end.playing )
        , test "first click sets date without moving hands" <|
            \_ ->
                let
                    s =
                        Crown.initial |> Crown.update 36000 (Crown.Pull Crown.Date) |> Crown.update 36000 (Crown.Turn 44)
                in
                Expect.equal ( 0, 1, 0 ) ( round s.time, s.dates, s.days )
        , test "reverse across 02:00 and midnight holds both discs, then the next forward pass indexes again" <|
            \_ ->
                let
                    elapsed =
                        23 * 3600

                    start =
                        Crown.initial |> Crown.update elapsed (Crown.Pull Crown.Time)

                    turn minutes =
                        Crown.update elapsed (Crown.Turn minutes)

                    forward =
                        start |> turn 240

                    back =
                        forward |> turn -240

                    display s =
                        let
                            r =
                                Crown.readout elapsed s
                        in
                        ( r.hour, r.day, r.date )
                in
                List.map display [ start, turn 60 start, forward, back, turn 240 back ]
                    |> Expect.equal [ ( 23, 0, 0 ), ( 0, 1, 1 ), ( 3, 2, 1 ), ( 23, 2, 1 ), ( 3, 4, 2 ) ]
        , test "setting back from 03:00 never sends the calendar to yesterday" <|
            \_ ->
                let
                    s =
                        Crown.initial |> Crown.setHands 10800 -14400 |> Crown.readout 10800
                in
                Expect.equal ( 23, 0, 0 ) ( s.hour, s.day, s.date )
        , test "one large setting stroke counts every forward midnight and both bilingual steps" <|
            \_ ->
                let
                    s =
                        Crown.initial |> Crown.setHands 43200 (48 * 3600) |> Crown.readout 43200
                in
                Expect.equal ( 12, 4, 2 ) ( s.hour, s.day, s.date )
        , test "the quickset window is guarded from 21:00 through 03:59" <|
            \_ ->
                let
                    s =
                        Crown.initial
                in
                Expect.equal [ False, True, True, False ] (List.map (\t -> Crown.canCorrect t s) [ 14399, 14400, 75599, 75600 ])
        , test "hands set back past midnight read the right time and guard the quickset" <|
            \_ ->
                let
                    read seconds =
                        let
                            s =
                                Crown.initial |> Crown.setHands 0 seconds

                            face =
                                Crown.readout 0 s
                        in
                        ( face.hour, face.minute, Crown.canCorrect 0 s )
                in
                Expect.equal [ ( 3, 30, False ), ( 20, 30, True ), ( 23, 59, False ) ] (List.map read [ -73800, -12600, -30 ])
        , test "date driver turns exactly once for 24 hours of indicated time" <|
            \_ ->
                Expect.within (Expect.Absolute 0.00001) (2 * pi) ((Train.motion 86400).dateWheel - (Train.motion 0).dateWheel)
        , test "scope rejects a partial pair" <| \_ -> Expect.equal Nothing (Timing.measure 21600 [])
        , test "rate trim changes the independently measured lift intervals" <|
            \_ ->
                let
                    run trim =
                        Dynamics.initial |> Dynamics.regulate trim 0 |> Dynamics.advance 21600 9 |> .history |> Timing.measure 21600
                in
                case ( run 0, run 40 ) of
                    ( Just a, Just b ) ->
                        Expect.all [ \_ -> Expect.within (Expect.Absolute 0.5) 40 (b.rate - a.rate), \_ -> Expect.within (Expect.Absolute 5) 250 a.amplitude ] ()

                    _ ->
                        Expect.fail "missing lift crossings"
        , test "moving the neutral point separates alternating beats" <|
            \_ ->
                case Dynamics.initial |> Dynamics.regulate 0 1.5 |> Dynamics.advance 21600 7 |> .history |> Timing.measure 21600 of
                    Just reading ->
                        Expect.greaterThan 0.35 reading.error

                    Nothing ->
                        Expect.fail "missing beat error"
        ]
