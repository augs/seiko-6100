module Crown exposing (Action(..), Cover(..), Position(..), State, adjusted, advance, canCorrect, datePhase, dayName, detentIndex, initial, keylessPanel, labels, moving, panel, pushTravel, readout, setHands, synchronize, update)

import CalendarIndex
import Geometry exposing (eased)
import Html exposing (Html, button, div, span, text)
import Html.Attributes exposing (class, disabled)
import Html.Events exposing (onClick)
import Time


type Grip
    = Idle
    | Turning Float
    | Sliding Int Float
    | Pushed


type Position
    = In
    | Date
    | Time


type Cover
    = Dial
    | Discs
    | Works
    | Driver
    | Bare


type alias State =
    { position : Position, slide : Float, grip : Grip, snap : Float, epoch : Float, localDay : Int, localDate : Int, time : Float, calendar : Maybe { days : Int, dates : Int, dayFloor : Float, dateFloor : Float, at : Float, reverse : Bool }, dates : Int, days : Int, progress : Float, queued : Float, pressed : Float, blocked : Float, reverseTurns : Float, cover : Cover }


type Action
    = Reveal Cover
    | Pull Position
    | Press
    | Turn Float
    | IndexDate
    | Drag Float Float
    | Release Bool


initial : State
initial =
    State In 0 Idle 0 0 0 0 0 Nothing 0 0 0 0 0 0 0 Dial


adjusted s =
    s.time /= 0 || s.dates /= 0 || s.days /= 0 || s.calendar /= Nothing


synchronize zone now rate elapsed s =
    let
        localSeconds =
            Time.toHour zone now * 3600 + Time.toMinute zone now * 60 + Time.toSecond zone now

        hz =
            toFloat rate / 3600

        subsecond =
            toFloat (floor (toFloat (Time.toMillis zone now) * hz / 1000)) / hz

        weekday =
            case Time.toWeekday zone now of
                Time.Mon ->
                    0

                Time.Tue ->
                    1

                Time.Wed ->
                    2

                Time.Thu ->
                    3

                Time.Fri ->
                    4

                Time.Sat ->
                    5

                Time.Sun ->
                    6
    in
    { s
        | epoch = toFloat localSeconds + subsecond - elapsed
        , localDay = weekday
        , localDate = Time.toDay zone now - 1
        , calendar = Maybe.map (\latch -> { latch | at = latch.at - 86400 * toFloat (round ((s.epoch + elapsed - toFloat localSeconds) / 86400)) }) s.calendar
    }


labels =
    String.words "MON LUN TUE MAR WED MIE THU JUE FRI VIE SAT SAB SUN DOM"


dayName star =
    List.drop (modBy 14 star) labels |> List.head |> Maybe.withDefault ""


readout elapsed s =
    let
        clock =
            s.epoch + elapsed + s.time

        whole =
            floor clock

        days =
            floor (clock / 86400)

        delayed =
            if modBy 86400 whole < 7200 then
                1

            else
                0

        weekday =
            2 * (s.localDay + days) + s.days + Maybe.withDefault 0 (Maybe.map .days s.calendar)

        date =
            s.localDate + days + s.dates + Maybe.withDefault 0 (Maybe.map .dates s.calendar)

        stroke =
            CalendarIndex.phase clock

        civilDay t =
            floor (t / 86400)

        starPitch t =
            civilDay t + civilDay (t - 7200)

        carry index select current =
            case s.calendar of
                Nothing ->
                    current

                Just latch ->
                    if latch.reverse && clock <= latch.at then
                        select latch

                    else if index clock /= index latch.at then
                        current

                    else
                        max (select latch) current

        datePart =
            carry civilDay .dateFloor stroke.date

        dayPart =
            carry starPitch .dayFloor stroke.day

        star =
            weekday - delayed
    in
    { clock = clock
    , hour = modBy 86400 whole // 3600
    , minute = modBy 3600 whole // 60
    , date = date
    , day =
        if s.calendar == Nothing then
            weekday

        else
            star
    , star = star
    , dayPart = dayPart
    , datePart = datePart
    , dayWheel =
        toFloat star
            + dayPart
            - (if s.pressed > 0.5 && s.blocked == 0 then
                1 - CalendarIndex.pushDay (pushTravel s)

               else
                0
              )
    , dateWheel = toFloat date + datePart + datePhase s
    }



-- The shared Seiko instructions give this window for day/date movements.


canCorrect elapsed s =
    let
        h =
            (readout elapsed s).hour
    in
    h >= 4 && h < 21


{-| Jumpers hold the indexed discs during reverse setting. Count only forward
passes of each finger, including a second pass after backing up the hands.
-}
setHands : Float -> Float -> State -> State
setHands elapsed seconds state =
    let
        before =
            readout elapsed state

        shifted =
            { state | time = state.time + seconds, calendar = Nothing }

        after =
            readout elapsed shifted

        crossings event =
            max 0 (floor ((after.clock - event) / 86400) - floor ((before.clock - event) / 86400))

        midnight =
            crossings 0
    in
    if seconds == 0 then
        state

    else
        { shifted
            | calendar =
                Just
                    { days = before.star + midnight + crossings 7200 - after.star
                    , dates = before.date + midnight - after.date
                    , dayFloor =
                        if midnight + crossings 7200 > 0 then
                            0

                        else
                            before.dayPart
                    , dateFloor =
                        if midnight > 0 then
                            0

                        else
                            before.datePart
                    , at = after.clock
                    , reverse = seconds < 0
                    }
        }



-- The dog takes up clearance before it carries the tooth; the jumper
-- seats the disc before the next turn. The travel limits are estimates.


pushTravel s =
    if s.position == In && s.slide > 0 then
        s.slide

    else
        eased (min ((1 - s.pressed) / 0.45) (s.pressed / 0.4))
            * (if s.blocked > 0 then
                0.23

               else
                1
              )


datePhase : State -> Float
datePhase s =
    eased ((s.progress - 0.08) / 0.84)


rotateDate turns s =
    let
        travel =
            s.progress + turns

        steps =
            floor (travel + 1.0e-9)
    in
    { s | dates = s.dates + steps, progress = max 0 (travel - toFloat steps) }


detentIndex : Position -> Int
detentIndex position =
    case position of
        In ->
            0

        Date ->
            1

        Time ->
            2



-- Keep the drag relative to the stop where it started. The first part
-- of each stroke loads the spring; crossing the detent releases it.


drag elapsed along across state =
    let
        turn previous =
            let
                next =
                    update elapsed (Turn (across - previous)) state
            in
            { next | grip = Turning across }

        slide start =
            let
                travel =
                    along / 36

                current =
                    detentIndex state.position

                goal =
                    clamp 0 2 (toFloat start + travel)

                delta =
                    goal - toFloat current

                -- Back off half a stroke before unlatching the last click.
                index =
                    if abs delta <= 0.5 then
                        current

                    else
                        start + truncate travel |> clamp 0 2

                position =
                    case index of
                        0 ->
                            In

                        1 ->
                            Date

                        _ ->
                            Time

                next =
                    if start == 0 && travel <= -1 then
                        update elapsed Press state

                    else if current /= index then
                        update elapsed (Pull position) state

                    else
                        state

                offset =
                    goal - toFloat index

                -- A little slack after a click keeps the clutch seated.
                preload =
                    if start == 0 && travel < 0 then
                        -0.18 * travel

                    else if offset * travel <= 0 || abs offset <= 0.2 then
                        0

                    else
                        -0.6 * (offset - clamp -0.2 0.2 offset) / 0.8
            in
            if start == 0 && travel <= -1 then
                { next
                    | grip = Pushed
                    , pressed =
                        if next.blocked > 0 then
                            0.72

                        else
                            0.88
                }

            else
                { next
                    | grip = Sliding start preload
                    , slide =
                        if index == current && state.slide == slideTarget state then
                            preload

                        else
                            next.slide
                }
    in
    case state.grip of
        Turning previous ->
            turn previous

        Sliding start _ ->
            slide start

        Pushed ->
            state

        Idle ->
            if abs along >= 8 && abs along >= 1.35 * abs across then
                slide (detentIndex state.position)

            else if abs across >= 9 && state.position /= In then
                turn 0

            else
                state


slideTarget state =
    case state.grip of
        Sliding _ preload ->
            preload

        _ ->
            0


moving state =
    state.snap > 0 || state.slide /= slideTarget state || state.pressed > 0 || state.blocked > 0 || state.queued > 0


update : Float -> Action -> State -> State
update elapsed action state =
    case action of
        Drag along across ->
            drag elapsed along across state

        Release tap ->
            if tap && state.grip == Idle then
                update elapsed Press state

            else
                { state | grip = Idle }

        Reveal cover ->
            { state | cover = cover }

        Pull position ->
            let
                settled =
                    rotateDate state.queued state
            in
            { settled
                | position = position
                , grip = Idle
                , snap =
                    if position == state.position then
                        state.snap

                    else
                        1
                , slide = min (toFloat (detentIndex position)) (state.slide + toFloat (detentIndex position - detentIndex state.position))
                , pressed = 0
                , blocked = 0
                , progress = 0
                , queued = 0
            }

        IndexDate ->
            if state.position == Date && canCorrect elapsed state then
                { state
                    | slide = 0
                    , queued =
                        if state.queued > 0 then
                            state.queued + 1

                        else
                            1 - state.progress
                }

            else
                state

        Press ->
            case state.position of
                Time ->
                    update elapsed (Pull Date) state

                Date ->
                    update elapsed (Pull In) state

                In ->
                    if canCorrect elapsed state then
                        { state | slide = 0, snap = 1, days = state.days + 1, pressed = 1, blocked = 0 }

                    else
                        { state | slide = 0, blocked = 2.5, pressed = 1 }

        Turn pixels ->
            case state.position of
                In ->
                    state

                Date ->
                    if pixels < 0 then
                        { state | slide = 0, reverseTurns = state.reverseTurns + pixels / 44 }

                    else if canCorrect elapsed state then
                        rotateDate (pixels / 44) { state | slide = 0 }

                    else
                        { state | blocked = 2.5 }

                Time ->
                    setHands elapsed (pixels * 60) { state | slide = 0 }


advance dt s =
    let
        travel =
            min 0.5 (dt * 12.5)

        remaining =
            slideTarget s - s.slide

        step =
            min s.queued (min 0.06 dt * 2.5)

        slide =
            if abs remaining <= travel then
                slideTarget s

            else
                s.slide + clamp -travel travel remaining
    in
    rotateDate step { s | slide = slide, snap = max 0 (s.snap - 7 * dt), queued = s.queued - step, pressed = max 0 (s.pressed - 4.5 * min 0.05 dt), blocked = max 0 (s.blocked - min 0.1 dt) }


panel : Float -> State -> Html Action
panel =
    controls True


keylessPanel : Float -> State -> Html Action
keylessPanel =
    controls False


controls showCovers elapsed s =
    let
        face =
            readout elapsed s

        locked =
            not (canCorrect elapsed s)

        digits n =
            String.padLeft 2 '0' (String.fromInt n)

        day =
            dayName face.star

        lens pos name =
            button
                [ class
                    (if s.cover == pos then
                        "chosen"

                     else
                        ""
                    )
                , onClick (Reveal pos)
                ]
                [ text name ]

        detent pos name =
            button
                [ class
                    (if s.position == pos then
                        "chosen"

                     else
                        ""
                    )
                , onClick (Pull pos)
                ]
                [ text name ]

        turn msg name =
            button [ class "outline", disabled (locked && s.position /= Time), onClick msg ] [ text name ]
    in
    div [ class "keyless" ]
        [ if showCovers then
            div [ class "segmented" ] [ lens Dial "Dial", lens Discs "Discs", lens Works "Works" ]

          else
            text ""
        , div [ class "spec" ] [ span [] [ text (digits face.hour ++ ":" ++ digits face.minute) ], Html.strong [] [ text (day ++ "  " ++ digits (1 + modBy 31 face.date)) ] ]
        , div [ class "segmented" ] [ detent In "In", detent Date "1 · Date", detent Time "2 · Time" ]
        , div [ class "actions adjust" ]
            (case s.position of
                In ->
                    [ button [ class "outline", onClick Press ] [ text "Push crown · day" ] ]

                Date ->
                    [ turn IndexDate "Turn crown · date +1" ]

                Time ->
                    [ turn (Turn -60) "−1 h", turn (Turn 60) "+1 h", turn (Turn 1) "+1 m" ]
            )
        , if locked && s.position /= Time then
            div [ class "warning" ] [ text "Quickset locked 21:00–04:00. Move the hands at click 2." ]

          else
            text ""
        ]
