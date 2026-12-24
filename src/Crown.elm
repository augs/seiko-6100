module Crown exposing (Action(..), Config, Cover(..), Position(..), State, adjusted, advance, detentIndex, initial, keylessPanel, keylessPanelFor, moving, panel, panelFor, readout, setHands, synchronize, update)

import Html exposing (Html, button, div, span, text)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)
import Time


type Grip
    = Idle
    | Turning Float
    | Sliding Int Float


{-| Seiko 6100A / Cal. 61A manual-wind time-only crown positions:

  - `In`: Normal running & manual winding position (click 0)
  - `Time`: Hand-setting position (click 1)

-}
type Position
    = In
    | Time


type Cover
    = Dial
    | Works
    | Bare


type alias State =
    { position : Position
    , slide : Float
    , grip : Grip
    , snap : Float
    , epoch : Float
    , time : Float
    , windTurns : Float
    , reverseTurns : Float
    , cover : Cover
    }


type Action
    = Reveal Cover
    | Pull Position
    | Turn Float
    | WindCrown Float
    | Drag Float Float
    | Release Bool


initial : State
initial =
    State In 0 Idle 0 0 0 0 0 Dial


adjusted : State -> Bool
adjusted s =
    s.time /= 0


synchronize : Time.Zone -> Time.Posix -> Int -> Float -> State -> State
synchronize zone now rate elapsed s =
    let
        localSeconds =
            Time.toHour zone now * 3600 + Time.toMinute zone now * 60 + Time.toSecond zone now

        hz =
            toFloat rate / 3600

        subsecond =
            toFloat (floor (toFloat (Time.toMillis zone now) * hz / 1000)) / hz
    in
    { s | epoch = toFloat localSeconds + subsecond - elapsed }


readout : Float -> State -> { clock : Float, hour : Int, minute : Int }
readout elapsed s =
    let
        clock =
            s.epoch + elapsed + s.time

        whole =
            floor clock
    in
    { clock = clock
    , hour = modBy 86400 whole // 3600
    , minute = modBy 3600 whole // 60
    }


setHands : Float -> Float -> State -> State
setHands _ seconds state =
    if seconds == 0 then
        state

    else
        { state | time = state.time + seconds }


detentIndex : Position -> Int
detentIndex position =
    case position of
        In ->
            0

        Time ->
            1


drag : Float -> Float -> Float -> State -> State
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
                    clamp 0 1 (toFloat start + travel)

                delta =
                    goal - toFloat current

                index =
                    if abs delta <= 0.5 then
                        current

                    else
                        start + truncate travel |> clamp 0 1

                position =
                    if index == 0 then
                        In

                    else
                        Time

                next =
                    if current /= index then
                        update elapsed (Pull position) state

                    else
                        state

                offset =
                    goal - toFloat index

                preload =
                    if offset * travel <= 0 || abs offset <= 0.2 then
                        0

                    else
                        -0.6 * (offset - clamp -0.2 0.2 offset) / 0.8
            in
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

        Idle ->
            if abs along >= 8 && abs along >= 1.35 * abs across then
                slide (detentIndex state.position)

            else if abs across >= 9 then
                turn 0

            else
                state


slideTarget : State -> Float
slideTarget state =
    case state.grip of
        Sliding _ preload ->
            preload

        _ ->
            0


moving : State -> Bool
moving state =
    state.snap > 0 || state.slide /= slideTarget state


update : Float -> Action -> State -> State
update elapsed action state =
    case action of
        Drag along across ->
            drag elapsed along across state

        Release tap ->
            if tap && state.grip == Idle then
                case state.position of
                    Time ->
                        update elapsed (Pull In) state

                    In ->
                        update elapsed (WindCrown 0.5) state

            else
                { state | grip = Idle }

        Reveal cover ->
            { state | cover = cover }

        Pull position ->
            { state
                | position = position
                , grip = Idle
                , snap =
                    if position == state.position then
                        state.snap

                    else
                        1
                , slide = min (toFloat (detentIndex position)) (state.slide + toFloat (detentIndex position - detentIndex state.position))
            }

        WindCrown turns ->
            if state.position == In && turns > 0 then
                { state | slide = 0, windTurns = state.windTurns + turns }

            else
                state

        Turn pixels ->
            case state.position of
                In ->
                    if pixels > 0 then
                        { state | slide = 0, windTurns = state.windTurns + pixels / 44 }

                    else
                        { state | slide = 0, reverseTurns = state.reverseTurns + pixels / 44 }

                Time ->
                    setHands elapsed (pixels * 60) { state | slide = 0 }


advance : Float -> State -> State
advance dt s =
    let
        travel =
            min 0.5 (dt * 12.5)

        remaining =
            slideTarget s - s.slide

        slide =
            if abs remaining <= travel then
                slideTarget s

            else
                s.slide + clamp -travel travel remaining
    in
    { s | slide = slide, snap = max 0 (s.snap - 7 * dt) }


type alias Config =
    { label : String
    , isQuartz : Bool
    , canManualWind : Bool
    }


defaultConfig : Config
defaultConfig =
    { label = "Cal. 61A · Manual"
    , isQuartz = False
    , canManualWind = True
    }


panel : Float -> State -> Html Action
panel =
    panelFor defaultConfig


keylessPanel : Float -> State -> Html Action
keylessPanel =
    keylessPanelFor defaultConfig


panelFor : Config -> Float -> State -> Html Action
panelFor cfg =
    controls cfg True


keylessPanelFor : Config -> Float -> State -> Html Action
keylessPanelFor cfg =
    controls cfg False


controls : Config -> Bool -> Float -> State -> Html Action
controls cfg showCovers elapsed s =
    let
        face =
            readout elapsed s

        digits n =
            String.padLeft 2 '0' (String.fromInt n)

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
            button [ class "outline", onClick msg ] [ text name ]

        detent0Label =
            if cfg.canManualWind then
                "0 · Wind"

            else
                "0 · Run"

        detent1Label =
            if cfg.isQuartz then
                "1 · Set / Hack"

            else if not cfg.canManualWind then
                "1 · Time / Hack"

            else
                "1 · Time"

        inActions =
            if cfg.canManualWind then
                [ turn (WindCrown 1) "Wind +1 turn", turn (WindCrown 4) "Wind +4 turns" ]

            else
                [ button [ class "outline", onClick (Pull Time) ] [ text "Pull to Click 1 (Set / Hack)" ] ]
    in
    div [ class "keyless" ]
        [ if showCovers then
            div [ class "segmented" ] [ lens Dial "Dial", lens Works "Works" ]

          else
            text ""
        , div [ class "spec" ] [ span [] [ text (digits face.hour ++ ":" ++ digits face.minute) ], Html.strong [] [ text cfg.label ] ]
        , div [ class "segmented" ] [ detent In detent0Label, detent Time detent1Label ]
        , div [ class "actions adjust" ]
            (case s.position of
                In ->
                    inActions

                Time ->
                    [ turn (Turn -60) "−1 h", turn (Turn 60) "+1 h", turn (Turn 1) "+1 m" ]
            )
        ]
