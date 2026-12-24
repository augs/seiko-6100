port module Main exposing (main)

import Acoustics
import Bench
import Browser
import Browser.Events
import Catalogue
import Crown
import Dynamics
import Exploded
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (onClick)
import Html.Lazy exposing (lazy, lazy4)
import Inspection as CadInspection
import Json.Decode as D
import Mainspring
import Manual
import Mesh
import Profile exposing (Profile)
import Set
import Task
import Time
import Ui exposing (icon, pressed)
import Viewport
import Winding
import Wordmark


type Inspection
    = Assembly
    | Teeth Mesh.State
    | Regulator Bench.State
    | CadView CadInspection.State


type alias Model =
    { profile : Profile
    , selected : String
    , hidden : List String
    , peeled : List String
    , exploded : Bool
    , playing : Bool
    , speed : Float
    , sidebar : Bool
    , focus : Bool
    , viewport : Viewport.State
    , sound : Acoustics.State
    , physics : Dynamics.State
    , manual : Manual.State
    , inspection : Inspection
    , zone : Time.Zone
    , now : Time.Posix
    , lastFrame : Maybe Time.Posix
    }


type alias Part =
    { id : String, icon : String, name : String, page : Int, detail : String }


parts p =
    [ Part "all" "Boxes" "Full movement" 1 ""
    , Part "pointers" "Watch" "Hands" 2 "Faceted baton hour and minute hands with cream lume, plus sweep seconds hand pressed directly onto the fourth wheel arbor."
    , Part "dial" "CircleDot" "Dial" 2 "Skyliner 6100-8000 time-only dial with raised Seiko wordmark, applied baton indices at all 12 hours, Suwa Seikosha mark, and brazed dial feet."
    , Part "stem" "SlidersHorizontal" "Keyless & motion works" 2 "Two-position manual-wind keyless works and motion works: crown in winds the barrel via the 34T crown wheel and 52T ratchet; click 1 sets the hands while sweep seconds keeps running."
    , Part "main-plate" "CircleDot" "Main plate" 3 "The foundation of the movement, with machined recesses, locating pins and lower jewel bearings."
    , Part "bridges" "Layers" "Bridges" 3 "The barrel/train bridge (111 614), center wheel bridge (122 612), and pallet cock (161 805) support the upper pivots."
    , Part "escape" "GitFork" "Escapement" 3 "The jewelled pallet fork (301 611) alternately locks and impulses the 15-tooth club escape wheel (251 613) six times per second."
    , Part "balance" "Aperture" "Balance complete" 3 ("The wheel, hairspring, regulator and balance cock (171 524) lift together. The spiral hairspring returns the balance toward center, giving " ++ String.fromFloat (toFloat p.rate / 7200) ++ " oscillations per second.")
    , Part "train" "Cog" "Gear train" 3 "Center wheel (224 613, 1 rev/h), third wheel (231 617), and sweep fourth wheel (241 613, 1 rev/min) transmit barrel torque to the escapement."
    , Part "barrel" "Disc3" "Mainspring barrel" 3 "Complete barrel (205 617) housing the manual-wind fixed-end mainspring, 52T ratchet wheel (285 613), and click spring (382 612)."
    ]



-- Use the destination throughout a flip, including for the URL and sidebar.


dialSide v =
    case v.aim of
        Just goal ->
            cos goal.x * cos goal.y < 0

        Nothing ->
            cos v.x * cos v.y < 0


orderedParts m =
    let
        allParts =
            parts m.profile

        order =
            if dialSide m.viewport then
                [ "all", "pointers", "dial", "stem", "main-plate" ]

            else
                [ "all", "bridges", "balance", "barrel", "train", "escape", "main-plate" ]

        find id =
            List.head (List.filter (\a -> a.id == id) allParts)
    in
    List.filterMap find order


init p =
    Model p "all" [] [] False True 1 False False Viewport.initial Acoustics.initial Dynamics.initial Manual.initial Assembly Time.utc (Time.millisToPosix 0) Nothing


type Msg
    = Select String
    | ShowPower String
    | Toggle String
    | Isolate
    | Reset
    | Play
    | ToggleSound
    | OpenMesh
    | OpenBench
    | OpenCad
    | CadMsg CadInspection.Msg
    | Study Bench.Msg
    | Lens Mesh.Msg
    | Speed Float
    | Build Exploded.Msg
    | RestoreTab String
    | ShowDial
    | Explode Bool
    | OpenService
    | Camera Viewport.Msg
    | Pdf Manual.Msg
    | Beat
    | Reserve String
    | Tick Float
    | Frame Time.Posix
    | Clock Time.Zone Time.Posix
    | Refresh
    | Sync
    | Escape
    | Sidebar
    | Focus


refresh =
    Task.perform identity (Task.map2 Clock Time.here Time.now)


sync m =
    let
        v =
            m.viewport
    in
    if m.speed == 1 && m.playing then
        { m | viewport = { v | crown = Crown.synchronize m.zone m.now m.profile.rate (elapsed m) v.crown } }

    else
        m


setBench state m =
    { m | inspection = Regulator state, physics = state.physics, playing = m.playing && not state.physics.stalled }


withViewport v m =
    let
        gained =
            Winding.harvested m.viewport.winding v.winding

        wound =
            Dynamics.wind gained m.physics

        -- Winding a stopped watch charges the barrel and starts the balance swinging.
        restarted =
            wound.stalled && wound.reserve > 0

        charged =
            if restarted then
                Dynamics.nudge wound

            else
                wound

        next =
            { m | viewport = v, physics = charged, playing = m.playing || restarted }
    in
    if gained == 0 then
        { m | viewport = v }

    else
        case m.inspection of
            Regulator state ->
                { next | inspection = Regulator { state | physics = charged } }

            _ ->
                next


port pushTab : String -> Cmd msg


port popTab : (String -> msg) -> Sub msg


port saveChecklist : List Int -> Cmd msg


port saveDisassemblyChecklist : List Int -> Cmd msg


tabs =
    [ ( "Dial", "Watch", ShowDial )
    , ( "Back", "Box", Explode False )
    , ( "Exploded", "Layers", Explode True )
    , ( "Service", "ClipboardCheck", OpenService )
    , ( "Escapement", "Aperture", OpenBench )
    , ( "Meshing", "Cog", OpenMesh )
    , ( "CAD", "Scan", OpenCad )
    ]


activeTab m =
    case m.inspection of
        Assembly ->
            if m.exploded then
                if m.viewport.exhibit.mode == Exploded.Reassembly || m.viewport.exhibit.mode == Exploded.Disassembly then
                    "Service"

                else
                    "Exploded"

            else if dialSide m.viewport then
                "Dial"

            else
                "Back"

        Teeth _ ->
            "Meshing"

        Regulator _ ->
            "Escapement"

        CadView _ ->
            "CAD"



-- Only compare the final states: one action can dispatch other messages.


navigate msg m =
    let
        ( next, cmd ) =
            update msg m

        -- Restart frame timing whenever the frame subscription lapses, so
        -- resuming never replays the paused interval.
        timed =
            if wantsFrames next then
                next

            else
                { next | lastFrame = Nothing }

        tab =
            activeTab next
    in
    case msg of
        RestoreTab _ ->
            ( timed, cmd )

        _ ->
            if tab == activeTab m then
                ( timed, cmd )

            else
                ( timed, Cmd.batch [ cmd, pushTab (String.toLower tab) ] )


update msg m =
    let
        done n =
            ( n, Cmd.none )

        showSide dial =
            let
                v =
                    m.viewport

                crown =
                    v.crown

                camera =
                    Viewport.side dial (Viewport.reset False v)
            in
            done { m | inspection = Assembly, exploded = False, selected = "all", hidden = [], peeled = [], sidebar = False, viewport = { camera | crown = { crown | cover = Crown.Dial } } }

        select k =
            let
                v =
                    m.viewport

                crown =
                    v.crown

                untilTarget rows =
                    case rows of
                        [] ->
                            []

                        part :: rest ->
                            if part.id == k then
                                []

                            else if part.id == "all" then
                                untilTarget rest

                            else
                                part.id :: untilTarget rest

                peeled =
                    if k == "all" || m.exploded then
                        []

                    else
                        untilTarget (orderedParts m)

                adjusted =
                    { v
                        | crown =
                            { crown
                                | cover =
                                    if k == "stem" && not m.exploded then
                                        Crown.Bare

                                    else
                                        Crown.Dial
                            }
                    }
            in
            done
                { m
                    | selected = k
                    , viewport = adjusted
                    , peeled = peeled
                    , hidden =
                        if k == "all" then
                            []

                        else
                            List.filter ((/=) k) m.hidden
                }
    in
    case msg of
        Select k ->
            if k == m.selected then
                select "all"

            else if List.any (\part -> part.id == k) (orderedParts m) then
                select k

            else
                done m

        -- The mainspring barrel lives on the back, so show that side first.
        ShowPower k ->
            if List.any (\part -> part.id == k) (orderedParts m) then
                update (Select k) m

            else
                update (Select k) (Tuple.first (showSide False))

        Toggle k ->
            done
                { m
                    | hidden =
                        if List.member k (m.hidden ++ m.peeled) then
                            List.filter ((/=) k) m.hidden

                        else
                            k :: m.hidden
                    , peeled =
                        if m.selected == k then
                            []

                        else
                            List.filter ((/=) k) m.peeled
                    , selected =
                        if m.selected == k then
                            "all"

                        else
                            m.selected
                }

        Isolate ->
            done
                { m
                    | peeled = []
                    , hidden =
                        if isolated m then
                            []

                        else
                            others m
                }

        Reset ->
            select "all"

        ToggleSound ->
            done { m | sound = Acoustics.toggle m.sound }

        Play ->
            if m.physics.stalled && not (isMesh m) then
                case m.inspection of
                    Regulator _ ->
                        update (Study Bench.Nudge) m

                    _ ->
                        done { m | physics = Dynamics.nudge m.physics, playing = True }

            else
                done { m | playing = not m.playing }

        Speed v ->
            done { m | speed = v }

        OpenMesh ->
            case m.inspection of
                Teeth _ ->
                    done m

                _ ->
                    done { m | inspection = Teeth (Mesh.initial m.profile), sidebar = False, exploded = False }

        OpenBench ->
            case m.inspection of
                Regulator state ->
                    done { m | viewport = Bench.camera state m.viewport }

                _ ->
                    let
                        state =
                            Bench.initial m.physics
                    in
                    done { m | inspection = Regulator state, viewport = Bench.camera state m.viewport, sidebar = False, exploded = False }

        OpenCad ->
            case m.inspection of
                CadView _ ->
                    done m

                _ ->
                    done { m | inspection = CadView CadInspection.initial, sidebar = False, exploded = False }

        CadMsg event ->
            case m.inspection of
                CadView state ->
                    case event of
                        CadInspection.Operate action ->
                            update (Camera (Viewport.CrownAction action)) m

                        CadInspection.OpenManual step ->
                            update (Pdf (Manual.Open (Catalogue.page step))) m

                        _ ->
                            done { m | inspection = CadView (CadInspection.update event state) }

                _ ->
                    done m

        Study event ->
            case m.inspection of
                Regulator state ->
                    let
                        updated =
                            Bench.update event state

                        next =
                            setBench updated m
                    in
                    case event of
                        Bench.FocusOn _ ->
                            done { next | viewport = Bench.camera updated m.viewport, sidebar = False }

                        Bench.Nudge ->
                            done { next | playing = True }

                        Bench.Scrub _ ->
                            done { next | playing = False }

                        Bench.Jump _ ->
                            done { next | playing = False }

                        _ ->
                            done next

                _ ->
                    done m

        Lens event ->
            case m.inspection of
                Teeth mesh ->
                    let
                        next =
                            { m | inspection = Teeth (Mesh.update event mesh) }
                    in
                    case event of
                        Mesh.Scrub _ ->
                            done { next | playing = False }

                        Mesh.Choose _ ->
                            done { next | sidebar = False }

                        _ ->
                            done next

                _ ->
                    done m

        RestoreTab slug ->
            tabs
                |> List.filter (\( label, _, _ ) -> String.toLower label == slug)
                |> List.head
                |> Maybe.map (\( _, _, action ) -> update action m)
                |> Maybe.withDefault (showSide True)

        ShowDial ->
            showSide True

        Explode False ->
            showSide False

        Build event ->
            let
                v =
                    m.viewport

                updated =
                    Exploded.update event v.exhibit

                camera =
                    { v | exhibit = updated }
            in
            case event of
                Exploded.Source n ->
                    update (Pdf (Manual.Open n)) m

                Exploded.CrownAction action ->
                    update (Camera (Viewport.CrownAction action)) m

                Exploded.WindTurn ->
                    update (Camera (Viewport.WindTurns 1)) m

                Exploded.LetDownMainspring ->
                    done { m | physics = Dynamics.wind -Dynamics.capacity m.physics }

                Exploded.Choose mode ->
                    let
                        manual =
                            case mode of
                                Exploded.Part n ->
                                    Manual.follow n m.manual

                                _ ->
                                    m.manual
                    in
                    done { m | manual = manual, viewport = Viewport.reset True camera, sidebar = False }

                Exploded.SelectStep _ ->
                    done { m | viewport = Viewport.reset True camera }

                Exploded.ToggleCheck _ ->
                    ( { m | viewport = camera }, saveChecklist (Set.toList updated.checkedSteps) )

                Exploded.CompleteAndNext ->
                    ( { m | viewport = Viewport.reset True camera }, saveChecklist (Set.toList updated.checkedSteps) )

                Exploded.ResetChecklist ->
                    ( { m | viewport = Viewport.reset True camera }, saveChecklist [] )

                Exploded.SelectDisassemblyStep _ ->
                    done { m | viewport = Viewport.reset True camera }

                Exploded.ToggleDisassemblyCheck _ ->
                    ( { m | viewport = camera }, saveDisassemblyChecklist (Set.toList updated.disassemblyChecked) )

                Exploded.CompleteDisassemblyAndNext ->
                    ( { m | viewport = Viewport.reset True camera }, saveDisassemblyChecklist (Set.toList updated.disassemblyChecked) )

                Exploded.ResetDisassemblyChecklist ->
                    ( { m | viewport = Viewport.reset True camera }, saveDisassemblyChecklist [] )

                _ ->
                    done { m | viewport = camera }

        Explode True ->
            let
                v =
                    m.viewport

                exhibit =
                    Exploded.update (Exploded.Choose Exploded.Stack) v.exhibit
            in
            done { m | exploded = True, inspection = Assembly, hidden = [], peeled = [], selected = "all", viewport = Viewport.reset True { v | exhibit = exhibit } }

        OpenService ->
            let
                v =
                    m.viewport

                targetMode =
                    if v.exhibit.mode == Exploded.Reassembly || not (Set.isEmpty v.exhibit.checkedSteps) then
                        Exploded.Reassembly

                    else
                        Exploded.Disassembly

                exhibit =
                    Exploded.update (Exploded.Choose targetMode) v.exhibit
            in
            done { m | exploded = True, inspection = Assembly, hidden = [], peeled = [], selected = "all", sidebar = False, viewport = Viewport.reset True { v | exhibit = exhibit } }

        Camera action ->
            let
                ( viewport, pick ) =
                    Viewport.update (elapsed m) action m.exploded m.selected m.viewport

                beforeRank =
                    Crown.detentIndex m.viewport.crown.position

                afterRank =
                    Crown.detentIndex viewport.crown.position

                soundWithClick =
                    if afterRank > beforeRank then
                        Acoustics.crownClick 6 m.sound

                    else if afterRank < beforeRank then
                        Acoustics.crownClick 7 m.sound

                    else if floor viewport.crown.windTurns > floor m.viewport.crown.windTurns then
                        Acoustics.crownClick 8 m.sound

                    else
                        m.sound

                next =
                    withViewport viewport { m | sound = soundWithClick }
            in
            case m.inspection of
                Regulator state ->
                    case Bench.pluck action m.viewport m.playing state of
                        Just ( held, playing ) ->
                            done (setBench held { m | playing = playing })

                        Nothing ->
                            case ( action, pick ) of
                                ( Viewport.Home, _ ) ->
                                    done { m | viewport = Bench.camera state m.viewport }

                                ( _, Just k ) ->
                                    update (Study (Bench.pick k)) next

                                _ ->
                                    done next

                _ ->
                    case pick of
                        Just k ->
                            if m.exploded then
                                case String.toInt k of
                                    Just 0 ->
                                        update (Build (Exploded.Choose Exploded.Plate)) next

                                    Just n ->
                                        update (Build (Exploded.Choose (Exploded.Part n))) next

                                    Nothing ->
                                        done next

                            else
                                update (Select k) next

                        Nothing ->
                            done next

        Reserve value ->
            done { m | physics = Dynamics.wind (Maybe.withDefault 0 (String.toFloat value) - m.physics.reserve) m.physics }

        Beat ->
            case m.inspection of
                Teeth mesh ->
                    done { m | playing = False, inspection = Teeth (Mesh.next mesh) }

                Regulator state ->
                    done (setBench (Bench.next state) { m | playing = False })

                _ ->
                    done { m | playing = False, physics = Dynamics.step m.profile.rate m.physics }

        Clock zone now ->
            done (sync { m | zone = zone, now = now })

        Refresh ->
            ( m, refresh )

        Sync ->
            let
                v =
                    m.viewport
            in
            ( { m | speed = 1, playing = not m.physics.stalled, viewport = { v | crown = Crown.initial } }, refresh )

        Frame stamp ->
            let
                dt =
                    case m.lastFrame of
                        Just previous ->
                            Basics.max 0 (Time.posixToMillis stamp - Time.posixToMillis previous)

                        Nothing ->
                            0

                ( next, cmd ) =
                    update (Tick (toFloat dt)) { m | now = stamp, lastFrame = Just stamp }
            in
            ( sync next, cmd )

        Tick millis ->
            let
                dt =
                    Basics.min 0.25 (millis / 1000)

                delta =
                    if m.playing then
                        dt * m.speed

                    else
                        0

                next =
                    withViewport (Viewport.advance dt m.exploded m.viewport) m
            in
            case next.inspection of
                Teeth mesh ->
                    done { next | inspection = Teeth (Mesh.advance delta mesh) }

                Regulator state ->
                    let
                        new =
                            Bench.advance m.profile.rate delta state
                    in
                    done (setBench new { next | sound = Acoustics.advance dt state.physics new.physics m.sound })

                CadView _ ->
                    done next

                Assembly ->
                    let
                        physics =
                            Dynamics.advance m.profile.rate delta next.physics
                    in
                    done { next | physics = physics, playing = next.playing && not physics.stalled, sound = Acoustics.advance dt next.physics physics m.sound }

        Pdf (Manual.Inspect k) ->
            update (Build (Exploded.Choose (Exploded.Part k))) { m | inspection = Assembly, exploded = True, hidden = [], peeled = [], selected = "all", sidebar = False }

        Pdf action ->
            done { m | manual = Manual.update action m.manual }

        Escape ->
            if Manual.isOpen m.manual then
                update (Pdf Manual.Close) m

            else
                done { m | focus = False, sidebar = False }

        Sidebar ->
            done { m | sidebar = not m.sidebar }

        Focus ->
            done { m | focus = not m.focus, sidebar = False }


others m =
    parts m.profile |> List.map .id |> List.filter (\k -> k /= "all" && k /= m.selected)


isolated m =
    List.sort (others m) == List.sort m.hidden


btn c msg label body =
    button [ class c, onClick msg, title label, attribute "aria-label" label ] body


tool n label msg =
    btn "tool" msg label [ icon n ]


active b =
    if b then
        " active"

    else
        ""


row m a =
    let
        hidden =
            List.member a.id (m.hidden ++ m.peeled)
    in
    div
        [ class
            ("row"
                ++ active (m.selected == a.id)
                ++ (if hidden then
                        " hidden"

                    else
                        ""
                   )
            )
        ]
        [ btn "part"
            (Select a.id)
            (if a.id == "escape" then
                "Select escapement"

             else
                a.name
            )
            [ icon a.icon, text a.name ]
        , if a.id == "all" then
            text ""

          else
            tool
                (if hidden then
                    "EyeOff"

                 else
                    "Eye"
                )
                ((if hidden then
                    "Show "

                  else
                    "Hide "
                 )
                    ++ a.name
                )
                (Toggle a.id)
        ]


spec k v =
    div [ class "spec" ] [ span [] [ text k ], strong [] [ text v ] ]


rate p =
    (if p.rate < 1000 then
        String.fromInt p.rate

     else
        String.fromInt (p.rate // 1000) ++ "," ++ String.padLeft 3 '0' (String.fromInt (modBy 1000 p.rate))
    )
        ++ " vph"


reserveTime seconds =
    let
        t =
            floor seconds

        two n =
            String.padLeft 2 '0' (String.fromInt n)
    in
    two (t // 3600) ++ ":" ++ two (modBy 60 (t // 60)) ++ ":" ++ two (modBy 60 t)


powerPanel m =
    let
        ms =
            Mainspring.compute Mainspring.seiko6100 m.physics.reserve

        fmt1 v =
            String.fromFloat (toFloat (round (v * 10)) / 10)

        fmt2 v =
            String.fromFloat (toFloat (round (v * 100)) / 100)

        charging =
            if m.physics.reserve >= Dynamics.capacity * 0.995 then
                "Fully wound"

            else
                "Manual crown (34:52)"
    in
    div [ class "power-panel" ]
        [ div [ class "spec reserve" ] [ span [] [ text "Reserve" ], strong [] [ text (reserveTime m.physics.reserve) ] ]
        , input [ type_ "range", Html.Attributes.min "0", Html.Attributes.max (String.fromFloat Dynamics.capacity), step "1", value (String.fromInt (round m.physics.reserve)), attribute "aria-label" "Mainspring reserve in seconds", Html.Events.onInput Reserve ] []
        , spec "Winding" charging
        , spec "Torque" (fmt2 ms.currentTorqueMNm ++ " mN·m")
        , spec "Turns" (fmt1 ms.currentTurns ++ " of " ++ fmt1 ms.usableTurns)
        , spec "Energy per beat" (fmt1 ms.escapeEnergyPerBeatNJ ++ " nJ")
        , spec "To balance" (fmt1 ms.balanceEnergyPerBeatNJ ++ " nJ")
        , spec "Mainspring" "0401525 · 1.10×0.12×320 mm"
        , div [ class "segmented" ]
            [ btn "" (Camera (Viewport.WindTurns 1)) "Wind crown 1 turn" [ icon "RotateCw", text "Wind +1" ]
            , btn "" (Camera (Viewport.WindTurns 5)) "Wind crown 5 turns" [ text "Wind +5" ]
            ]
        ]


reserveButton m =
    let
        amount =
            m.physics.reserve / Dynamics.capacity

        t =
            floor m.physics.reserve
    in
    btn "reserve-button"
        (ShowPower "barrel")
        "Estimated power reserve · wind mainspring"
        [ span [ class "reserve-track" ] [ span [ style "width" (String.fromFloat (100 * amount) ++ "%") ] [] ]
        , text (String.fromInt (t // 3600) ++ "h " ++ String.padLeft 2 '0' (String.fromInt (modBy 60 (t // 60))) ++ "m")
        ]



-- On the dial-side works, the chosen lens decides which peeled layers
-- come back.


studyPeel m =
    if m.selected /= "stem" then
        m.peeled

    else
        case m.viewport.crown.cover of
            Crown.Dial ->
                []

            _ ->
                m.peeled


elapsed m =
    (Dynamics.sample m.physics).release * 3600 / toFloat m.profile.rate


masthead p =
    div [ class "masthead" ]
        [ h1 [ attribute "aria-label" p.name ] [ Wordmark.view, text "6100A" ]
        , div [ class "facts" ]
            [ text ("Manual wind · " ++ String.fromInt p.jewels ++ " jewels")
            , span [ class "rate" ] [ text (" · " ++ rate p) ]
            , span [ class "hertz" ] [ text (" · " ++ String.fromFloat (toFloat p.rate / 7200) ++ " Hz") ]
            ]
        ]


panel m =
    aside []
        [ div [ class "list" ]
            (div [ class "caption" ]
                [ text
                    (if cos m.viewport.y * cos m.viewport.x < 0 then
                        "LAYERS · FRONT TO BACK"

                     else
                        "LAYERS · BACK TO FRONT"
                    )
                , tool "RotateCcw" "Show all layers" Reset
                ]
                :: List.map (row m) (orderedParts m)
            )
        , case List.filter (\a -> a.id == m.selected && a.id /= "all") (orderedParts m) |> List.head of
            Just a ->
                div [ class "details" ]
                    [ div [ class "caption selection" ] [ h2 [] [ text a.name ], tool "X" "Clear selection" Reset ]
                    , div [ class "desc" ]
                        [ text
                            (if a.id == "stem" && m.viewport.crown.cover == Crown.Bare then
                                "Watch the yoke shift the clutch. At click 1, the fine face teeth meet the minute wheel to set the hands."

                             else if a.id == "stem" then
                                "Turn the crown while pushed in to wind the barrel. Pull to click 1 to set time; sweep seconds keeps running."

                             else
                                a.detail
                            )
                        ]
                    , if a.id == "barrel" then
                        powerPanel m

                      else if a.id == "stem" then
                        Html.map (Camera << Viewport.CrownAction) (Crown.keylessPanel (elapsed m) m.viewport.crown)

                      else
                        text ""
                    , div [ class "actions" ]
                        [ btn "outline"
                            Isolate
                            (if a.id == "barrel" && not (isolated m) then
                                "Open barrel"

                             else
                                "Toggle isolation"
                            )
                            [ icon "Scan"
                            , text
                                (if isolated m then
                                    "Show all"

                                 else if a.id == "barrel" then
                                    "Open"

                                 else
                                    "Isolate"
                                )
                            ]
                        , btn "outline"
                            (Pdf (Manual.Open a.page))
                            "View parts catalogue"
                            [ icon "BookOpen", text "Catalogue" ]
                        ]
                    ]

            Nothing ->
                div [ class "details" ]
                    [ node "details"
                        [ class "crown-collapse" ]
                        [ node "summary" [ class "caption" ] [ text "CROWN · WIND & SET TIME" ]
                        , Html.map (Camera << Viewport.CrownAction) (Crown.panel (elapsed m) m.viewport.crown)
                        ]
                    ]
        ]


isMesh m =
    case m.inspection of
        Teeth _ ->
            True

        _ ->
            False


live m =
    case m.inspection of
        Regulator state ->
            not state.expanded

        _ ->
            False


isBench m =
    case m.inspection of
        Regulator _ ->
            True

        _ ->
            False


transport m =
    let
        beats =
            Dynamics.number m.physics
    in
    div [ class "transport" ]
        [ btn "play"
            Play
            (if m.physics.stalled && not (isMesh m) then
                "Nudge balance"

             else if m.playing then
                "Pause"

             else
                "Play"
            )
            [ icon
                (if m.playing then
                    "Pause"

                 else
                    "Play"
                )
            ]
        , tool "StepForward"
            (if isMesh m then
                "Advance 1/12 tooth"

             else if isBench m then
                "Advance one phase"

             else
                "Advance one beat"
            )
            Beat
        , node "audio-pad"
            [ property "bank" Acoustics.bank
            , property "queue" m.sound.queue
            , class
                (if m.sound.enabled then
                    "audible"

                 else
                    ""
                )
            ]
            [ tool
                (if m.sound.enabled then
                    "Volume2"

                 else
                    "VolumeX"
                )
                (if m.sound.enabled then
                    "Mute ticks"

                 else
                    "Enable ticks"
                )
                ToggleSound
            ]
        , div [ class "divider" ] []
        , div [ class "speeds" ]
            (List.map
                (\s ->
                    let
                        label =
                            String.fromFloat s ++ "×"
                    in
                    btn ("speed" ++ active (s == m.speed)) (Speed s) label [ text label ]
                )
                [ 0.1, 0.5, 1, 5 ]
            )
        , div [ class "divider" ] []
        , case m.inspection of
            Teeth mesh ->
                Html.map Lens (Mesh.scrubber mesh)

            Regulator state ->
                Html.map Study (Bench.scrubber state)

            _ ->
                div [ class "pulse" ]
                    [ node "beat-scope" [ style "background-position-x" (String.fromFloat (-18 * (beats - toFloat (floor beats))) ++ "px") ] []
                    , text (String.fromFloat (toFloat m.profile.rate / 3600) ++ " bps")
                    ]
        ]


guideStep m =
    case m.viewport.exhibit.mode of
        Exploded.Part n ->
            if m.exploded then
                n

            else
                0

        _ ->
            0


toolbar m zoom items =
    div [ class "tools" ]
        (div [ class "zoom" ]
            [ tool "Plus" "Zoom in" (zoom 1.25)
            , tool "Minus" "Zoom out" (zoom 0.8)
            , hr [] []
            ]
            :: items
            ++ [ hr [] []
               , if m.focus then
                    tool "Minimize" "Exit focus view" Focus

                 else
                    tool "Maximize" "Focus view" Focus
               ]
        )


toggleTool glyph label on action =
    button [ class ("tool" ++ active on), onClick action, title label, attribute "aria-label" label, pressed on ] [ icon glyph ]


hints drag =
    tip drag
        [ span [ class "wheel" ] [ icon "Mouse", text "Scroll to zoom" ]
        , span [ class "pinch" ] [ text "Pinch to zoom" ]
        ]


tip action zoom =
    div [ class "hints" ] (icon "Move3d" :: text action :: i [] [] :: zoom)


view m =
    let
        tab =
            activeTab m

        mode ( label, glyph, action ) =
            btn ("mode" ++ active (tab == label)) action label [ icon glyph, text label ]
    in
    div
        [ classList
            [ ( "app", True )
            , ( "mesh-mode", isMesh m )
            , ( "bench-mode", isBench m )
            , ( "cad-mode", tab == "CAD" )
            , ( "construction", m.exploded )
            , ( "comparing", Manual.pinned m.manual )
            , ( "open", m.sidebar )
            , ( "focus", m.focus )
            , ( "paused", not m.playing )
            ]
        ]
        [ header []
            [ btn "tool menu" Sidebar "Toggle side panel" [ icon "Menu" ]
            , masthead m.profile
            , div [ class "actions" ]
                [ tool "Info" "Reconstruction notes & specifications" (Pdf Manual.Notes)
                , btn "outline"
                    (Pdf
                        (if Manual.pinned m.manual then
                            Manual.Close

                         else
                            Manual.Open
                                (if guideStep m /= 0 then
                                    Catalogue.page (guideStep m)

                                 else
                                    2
                                )
                        )
                    )
                    (if Manual.pinned m.manual then
                        "Close catalogue"

                     else
                        "Parts catalogue"
                    )
                    [ icon "BookOpen"
                    , span []
                        [ text
                            (if Manual.pinned m.manual then
                                "Close catalogue"

                             else
                                "Parts catalogue"
                            )
                        ]
                    ]
                , a
                    [ class "outline repository"
                    , href "https://github.com/augs/seiko-6100"
                    , target "_blank"
                    , rel "noopener noreferrer"
                    , title "Open seiko-6100 on GitHub"
                    , attribute "aria-label" "GitHub"
                    ]
                    [ icon "GitFork", span [] [ text "GitHub" ] ]
                ]
            ]
        , case m.inspection of
            Teeth mesh ->
                Html.map Lens (Mesh.panel m.profile mesh)

            Regulator state ->
                Html.map Study (Bench.panel m.profile state)

            CadView state ->
                Html.map CadMsg (lazy CadInspection.panel state)

            Assembly ->
                if m.exploded then
                    Html.map Build (Exploded.view (elapsed m) m.viewport.crown m.viewport.exhibit)

                else
                    panel m
        , button [ class "scrim", onClick Sidebar ] []
        , main_ []
            [ case m.inspection of
                Regulator state ->
                    Html.map Camera (Bench.stage m.viewport state)

                CadView state ->
                    Html.map CadMsg (lazy4 CadInspection.stage (elapsed m) (m.physics.reserve / Dynamics.capacity) m.viewport.crown state)

                Assembly ->
                    Html.map Camera (Viewport.view m.profile m.physics m.selected (m.hidden ++ studyPeel m) (m.selected == "barrel" && isolated m) m.exploded m.viewport)

                Teeth mesh ->
                    node "watch-stage" (Html.Events.on "viewport" (D.field "detail" (D.map2 (\w h -> Camera (Viewport.Resize w h)) (D.field "width" D.float) (D.field "height" D.float))) :: List.map (Html.Attributes.map Lens) (Mesh.stage m.viewport mesh)) []
            , case m.inspection of
                Regulator state ->
                    Bench.overlay m.profile m.viewport state

                CadView _ ->
                    text ""

                Assembly ->
                    text ""

                Teeth mesh ->
                    Mesh.overlay m.viewport mesh
            , btn "status"
                Sync
                "Sync with browser local time"
                [ span [] []
                , text
                    (if m.physics.stalled && not (isMesh m) then
                        "Stopped"

                     else if not m.playing then
                        "Paused"

                     else if isMesh m || isBench m then
                        "Running"

                     else if m.speed /= 1 || Crown.adjusted m.viewport.crown then
                        "Sync time"

                     else
                        "Local time"
                    )
                ]
            , if isBench m || isMesh m || m.exploded then
                text ""

              else
                reserveButton m
            , div [ class "deck" ]
                [ div [ class "modes" ] (List.map mode tabs)
                , case m.inspection of
                    CadView state ->
                        Html.map CadMsg (CadInspection.picker state)

                    Teeth mesh ->
                        Html.map Lens (Mesh.picker m.profile mesh)

                    _ ->
                        text ""
                ]
            , case m.inspection of
                CadView state ->
                    toolbar m
                        (CadMsg << CadInspection.Zoom)
                        [ toggleTool "Eye" "X-ray" state.transparent (CadMsg CadInspection.ToggleTransparent)
                        , tool "RotateCcw" "Reset view" (CadMsg CadInspection.ResetView)
                        ]

                Teeth mesh ->
                    toolbar m
                        (Lens << Mesh.Zoom)
                        [ toggleTool "GearPair" "Fit pair" mesh.fit (Lens Mesh.Fit)
                        , tool "FlipVertical2" "Toggle tilt" (Lens Mesh.Tilt)
                        , toggleTool "Eye" "Pitch guides" mesh.guides (Lens Mesh.ToggleGuides)
                        , tool "RotateCcw" "Reset view" (Lens Mesh.Reset)
                        ]

                _ ->
                    toolbar m
                        (Camera << Viewport.Zoom)
                        [ tool "FlipVertical2" "Flip movement" (Camera Viewport.Flip)
                        , tool "RotateCcw" "Reset view" (Camera Viewport.Home)
                        ]
            , div [ class "dock" ]
                (case m.inspection of
                    CadView state ->
                        [ div [ class "paired" ] [ Html.map CadMsg (CadInspection.separation state), Html.map CadMsg (CadInspection.dock (elapsed m) m.viewport.crown state) ], hints "Drag to orbit" ]

                    Teeth _ ->
                        [ transport m, hints "Drag to turn gears" ]

                    Regulator _ ->
                        [ transport m
                        , hints
                            (if live m then
                                "Drag and release the balance rim"

                             else
                                "Drag to rotate"
                            )
                        ]

                    Assembly ->
                        if m.exploded then
                            [ div [ class "paired" ] [ Html.map Build (Exploded.controls m.viewport.exhibit), transport m ], hints "Drag to rotate" ]

                        else
                            [ transport m, hints "Drag to rotate" ]
                )
            ]
        , Html.map Pdf (Manual.view (guideStep m) m.manual)
        ]


isCad m =
    case m.inspection of
        CadView _ ->
            True

        _ ->
            False


{-| The CAD view runs no physics; it only animates the crown, so playback
alone must not drive a frame loop there.
-}
wantsFrames m =
    (not (Manual.isOpen m.manual) || Manual.pinned m.manual)
        && ((m.playing && not (isCad m)) || Viewport.animated m.exploded m.viewport)


subscriptions m =
    Sub.batch
        [ if wantsFrames m then
            Browser.Events.onAnimationFrame Frame

          else
            Sub.none
        , case m.inspection of
            CadView st ->
                Sub.batch
                    [ if st.cyclePlaying then
                        Time.every 650 (\_ -> CadMsg CadInspection.StepCycle)

                      else
                        Sub.none
                    , if m.playing && m.speed == 1 && not (wantsFrames m) then
                        Time.every 1000 (\_ -> Refresh)

                      else
                        Sub.none
                    ]

            _ ->
                Sub.none
        , popTab RestoreTab
        , Time.every 60000 (\_ -> Refresh)
        , Browser.Events.onVisibilityChange (\_ -> Refresh)
        , Browser.Events.onKeyDown
            (D.field "key" D.string
                |> D.andThen
                    (\k ->
                        if k == "Escape" then
                            D.succeed Escape

                        else
                            D.fail "other"
                    )
            )
        ]


type alias Flags =
    { tab : String
    , checklist : List Int
    , disassemblyChecklist : List Int
    }


main : Program Flags Model Msg
main =
    Browser.element
        { init =
            \flags ->
                let
                    base =
                        init Profile.reference

                    v =
                        base.viewport

                    exhibit =
                        v.exhibit
                            |> Exploded.withChecklist flags.checklist
                            |> Exploded.withDisassemblyChecklist flags.disassemblyChecklist

                    seeded =
                        { base | viewport = { v | exhibit = exhibit } }
                in
                ( update (RestoreTab flags.tab) seeded |> Tuple.first, refresh )
        , view = view
        , update = navigate
        , subscriptions = subscriptions
        }
