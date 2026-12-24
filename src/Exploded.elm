module Exploded exposing
    ( Mode(..)
    , Msg(..)
    , State
    , controls
    , frame
    , frameFor
    , frameForWithHidden
    , initial
    , layout
    , layoutFor
    , orientation
    , orientationFor
    , orientationForSpec
    , parts
    , partsFor
    , shockScene
    , special
    , update
    , updateFor
    , view
    , viewFor
    , withChecklist
    , withChecklistFor
    , withDisassemblyChecklist
    , withDisassemblyChecklistFor
    )

import Caliber
import Catalogue
import Crown
import Dict
import Disassembly
import Geometry exposing (..)
import Html exposing (Html, aside, button, div, input, span, text)
import Html.Attributes as A exposing (class, classList, style)
import Html.Events exposing (onClick, onInput)
import Json.Encode as E
import Lubrication exposing (Filter(..), Side(..))
import Reassembly exposing (Checkpoint(..))
import Set exposing (Set)
import Shaders
import Shock


type Mode
    = Stack
    | Plate
    | Seat
    | Keys
    | Diashock
    | Jewel
    | Part Int
    | Reassembly
    | Disassembly


type alias State =
    { mode : Mode
    , amount : Float
    , diagram : Bool
    , context : Bool
    , reassemblyStep : Int
    , checkedSteps : Set Int
    , disassemblyStep : Int
    , disassemblyChecked : Set Int
    , oilFilter : Lubrication.Filter
    }


type Msg
    = Choose Mode
    | Separate Float
    | Style Bool
    | Context
    | Source Int
    | CrownAction Crown.Action
    | SelectStep Int
    | ToggleCheck Int
    | CompleteAndNext
    | ResetChecklist
    | SelectDisassemblyStep Int
    | ToggleDisassemblyCheck Int
    | CompleteDisassemblyAndNext
    | ResetDisassemblyChecklist
    | SetOilFilter Lubrication.Filter
    | WindTurn
    | LetDownMainspring
    | DisconnectPowerCell
    | TriggerAcReset


initial : State
initial =
    State Stack 0.88 False False 1 Set.empty 1 Set.empty StepOnly


withChecklistFor : Caliber.Spec -> List Int -> State -> State
withChecklistFor spec items s =
    let
        total =
            max 1 (List.length spec.reassemblySteps)

        valid =
            items
                |> List.filter (\n -> n >= 1 && n <= total)
                |> Set.fromList

        firstUnchecked =
            spec.reassemblySteps
                |> List.filter (\step -> not (Set.member step.id valid))
                |> List.head
                |> Maybe.map .id
                |> Maybe.withDefault total
    in
    { s | checkedSteps = valid, reassemblyStep = firstUnchecked }


withChecklist : List Int -> State -> State
withChecklist =
    withChecklistFor Caliber.default


withDisassemblyChecklistFor : Caliber.Spec -> List Int -> State -> State
withDisassemblyChecklistFor spec items s =
    let
        total =
            max 1 (List.length spec.disassemblySteps)

        valid =
            items
                |> List.filter (\n -> n >= 1 && n <= total)
                |> Set.fromList

        firstUnchecked =
            spec.disassemblySteps
                |> List.filter (\step -> not (Set.member step.id valid))
                |> List.head
                |> Maybe.map .id
                |> Maybe.withDefault total
    in
    { s | disassemblyChecked = valid, disassemblyStep = firstUnchecked }


withDisassemblyChecklist : List Int -> State -> State
withDisassemblyChecklist =
    withDisassemblyChecklistFor Caliber.default


updateFor : Caliber.Spec -> Msg -> State -> State
updateFor spec event s =
    let
        reasmTotal =
            max 1 (List.length spec.reassemblySteps)

        disTotal =
            max 1 (List.length spec.disassemblySteps)
    in
    case event of
        Choose m ->
            { s
                | mode = m
                , amount =
                    case m of
                        Stack ->
                            0.88

                        Keys ->
                            0

                        Diashock ->
                            0.74

                        Seat ->
                            0.88

                        Reassembly ->
                            0.35

                        Disassembly ->
                            0.45

                        _ ->
                            0
                , diagram =
                    if m == Jewel || m == Reassembly || m == Disassembly then
                        False

                    else
                        s.diagram
            }

        Separate amount ->
            { s | amount = clamp 0 1 amount }

        Style enabled ->
            { s | diagram = enabled }

        Context ->
            { s | context = not s.context }

        SelectStep n ->
            { s
                | mode = Reassembly
                , reassemblyStep = clamp 1 reasmTotal n
                , amount = 0.35
                , diagram = False
            }

        ToggleCheck n ->
            let
                nextChecked =
                    if Set.member n s.checkedSteps then
                        Set.remove n s.checkedSteps

                    else
                        Set.insert n s.checkedSteps
            in
            { s | checkedSteps = nextChecked }

        CompleteAndNext ->
            let
                nextChecked =
                    Set.insert s.reassemblyStep s.checkedSteps

                nextStep =
                    min reasmTotal (s.reassemblyStep + 1)
            in
            { s
                | mode = Reassembly
                , checkedSteps = nextChecked
                , reassemblyStep = nextStep
                , amount = 0.35
                , diagram = False
            }

        ResetChecklist ->
            { s
                | mode = Reassembly
                , checkedSteps = Set.empty
                , reassemblyStep = 1
                , amount = 0.35
                , diagram = False
            }

        SelectDisassemblyStep n ->
            { s
                | mode = Disassembly
                , disassemblyStep = clamp 1 disTotal n
                , amount = 0.45
                , diagram = False
            }

        ToggleDisassemblyCheck n ->
            let
                nextChecked =
                    if Set.member n s.disassemblyChecked then
                        Set.remove n s.disassemblyChecked

                    else
                        Set.insert n s.disassemblyChecked
            in
            { s | disassemblyChecked = nextChecked }

        CompleteDisassemblyAndNext ->
            let
                nextChecked =
                    Set.insert s.disassemblyStep s.disassemblyChecked
            in
            if s.disassemblyStep >= disTotal then
                { s
                    | mode = Reassembly
                    , disassemblyChecked = nextChecked
                    , reassemblyStep = 1
                    , amount = 0.35
                    , diagram = False
                }

            else
                { s
                    | mode = Disassembly
                    , disassemblyChecked = nextChecked
                    , disassemblyStep = s.disassemblyStep + 1
                    , amount = 0.45
                    , diagram = False
                }

        ResetDisassemblyChecklist ->
            { s
                | mode = Disassembly
                , disassemblyChecked = Set.empty
                , disassemblyStep = 1
                , amount = 0.45
                , diagram = False
            }

        SetOilFilter filter ->
            { s | oilFilter = filter }

        _ ->
            s


update : Msg -> State -> State
update =
    updateFor Caliber.default


orientation : Mode -> ( Float, Float, Float )
orientation mode =
    case mode of
        Stack ->
            ( 0.853, 2.09, -1.625 )

        Plate ->
            ( -0.83, 0.12, 2 )

        Seat ->
            ( -1.06, 0.176, 1.53 )

        Keys ->
            ( -0.26, pi, -pi / 6 )

        Diashock ->
            ( -0.969, -0.127, 0 )

        Jewel ->
            ( -0.42, 0, 0 )

        Part n ->
            if Catalogue.page n == 2 then
                ( -0.35, pi, 0 )

            else
                ( -0.42, -0.16, 0 )

        Reassembly ->
            ( -0.42, -0.16, 0 )

        Disassembly ->
            ( -0.32, pi, 0 )


isDialSideFor : Caliber.Spec -> Int -> Bool
isDialSideFor spec n =
    if spec.capabilities.isQuartz then
        spec.cadLayers
            |> List.filter (\( k, _, _ ) -> k == n)
            |> List.head
            |> Maybe.map (\( _, z, _ ) -> z < 0)
            |> Maybe.withDefault False

    else
        n < 26 || n >= 50


orientationForSpec : Caliber.Spec -> State -> ( Float, Float, Float )
orientationForSpec spec s =
    let
        forSide side =
            case side of
                DialSide ->
                    ( -0.32, pi, 0 )

                TrainSide ->
                    ( -0.42, -0.16, 0 )
    in
    case s.mode of
        Part n ->
            if isDialSideFor spec n then
                ( -0.35, pi, 0 )

            else
                ( -0.42, -0.16, 0 )

        Reassembly ->
            forSide (Reassembly.stepAtIn spec.reassemblySteps s.reassemblyStep).side

        Disassembly ->
            forSide (Disassembly.stepAtIn spec.disassemblySteps s.disassemblyStep).side

        other ->
            orientation other


orientationFor : State -> ( Float, Float, Float )
orientationFor =
    orientationForSpec Caliber.default


special mode =
    mode == Jewel || mode == Diashock


hue n =
    case n of
        0 ->
            0x00D9D8DA

        1 ->
            0x00B6B0A6

        2 ->
            0x00FF90B9

        _ ->
            0x00D7B465


shockScene =
    let
        layer n nodes =
            E.object [ ( "id", E.string "bridges" ), ( "key", E.string (String.fromInt n) ), ( "offset", E.float 0 ), ( "color", E.int (hue n) ), ( "children", E.list identity nodes ) ]
    in
    E.object [ ( "worldKey", E.string "diashock-study" ), ( "programs", Shaders.programs ), ( "layers", E.list identity [ layer 0 [ Shock.staff ], layer 1 (List.take 2 Shock.housing), layer 2 [ at 0 0 -0.088 [ Shock.jewel ] ], layer 3 [ Shock.cap ], layer 4 [ Shock.keeper ] ] ) ]


partsFor : Caliber.Spec -> Mode -> List Int
partsFor spec mode =
    let
        nums =
            Caliber.catalogueNumbers spec
    in
    case mode of
        Stack ->
            0 :: nums

        Plate ->
            [ 0 ]

        Keys ->
            List.filter (\n -> n == 0 || List.member n nums) [ 0, 3, 14, 22, 23, 24, 50, 51, 52, 53, 55, 56 ]

        Seat ->
            [ 0, 32, 33, 34, 46 ]

        Jewel ->
            [ 2 ]

        Diashock ->
            [ 0, 1, 2, 3, 4 ]

        Part n ->
            [ n ]

        Reassembly ->
            0 :: nums

        Disassembly ->
            0 :: nums


parts : Mode -> List Int
parts =
    partsFor Caliber.default


layoutFor : Caliber.Spec -> Mode -> Float -> List ( Int, Float )
layoutFor spec mode gap =
    let
        phase a b =
            eased ((gap - a) / (b - a))

        off =
            5.4 * phase 0.56 1

        cock =
            off + 4.34 * phase 0.25 0.585

        lift n =
            case mode of
                Seat ->
                    case n of
                        32 ->
                            cock + 2.531 * phase 0 0.27

                        33 ->
                            cock

                        34 ->
                            off + 0.86 * phase 0.62 1

                        46 ->
                            off

                        _ ->
                            0

                Keys ->
                    case n of
                        0 ->
                            0

                        55 ->
                            0

                        56 ->
                            0

                        12 ->
                            -6 * gap

                        3 ->
                            -7 * gap

                        _ ->
                            -gap
                                * (if n >= 50 then
                                    1 + toFloat (55 - n) * 0.68

                                   else
                                    2.1 + toFloat (24 - n) * 0.195
                                  )

                Diashock ->
                    phase 0.6 1 * (toFloat n - 2) * 0.786

                _ ->
                    0
    in
    List.map (\n -> ( n, lift n )) (partsFor spec mode)


layout : Mode -> Float -> List ( Int, Float )
layout =
    layoutFor Caliber.default



-- The pallet-cock screws drop freely until the thread engages, then
-- turn clockwise for the last 0.85 mm (estimated 0.18 mm pitch).


screwTurn spec mode gap =
    if mode == Seat then
        let
            offsets =
                Dict.fromList (layoutFor spec mode gap)

            lift =
                Dict.get 32 offsets |> Maybe.withDefault 0

            seat =
                Dict.get 33 offsets |> Maybe.withDefault 0
        in
        tau * min 0.85 ((lift - seat) * 1.37) / 0.18

    else
        0


frameFor spec v s =
    frameForWithHidden spec [] v s


frameForWithHidden spec hidden v s =
    let
        g =
            v.spread

        -- Keep fine adjustment near assembly, then open up the stack.
        extra =
            if s.mode == Stack then
                max 0 ((g - 0.6) / 0.4) ^ 2

            else
                0

        ( width, height, y ) =
            case s.mode of
                Stack ->
                    ( 24 + 19 * g + 17 * extra, 20 + 17 * g + 22 * extra, 0 )

                Seat ->
                    ( 21.6, 13.1 + 10.3 * g, -5.33 * g )

                Plate ->
                    ( 21.9, 17, 0 )

                Keys ->
                    ( 24, 21 + 4 * g, 0 )

                Jewel ->
                    ( 1.54, 1.32, 0.05 )

                Diashock ->
                    ( 2.83, 2.9 + 2.6 * g, 0.19 )

                Part _ ->
                    ( 23, 21, 0 )

                Reassembly ->
                    ( 22.8, 20.5, 0 )

                Disassembly ->
                    ( 22.8, 20.5, 0 )

        unit =
            v.zoom
                * max 5
                    (min
                        ((v.width
                            - (if v.width < 600 then
                                22

                               else
                                105
                              )
                         )
                            / width
                        )
                        ((v.height
                            - min (v.height * 0.6)
                                (if v.width < 600 then
                                    226 - 12 * extra

                                 else
                                    248 - 14 * extra
                                )
                         )
                            / height
                        )
                    )

        ( _, _, z ) =
            orientationForSpec spec s

        coding list =
            E.object (List.map (\( k, h ) -> ( String.fromInt k, E.float h )) list)

        only =
            case s.mode of
                Stack ->
                    []

                Part n ->
                    if s.context then
                        [ ( "target", E.string (String.fromInt n) )
                        , ( "layout"
                          , coding
                                (( n
                                 , (if isDialSideFor spec n then
                                        -1

                                    else
                                        1
                                   )
                                    * g
                                    * 7
                                 )
                                    :: ( 0, 0 )
                                    :: List.map (\i -> ( i, 0 )) (List.filter ((<) n) (Caliber.catalogueNumbers spec))
                                )
                          )
                        ]

                    else
                        [ ( "layout", coding [ ( n, 0 ) ] ), ( "fit", E.string (String.fromInt n) ) ]

                Reassembly ->
                    let
                        current =
                            Reassembly.stepAtIn spec.reassemblySteps s.reassemblyStep

                        dir =
                            case current.side of
                                TrainSide ->
                                    1

                                DialSide ->
                                    -1

                        prior =
                            Reassembly.installedBeforeIn spec.reassemblySteps s.reassemblyStep
                                |> List.map (\i -> ( i, 0 ))

                        activeLifts =
                            current.activeCadSteps
                                |> List.filter ((/=) 0)
                                |> List.indexedMap (\idx n -> ( n, dir * g * (4.4 + toFloat idx * 2.1) ))

                        beacons =
                            Reassembly.visibleSpotsIn spec.lubricationPoints spec.reassemblySteps s.reassemblyStep s.oilFilter
                    in
                    [ ( "targets", E.list (String.fromInt >> E.string) (List.filter ((/=) 0) current.activeCadSteps) )
                    , ( "layout", coding (prior ++ activeLifts) )
                    , ( "beacons", E.list Lubrication.encodeBeacon beacons )
                    ]

                Disassembly ->
                    let
                        current =
                            Disassembly.stepAtIn spec.disassemblySteps s.disassemblyStep

                        dir =
                            case current.side of
                                TrainSide ->
                                    1

                                DialSide ->
                                    -1

                        remaining =
                            Disassembly.remainingAfterIn spec.disassemblySteps s.disassemblyStep
                                |> List.map (\i -> ( i, 0 ))

                        activeLifts =
                            current.activeCadSteps
                                |> List.filter ((/=) 0)
                                |> List.indexedMap (\idx n -> ( n, dir * g * (4.4 + toFloat idx * 2.1) ))
                    in
                    [ ( "targets", E.list (String.fromInt >> E.string) (List.filter ((/=) 0) current.activeCadSteps) )
                    , ( "layout", coding (remaining ++ activeLifts) )
                    , ( "beacons", E.list Disassembly.encodeBeacon current.beacons )
                    ]

                _ ->
                    [ ( "layout", coding (layoutFor spec s.mode g) ) ]

        release =
            E.null
    in
    [ ( "rotation", vec [ v.x, v.y, z ] )
    , ( "releasePawls", release )
    , ( "position", vec [ v.pan.x / unit, y + (v.pan.y - 9 + 30 * extra) / unit, 0 ] )
    , ( "width", E.float (v.width / unit) )
    , ( "height", E.float (v.height / unit) )
    , ( "spacing"
      , E.float
            (if s.mode == Stack then
                g + extra

             else
                1
            )
      )
    , ( "hidden"
      , E.list E.string
            (if s.mode == Stack then
                hidden

             else
                []
            )
      )
    , ( "screwTurn", E.float (screwTurn spec s.mode g) )
    , ( "diagram", E.bool s.diagram )
    , ( "shockRelease"
      , E.float
            (if s.mode == Diashock then
                g

             else
                0
            )
      )
    ]
        ++ only


frame =
    frameFor Caliber.default


serviceModeSwitch : Caliber.Spec -> State -> Html Msg
serviceModeSwitch spec s =
    let
        disTotal =
            List.length spec.disassemblySteps

        reasmTotal =
            List.length spec.reassemblySteps

        disDone =
            Disassembly.completedCountIn spec.disassemblySteps s.disassemblyChecked

        reasmDone =
            Reassembly.completedCountIn spec.reassemblySteps s.checkedSteps
    in
    div [ class "service-switch" ]
        [ button
            [ classList [ ( "mode-tab", True ), ( "chosen", s.mode == Disassembly ) ]
            , onClick (Choose Disassembly)
            ]
            [ text ("Disassembly · " ++ String.fromInt disDone ++ "/" ++ String.fromInt disTotal ++ " ✓") ]
        , button
            [ classList [ ( "mode-tab", True ), ( "chosen", s.mode == Reassembly ) ]
            , onClick (Choose Reassembly)
            ]
            [ text ("Reassembly · " ++ String.fromInt reasmDone ++ "/" ++ String.fromInt reasmTotal ++ " ✓") ]
        ]


crownConfigFor : Caliber.Spec -> Crown.Config
crownConfigFor spec =
    let
        kindTag =
            if spec.capabilities.isQuartz then
                "Quartz"

            else if spec.capabilities.hasAutoWinding then
                "Auto"

            else
                "Manual"
    in
    { label = "Cal. " ++ spec.code ++ " · " ++ kindTag
    , isQuartz = spec.capabilities.isQuartz
    , canManualWind = not spec.capabilities.isQuartz && not spec.capabilities.hasAutoWinding
    }


sideBadge : Lubrication.Side -> Html Msg
sideBadge side =
    case side of
        TrainSide ->
            span [ class "side-pill train" ] [ text "TRAIN SIDE" ]

        DialSide ->
            span [ class "side-pill dial" ] [ text "DIAL SIDE" ]


oilBadge : Lubrication.Oil -> Html Msg
oilBadge oil =
    span
        [ class "oil-badge"
        , style "border-color" (Lubrication.colorHex oil)
        , style "color" (Lubrication.colorHex oil)
        ]
        [ span [ class "oil-dot", style "background" (Lubrication.colorHex oil) ] []
        , text (Lubrication.shortLabel oil)
        ]


spotCard : Lubrication.Spot -> Html Msg
spotCard spot =
    div [ classList [ ( "oil-card", True ), ( "oil-dry", spot.oil == Lubrication.Dry ) ] ]
        [ div [ class "oil-card-head" ]
            [ oilBadge spot.oil
            , span [ class "oil-label" ] [ text spot.label ]
            ]
        , div [ class "oil-spec" ]
            [ text (Lubrication.moebiusName spot.oil ++ " · " ++ Lubrication.seikoName spot.oil) ]
        , div [ class "oil-qty" ] [ text ("Qty: " ++ spot.quantity) ]
        , div [ class "oil-note" ] [ text spot.note ]
        ]


riskBadge : Disassembly.Risk -> Html Msg
riskBadge risk =
    span
        [ class "oil-badge"
        , style "border-color" (Disassembly.riskColorHex risk)
        , style "color" (Disassembly.riskColorHex risk)
        ]
        [ span [ class "oil-dot", style "background" (Disassembly.riskColorHex risk) ] []
        , text (Disassembly.riskLabel risk)
        ]


beaconCard : Disassembly.Beacon -> Html Msg
beaconCard b =
    div [ classList [ ( "oil-card", True ), ( "oil-dry", b.risk == Disassembly.TensionHazard || b.risk == Disassembly.SpringLaunch || b.risk == Disassembly.EsdHazard ) ] ]
        [ div [ class "oil-card-head" ]
            [ riskBadge b.risk
            , span [ class "oil-label" ] [ text b.label ]
            ]
        , div [ class "oil-note" ] [ text b.note ]
        ]


disassemblyView : Caliber.Spec -> Float -> Crown.State -> State -> Html Msg
disassemblyView spec elapsed crown s =
    let
        current =
            Disassembly.stepAtIn spec.disassemblySteps s.disassemblyStep

        doneCount =
            Disassembly.completedCountIn spec.disassemblySteps s.disassemblyChecked

        total =
            max 1 (List.length spec.disassemblySteps)

        pct =
            String.fromInt (round (100 * toFloat doneCount / toFloat total)) ++ "%"

        actionControls =
            case current.action of
                Disassembly.NoAction ->
                    text ""

                Disassembly.PullToTime ->
                    div [ class "checkpoint-box" ]
                        [ Html.map CrownAction (Crown.panelFor (crownConfigFor spec) elapsed crown) ]

                Disassembly.LetDownSpring ->
                    div [ class "checkpoint-box" ]
                        [ button [ class "danger-btn", onClick LetDownMainspring ] [ text "Let down mainspring to 0% reserve" ] ]

                Disassembly.DisconnectCell ->
                    div [ class "checkpoint-box" ]
                        [ button [ class "danger-btn", onClick DisconnectPowerCell ] [ text "Disconnect battery cell (power off)" ] ]

        stepRow step =
            let
                checked =
                    Set.member step.id s.disassemblyChecked

                active =
                    step.id == s.disassemblyStep

                dots =
                    step.beacons
                        |> List.map (\b -> span [ class "oil-dot-sm", style "background" (Disassembly.riskColorHex b.risk), A.title (Disassembly.riskLabel b.risk ++ ": " ++ b.label) ] [])
            in
            div [ classList [ ( "check-row", True ), ( "active", active ), ( "done", checked ) ] ]
                [ input
                    [ A.type_ "checkbox"
                    , A.checked checked
                    , A.attribute "aria-label" ("Mark disassembly step " ++ String.fromInt step.id ++ " complete")
                    , onClick (ToggleDisassemblyCheck step.id)
                    ]
                    []
                , button [ class "check-select", onClick (SelectDisassemblyStep step.id) ]
                    [ span [ class "check-num" ] [ text (String.fromInt step.id) ]
                    , span [ class "check-title" ] [ text step.title ]
                    , span [ class "check-dots" ] dots
                    ]
                ]

        phaseGroup phase =
            let
                groupSteps =
                    spec.disassemblySteps |> List.filter (\st -> st.phaseIndex == phase.index)

                groupDone =
                    groupSteps |> List.filter (\st -> Set.member st.id s.disassemblyChecked) |> List.length
            in
            div [ class "phase-group" ]
                [ div [ class "phase-head" ]
                    [ span [] [ text phase.title ]
                    , span [ class "phase-count" ] [ text (String.fromInt groupDone ++ "/" ++ String.fromInt (List.length groupSteps)) ]
                    ]
                , div [ class "phase-items" ] (List.map stepRow groupSteps)
                ]
    in
    aside [ class "pair-panel build-panel service-panel", A.attribute "aria-label" "Disassembly guide" ]
        [ div [ class "service-head" ]
            [ serviceModeSwitch spec s
            , div [ class "service-title-row" ]
                [ span [ class "caption" ] [ text (spec.code ++ " DISASSEMBLY · " ++ String.fromInt doneCount ++ " / " ++ String.fromInt total ++ " DONE") ]
                , button [ class "reset-btn", onClick ResetDisassemblyChecklist, A.title "Clear disassembly checklist" ] [ text "Reset" ]
                ]
            , div [ class "progress-track" ]
                [ div [ class "progress-fill disassembly", style "width" pct ] [] ]
            ]
        , div [ class "service-active" ]
            [ div [ class "step-meta" ]
                [ span [ class "step-num-badge" ] [ text ("STEP " ++ String.fromInt current.id ++ " / " ++ String.fromInt total) ]
                , sideBadge current.side
                ]
            , div [ class "step-heading" ] [ text current.title ]
            , div [ class "step-codes" ] [ text current.partCodes ]
            , div [ class "step-desc" ] [ text current.instructions ]
            , case current.cautionNote of
                Just note ->
                    div [ class "verify-tip caution" ] [ text note ]

                Nothing ->
                    text ""
            , if List.isEmpty current.beacons then
                text ""

              else
                div [ class "oil-list" ] (List.map beaconCard current.beacons)
            , actionControls
            ]
        , div [ class "service-nav" ]
            [ div [ class "steps" ]
                [ button [ class "outline", A.disabled (s.disassemblyStep <= 1), onClick (SelectDisassemblyStep (s.disassemblyStep - 1)) ] [ text "‹ Prev" ]
                , button [ class "gold", onClick CompleteDisassemblyAndNext ]
                    [ text
                        (if s.disassemblyStep >= total then
                            "✓ Start Reassembly →"

                         else
                            "✓ Done & Next ›"
                        )
                    ]
                , button [ class "outline", A.disabled (s.disassemblyStep >= total), onClick (SelectDisassemblyStep (s.disassemblyStep + 1)) ] [ text "Skip ›" ]
                ]
            ]
        , div [ class "list checklist-scroll" ]
            (List.map phaseGroup spec.disassemblyPhases)
        ]


reassemblyView : Caliber.Spec -> Float -> Crown.State -> State -> Html Msg
reassemblyView spec elapsed crown s =
    let
        current =
            Reassembly.stepAtIn spec.reassemblySteps s.reassemblyStep

        doneCount =
            Reassembly.completedCountIn spec.reassemblySteps s.checkedSteps

        total =
            max 1 (List.length spec.reassemblySteps)

        pct =
            String.fromInt (round (100 * toFloat doneCount / toFloat total)) ++ "%"

        stepSpots =
            current.spotIds |> List.filterMap (Lubrication.byIdIn spec.lubricationPoints)

        availableOils =
            Lubrication.oilsIn spec.lubricationPoints

        filterPill f =
            let
                dot =
                    case f of
                        OnlyOil oil ->
                            span [ class "oil-dot", style "background" (Lubrication.colorHex oil) ] []

                        _ ->
                            text ""
            in
            button
                [ classList [ ( "filter-pill", True ), ( "chosen", s.oilFilter == f ) ]
                , onClick (SetOilFilter f)
                ]
                [ dot, text (Lubrication.filterLabel f) ]

        checkpointControls =
            case current.checkpoint of
                NoCheckpoint ->
                    text ""

                KeylessDetent ->
                    div [ class "checkpoint-box" ]
                        [ Html.map CrownAction (Crown.panelFor (crownConfigFor spec) elapsed crown) ]

                WindTrain ->
                    div [ class "checkpoint-box" ]
                        [ button [ class "gold", onClick WindTurn ]
                            [ text
                                (if spec.capabilities.hasAutoWinding then
                                    "Test: Spin rotor / wind +1 turn"

                                 else
                                    "Test: Wind crown +1 turn"
                                )
                            ]
                        ]

                AcReset ->
                    div [ class "checkpoint-box" ]
                        [ button [ class "gold", onClick TriggerAcReset ] [ text "Trigger AC All-Reset & start 1 Hz step" ] ]

        stepRow step =
            let
                checked =
                    Set.member step.id s.checkedSteps

                active =
                    step.id == s.reassemblyStep

                rowSpots =
                    step.spotIds |> List.filterMap (Lubrication.byIdIn spec.lubricationPoints)

                dots =
                    rowSpots
                        |> List.map (\sp -> span [ class "oil-dot-sm", style "background" (Lubrication.colorHex sp.oil), A.title (Lubrication.shortLabel sp.oil ++ ": " ++ sp.label) ] [])
            in
            div [ classList [ ( "check-row", True ), ( "active", active ), ( "done", checked ) ] ]
                [ input
                    [ A.type_ "checkbox"
                    , A.checked checked
                    , A.attribute "aria-label" ("Mark step " ++ String.fromInt step.id ++ " complete")
                    , onClick (ToggleCheck step.id)
                    ]
                    []
                , button [ class "check-select", onClick (SelectStep step.id) ]
                    [ span [ class "check-num" ] [ text (String.fromInt step.id) ]
                    , span [ class "check-title" ] [ text step.title ]
                    , span [ class "check-dots" ] dots
                    ]
                ]

        phaseGroup phase =
            let
                groupSteps =
                    spec.reassemblySteps |> List.filter (\st -> st.phaseIndex == phase.index)

                groupDone =
                    groupSteps |> List.filter (\st -> Set.member st.id s.checkedSteps) |> List.length
            in
            div [ class "phase-group" ]
                [ div [ class "phase-head" ]
                    [ span [] [ text phase.title ]
                    , span [ class "phase-count" ] [ text (String.fromInt groupDone ++ "/" ++ String.fromInt (List.length groupSteps)) ]
                    ]
                , div [ class "phase-items" ] (List.map stepRow groupSteps)
                ]
    in
    aside [ class "pair-panel build-panel service-panel", A.attribute "aria-label" "Reassembly and lubrication guide" ]
        [ div [ class "service-head" ]
            [ serviceModeSwitch spec s
            , div [ class "service-title-row" ]
                [ span [ class "caption" ] [ text (spec.code ++ " REASSEMBLY · " ++ String.fromInt doneCount ++ " / " ++ String.fromInt total ++ " DONE") ]
                , button [ class "reset-btn", onClick ResetChecklist, A.title "Clear reassembly checklist" ] [ text "Reset" ]
                ]
            , div [ class "progress-track" ]
                [ div [ class "progress-fill", style "width" pct ] [] ]
            ]
        , div [ class "service-active" ]
            [ div [ class "step-meta" ]
                [ span [ class "step-num-badge" ] [ text ("STEP " ++ String.fromInt current.id ++ " / " ++ String.fromInt total) ]
                , sideBadge current.side
                ]
            , div [ class "step-heading" ] [ text current.title ]
            , div [ class "step-codes" ] [ text current.partCodes ]
            , div [ class "step-desc" ] [ text current.instructions ]
            , case current.verifyNote of
                Just note ->
                    div [ class "verify-tip" ] [ text note ]

                Nothing ->
                    text ""
            , if List.isEmpty stepSpots then
                text ""

              else
                div [ class "oil-list" ] (List.map spotCard stepSpots)
            , checkpointControls
            ]
        , div [ class "service-nav" ]
            [ div [ class "steps" ]
                [ button [ class "outline", A.disabled (s.reassemblyStep <= 1), onClick (SelectStep (s.reassemblyStep - 1)) ] [ text "‹ Prev" ]
                , button [ class "gold", onClick CompleteAndNext ]
                    [ text
                        (if s.reassemblyStep >= total then
                            "✓ Complete"

                         else
                            "✓ Done & Next ›"
                        )
                    ]
                , button [ class "outline", A.disabled (s.reassemblyStep >= total), onClick (SelectStep (s.reassemblyStep + 1)) ] [ text "Skip ›" ]
                ]
            ]
        , div [ class "oil-filter-bar" ]
            ([ span [ class "filter-label" ] [ text "3D OIL PINS" ]
             , filterPill StepOnly
             , filterPill AllSpots
             ]
                ++ List.map (OnlyOil >> filterPill) availableOils
            )
        , div [ class "list checklist-scroll" ]
            (List.map phaseGroup spec.reassemblyPhases)
        ]


viewFor : Caliber.Spec -> Float -> Crown.State -> State -> Html Msg
viewFor spec elapsed crown s =
    case s.mode of
        Disassembly ->
            disassemblyView spec elapsed crown s

        Reassembly ->
            reassemblyView spec elapsed crown s

        _ ->
            let
                menu ( mode, name, ref ) =
                    button
                        [ class
                            (if s.mode == mode then
                                "pair chosen"

                             else
                                "pair"
                            )
                        , onClick (Choose mode)
                        ]
                        [ text name, span [] [ text ref ] ]

                phase value name =
                    button [ class "outline", onClick (Separate value) ] [ text name ]

                preset label content =
                    div [ class "study-card" ] [ div [ class "caption" ] [ text label ], div [ class "desc" ] [ text content ] ]

                firstNum =
                    Caliber.catalogueNumbers spec |> List.head |> Maybe.withDefault 1

                lastNum =
                    Caliber.catalogueNumbers spec |> List.reverse |> List.head |> Maybe.withDefault 56

                info =
                    case s.mode of
                        Seat ->
                            div [] [ preset "Pallet cock · 161 805" "Follow the escape wheel and pallet staff into their bearings, then fit the cock and its two 022 468 screws.", div [ class "steps" ] [ phase 1 "Lift", phase 0.55 "Bridge", phase 0 "Seat" ] ]

                        Keys ->
                            Html.map CrownAction (Crown.panelFor (crownConfigFor spec) elapsed crown)

                        Plate ->
                            preset "Main plate" "The bearing seats, screw bores, stem slot and reliefs share the pivot layout of the train."

                        Diashock ->
                            div [] [ preset "Diashock · 014 317" "Turn each foot to the single relief in the rim and lift it through. Reverse the sequence to seat the spring.", div [ class "steps" ] [ phase 0 "Seat", phase 0.2 "1", phase 0.4 "2", phase 0.6 "3", phase 1 "Lift" ] ]

                        Jewel ->
                            preset "Hole jewel" "The rounded oil sink leads into a through bore. Tilt to inspect its profile."

                        Stack ->
                            preset "Assembly axis" "Adjust separation or drag to orbit. Pick a component to open its service step."

                        Part n ->
                            let
                                item =
                                    Caliber.catalogueGet spec n
                            in
                            div []
                                [ preset ("Fig. " ++ String.fromInt n ++ " · " ++ item.code) item.name
                                , div [ class "steps" ] [ button [ class "outline", A.disabled (n == firstNum), onClick (Choose (Part (Caliber.prevStep spec n))) ] [ text "Previous" ], button [ class "outline", A.disabled (n == lastNum), onClick (Choose (Part (Caliber.nextStep spec n))) ] [ text "Next" ] ]
                                , div [ class "steps" ]
                                    [ button [ class "outline", onClick Context ]
                                        [ text
                                            (if s.context then
                                                "Isolate"

                                             else
                                                "In place"
                                            )
                                        ]
                                    , button [ class "outline", onClick (Source (Catalogue.page n)) ] [ text "Guide" ]
                                    ]
                                ]

                        Reassembly ->
                            text ""

                        Disassembly ->
                            text ""

                studyItems =
                    [ ( Disassembly, "Disassembly guide", "00" )
                    , ( Reassembly, "Reassembly & Oiling", "01" )
                    , ( Stack, "Complete stack", "02" )
                    , ( Plate, "Main plate", "03" )
                    ]
                        ++ (if spec.capabilities.isQuartz then
                                []

                            else
                                [ ( Seat, "Fit escapement", "04" )
                                , ( Keys, "Keyless works", "05" )
                                , ( Diashock, "Diashock", "06" )
                                , ( Jewel, "Hole jewel", "07" )
                                ]
                           )
            in
            aside [ class "pair-panel build-panel", A.attribute "aria-label" "Exploded view" ]
                [ div [ class "list" ]
                    (div [ class "caption" ] [ text ("ASSEMBLIES · " ++ spec.code) ]
                        :: List.map menu studyItems
                        ++ [ Html.select [ class "part-select", A.attribute "aria-label" "Service step", onInput (String.toInt >> Maybe.withDefault 1 >> Part >> Choose) ]
                                (Html.option
                                    [ A.disabled True
                                    , A.selected
                                        (case s.mode of
                                            Part _ ->
                                                False

                                            _ ->
                                                True
                                        )
                                    ]
                                    [ text "Browse service steps" ]
                                    :: List.map (\a -> Html.option [ A.selected (s.mode == Part a.number), A.value (String.fromInt a.number) ] [ text (String.fromInt a.number ++ " · " ++ a.name) ]) spec.catalogue
                                )
                           , info
                           ]
                    )
                , div [ class "details" ]
                    [ div [ class "caption" ] [ text "FINISH" ]
                    , div [ class "segmented" ]
                        (List.map
                            (\( flag, name ) ->
                                button
                                    [ class
                                        (if flag == s.diagram then
                                            "chosen"

                                         else
                                            ""
                                        )
                                    , onClick (Style flag)
                                    ]
                                    [ text name ]
                            )
                            [ ( True, "Illustration" ), ( False, "Metal" ) ]
                        )
                    ]
                ]


view : Float -> Crown.State -> State -> Html Msg
view =
    viewFor Caliber.default


controls : State -> Html Msg
controls s =
    let
        slider =
            case s.mode of
                Part _ ->
                    s.context

                Plate ->
                    False

                Jewel ->
                    False

                _ ->
                    True

        label =
            case s.mode of
                Reassembly ->
                    "Drop-in lift"

                Disassembly ->
                    "Lift-out"

                _ ->
                    "Separation"
    in
    if slider then
        div [ class "card separation" ] [ span [] [ text label ], Html.input [ A.type_ "range", A.min "0", A.max "100", A.attribute "aria-label" label, A.value (String.fromInt (round (100 * s.amount))), onInput (String.toFloat >> Maybe.withDefault 0 >> (\n -> Separate (n / 100))) ] [], span [ class "amount" ] [ text (String.fromInt (round (100 * s.amount)) ++ "%") ] ]

    else
        text ""
