module Inspection exposing (Msg(..), State, dock, initial, initialFor, panel, picker, separation, stage, update)

import Cad exposing (..)
import CadDrive
import CadScene
import Caliber
import Crown
import EscapementSubsystem
import Format exposing (fixed)
import Html exposing (..)
import Html.Attributes as A exposing (class, classList, disabled, style, title)
import Html.Events exposing (on, onClick, onInput)
import Json.Decode as D
import Json.Encode as E
import Movement
import Picker
import Ui exposing (icon, pressed)


type Tab
    = Overview
    | Stack
    | Tolerances
    | Parts


type Control
    = Section
    | Cycle
    | Crown


type SectionAxis
    = Off
    | AxisX
    | AxisY
    | AxisZ


type Verification
    = Verifying
    | Verified VerificationReport
    | Unverified
    | Failed String


type alias State =
    { tab : Tab
    , control : Control
    , draft : Perturbation
    , applied : Perturbation
    , bundleBase : String
    , assembly : Assembly
    , assemblyJson : E.Value
    , verification : Verification
    , exportError : Maybe String
    , selectedPart : String
    , isolatedParts : String
    , transparent : Bool
    , sectionAxis : SectionAxis
    , sectionPosMm : Float
    , explode : Float
    , poseIndex : Int
    , cyclePlaying : Bool
    , focus : String
    , cameraCmd : String
    , cameraSeq : Int
    , exportToken : Int
    , mcTolMm : Float
    , mcReport : SensitivityReport
    , isQuartz : Bool
    , canManualWind : Bool
    }


type Msg
    = SwitchTab Tab
    | ShowControl Control
    | GotReport VerificationReport
    | GotPreview
    | GotError String
    | ExportFailed String
    | PickPart String
    | IsolateParts String
    | ClearIsolation
    | ToggleTransparent
    | SetSectionAxis SectionAxis
    | SetSectionPos String
    | SetExplode String
    | SelectPose Int
    | ToggleCyclePlay
    | StepCycle
    | SetFocus String
    | InspectPair String String Float
    | Zoom Float
    | ResetView
    | ExportStep
    | SetPalletZ String
    | SetEscapeZ String
    | SetPivotR String
    | SetRimZ String
    | Operate Crown.Action
    | ApplyPerturbation
    | ResetPerturbation
    | SetMcTol String
    | OpenManual Int


perturbationKey : Perturbation -> String
perturbationKey p =
    String.join "|" (List.map String.fromFloat [ p.palletCockZMm, p.escapeWheelZMm, p.balancePivotRadiusMm, p.balanceRimZMm ])


{-| Building an assembly settles every subsystem, so do it only when the
applied perturbation changes, never while rendering.
-}
apply : Perturbation -> State -> State
apply p s =
    if perturbationKey p == perturbationKey s.applied then
        { s | draft = p }

    else if perturbationKey p == perturbationKey Cad.nominalPerturbation then
        { s | draft = p, applied = p, assembly = CadScene.nominal, assemblyJson = CadScene.assembly, verification = Verifying, exportError = Nothing }

    else
        let
            built =
                EscapementSubsystem.assembly p
        in
        { s | draft = p, applied = p, assembly = built, assemblyJson = Cad.encodeAssembly built, verification = Verifying, exportError = Nothing }


report : State -> Maybe VerificationReport
report s =
    case s.verification of
        Verified r ->
            Just r

        _ ->
            Nothing


busy : State -> Bool
busy s =
    s.verification == Verifying


nextPose : State -> Int
nextPose s =
    modBy (max 1 (List.length s.assembly.dynamicPoses)) (s.poseIndex + 1)


initialFor : Caliber.Spec -> State
initialFor spec =
    { tab = Overview
    , control = Section
    , draft = Cad.nominalPerturbation
    , applied = Cad.nominalPerturbation
    , bundleBase = spec.bundleBase
    , assembly = spec.cadAssembly
    , assemblyJson = spec.cadAssemblyJson
    , verification = Verifying
    , exportError = Nothing
    , selectedPart = ""
    , isolatedParts = ""
    , transparent = False
    , sectionAxis = Off
    , sectionPosMm = 2.0
    , explode = 0.0
    , poseIndex = 0
    , cyclePlaying = False
    , focus = "full"
    , cameraCmd = ""
    , cameraSeq = 0
    , exportToken = 0
    , mcTolMm = 0.025
    , mcReport = EscapementSubsystem.sensitivity 0.025 1000
    , isQuartz = spec.capabilities.isQuartz
    , canManualWind = not spec.capabilities.isQuartz && not spec.capabilities.hasAutoWinding
    }


initial : State
initial =
    initialFor Caliber.default


command : String -> State -> State
command name s =
    { s | cameraSeq = s.cameraSeq + 1, cameraCmd = name ++ ":" ++ String.fromInt (s.cameraSeq + 1) }


serviceName : String -> String
serviceName focus =
    case focus of
        "click" ->
            "Wind"

        "shock" ->
            "Release"

        "shock-dial" ->
            "Release"

        "dial-feet" ->
            "Unlock"

        _ ->
            "Separation"


update : Msg -> State -> State
update msg s =
    case msg of
        SwitchTab tab ->
            { s | tab = tab }

        ShowControl control ->
            { s | control = control }

        GotReport r ->
            { s | verification = Verified r }

        GotPreview ->
            { s | verification = Unverified }

        GotError err ->
            { s | verification = Failed err }

        ExportFailed err ->
            { s | exportError = Just err }

        PickPart id ->
            { s
                | selectedPart =
                    if s.selectedPart == id then
                        ""

                    else
                        id
                , tab =
                    if id /= "" then
                        Parts

                    else
                        s.tab
            }

        IsolateParts ids ->
            { s
                | isolatedParts =
                    if s.isolatedParts == ids then
                        ""

                    else
                        ids
            }

        ClearIsolation ->
            { s | isolatedParts = "", selectedPart = "" }

        ToggleTransparent ->
            { s | transparent = not s.transparent }

        SetSectionAxis axis ->
            let
                defaultPos =
                    case axis of
                        Off ->
                            s.sectionPosMm

                        AxisX ->
                            6.561

                        AxisY ->
                            3.179

                        AxisZ ->
                            1.8
            in
            { s | sectionAxis = axis, sectionPosMm = defaultPos }

        SetSectionPos raw ->
            { s | sectionPosMm = Maybe.withDefault s.sectionPosMm (String.toFloat raw) }

        SetExplode raw ->
            { s | explode = clamp 0 1 (Maybe.withDefault s.explode (String.toFloat raw)) }

        SelectPose idx ->
            { s | poseIndex = idx, cyclePlaying = False }

        ToggleCyclePlay ->
            { s | cyclePlaying = not s.cyclePlaying }

        StepCycle ->
            { s | poseIndex = nextPose s }

        SetFocus f ->
            let
                ( axis, pos ) =
                    case f of
                        "train" ->
                            ( AxisY, 0.0 )

                        "barrel" ->
                            ( AxisY, 4.9 )

                        "keyless" ->
                            ( Off, s.sectionPosMm )

                        "balance" ->
                            ( AxisY, 3.179 )

                        "fork" ->
                            ( AxisY, 0.575 )

                        "escape" ->
                            ( AxisY, -1.751 )

                        "screw" ->
                            ( AxisY, 0.7 )

                        _ ->
                            ( Off, s.sectionPosMm )
            in
            { s
                | focus = f
                , control =
                    if axis /= Off then
                        Section

                    else if f == "keyless" then
                        Crown

                    else
                        s.control
                , sectionAxis = axis
                , sectionPosMm = pos
                , explode = 0
                , isolatedParts =
                    case f of
                        "keyless" ->
                            keylessParts

                        "plate" ->
                            "main-plate,lower-diashock-spring,eccentric-dial-pins"

                        "dial-feet" ->
                            "main-plate,eccentric-dial-pins,dial-feet,dial-holding-ring"

                        "shock" ->
                            "balance-cock,upper-diashock-spring"

                        "shock-dial" ->
                            "main-plate,lower-diashock-spring"

                        "click" ->
                            "barrel-complete,ratchet-wheel,crown-wheel,ratchet-screw,click-assembly,train-bridge"

                        "lid" ->
                            "barrel-complete"

                        _ ->
                            ""
            }

        InspectPair a b zPos ->
            { s
                | control = Section
                , isolatedParts = a ++ "," ++ b
                , selectedPart = a
                , sectionAxis = AxisZ
                , sectionPosMm = zPos
                , transparent = True
            }

        Zoom k ->
            command
                (if k > 1 then
                    "in"

                 else
                    "out"
                )
                s

        ResetView ->
            command "reset" s

        ExportStep ->
            { s | exportToken = s.exportToken + 1, exportError = Nothing }

        SetPalletZ raw ->
            let
                d =
                    s.draft
            in
            { s | draft = { d | palletCockZMm = Maybe.withDefault d.palletCockZMm (String.toFloat raw) } }

        SetEscapeZ raw ->
            let
                d =
                    s.draft
            in
            { s | draft = { d | escapeWheelZMm = Maybe.withDefault d.escapeWheelZMm (String.toFloat raw) } }

        SetPivotR raw ->
            let
                d =
                    s.draft
            in
            { s | draft = { d | balancePivotRadiusMm = Maybe.withDefault d.balancePivotRadiusMm (String.toFloat raw) } }

        SetRimZ raw ->
            let
                d =
                    s.draft
            in
            { s | draft = { d | balanceRimZMm = Maybe.withDefault d.balanceRimZMm (String.toFloat raw) } }

        Operate _ ->
            s

        ApplyPerturbation ->
            apply s.draft s

        ResetPerturbation ->
            apply Cad.nominalPerturbation s

        SetMcTol raw ->
            let
                tol =
                    clamp 0.005 0.08 (Maybe.withDefault s.mcTolMm (String.toFloat raw))
            in
            { s | mcTolMm = tol, mcReport = EscapementSubsystem.sensitivity tol 1000 }

        OpenManual _ ->
            s



-- STAGE CUSTOM ELEMENT


keylessParts =
    "winding-stem,crown-cap,crown-gasket,clutch-wheel,yoke,setting-lever,setting-lever-spring,cannon-pinion,minute-wheel,hour-wheel"


stemEvent : D.Decoder Msg
stemEvent =
    D.field "detail"
        (D.map Operate
            (D.oneOf
                [ D.map Crown.Release (D.field "tap" D.bool)
                , D.map2 Crown.Drag (D.field "along" D.float) (D.field "across" D.float)
                ]
            )
        )


stage : Float -> Float -> Crown.State -> State -> Html Msg
stage elapsed reserve crownState s =
    let
        currentPose =
            s.assembly.dynamicPoses
                |> List.drop s.poseIndex
                |> List.head
                |> Maybe.withDefault
                    { id = "entry-lock"
                    , name = "Entry lock"
                    , phase = "Lock"
                    , balanceRad = 0
                    , forkRad = 0
                    , escapeRad = 0
                    , expectEscapeForkContact = True
                    , expectForkBalanceContact = False
                    }

        axisStr =
            case s.sectionAxis of
                Off ->
                    "off"

                AxisX ->
                    "x"

                AxisY ->
                    "y"

                AxisZ ->
                    "z"

        viewProp =
            E.object
                [ ( "sectionAxis", E.string axisStr )
                , ( "sectionPosMm", E.float s.sectionPosMm )
                , ( "explode", E.float s.explode )
                , ( "dialMount"
                  , E.object
                        [ ( "turn"
                          , E.float
                                (if s.focus == "dial-feet" then
                                    pi * min 1 (2 * s.explode)

                                 else
                                    0
                                )
                          )
                        , ( "travel"
                          , E.float
                                (if s.focus == "dial-feet" then
                                    1.8 * max 0 (2 * s.explode - 1)

                                 else
                                    0
                                )
                          )
                        ]
                  )
                , ( "transparent", E.bool s.transparent )
                , ( "isolated", E.string s.isolatedParts )
                , ( "selected", E.string s.selectedPart )
                , ( "focus", E.string s.focus )
                , ( "cameraCommand", E.string s.cameraCmd )
                , ( "springPack", Movement.springPack reserve )
                , ( "crownFlash", E.float (crownState.snap ^ 2) )
                , ( "drive", Cad.encodeDrivePose (CadDrive.crown elapsed crownState) )
                , ( "pose"
                  , E.object
                        [ ( "balanceRad", E.float currentPose.balanceRad )
                        , ( "forkRad", E.float currentPose.forkRad )
                        , ( "escapeRad", E.float currentPose.escapeRad )
                        ]
                  )
                ]

        asmProp =
            E.object
                [ ( "key", E.string (perturbationKey s.applied) )
                , ( "bundle", E.string s.bundleBase )
                , ( "payload", s.assemblyJson )
                ]
    in
    node "cad-stage"
        [ A.property "assembly" asmProp
        , A.property "view" viewProp
        , A.property "exportToken" (E.int s.exportToken)
        , on "cad-report" (D.field "detail" (D.map GotReport Cad.decodeReport))
        , on "cad-preview" (D.succeed GotPreview)
        , on "cad-error" (D.field "detail" (D.map GotError D.string))
        , on "cad-export-error" (D.field "detail" (D.map ExportFailed D.string))
        , on "cad-crown" stemEvent
        , on "cad-pick" (D.field "detail" (D.map PickPart D.string))
        ]
        []



-- HELPERS


statusClass : LevelStatus -> String
statusClass st =
    case st of
        Pass ->
            "badge pass"

        Fail ->
            "badge fail"

        Unknown ->
            "badge unknown"


statusLabel : LevelStatus -> String
statusLabel st =
    case st of
        Pass ->
            "PASS"

        Fail ->
            "FAIL"

        Unknown ->
            "UNKNOWN"



-- LEFT SIDEBAR PANEL


panel : State -> Html Msg
panel s =
    let
        subtab target label =
            button
                [ class
                    (if s.tab == target then
                        "chosen"

                     else
                        ""
                    )
                , onClick (SwitchTab target)
                ]
                [ text label ]
    in
    aside [ class "cad-panel", A.attribute "aria-label" "Assembly inspection" ]
        [ div [ class "cad-tabs" ]
            [ div [ class "segmented" ]
                [ subtab Overview "Report"
                , subtab Stack "Stack"
                , subtab Tolerances "Lab"
                , subtab Parts "Parts"
                ]
            ]
        , div [ class "cad-body" ]
            [ case s.verification of
                Failed err ->
                    div [ class "cad-error" ] [ text ("Kernel error: " ++ err) ]

                _ ->
                    text ""
            , case s.exportError of
                Just err ->
                    div [ class "cad-error" ] [ text ("STEP export failed: " ++ err) ]

                Nothing ->
                    text ""
            , case s.tab of
                Overview ->
                    overviewTab s

                Stack ->
                    stackTab s

                Tolerances ->
                    tolerancesTab s

                Parts ->
                    partsTab s
            ]
        , div [ class "details cad-footer" ]
            [ div [ class "actions" ]
                [ button [ class "gold", disabled (report s == Nothing), onClick ExportStep ]
                    [ icon "Upload"
                    , text "Export STEP"
                    ]
                ]
            ]
        ]


overviewTab : State -> Html Msg
overviewTab s =
    case s.verification of
        Verifying ->
            div [ class "cad-loading" ]
                [ p [] [ text "Building B-Rep solids and running Open CASCADE interference checks…" ]
                , progress [] []
                ]

        Unverified ->
            div [ class "desc" ] [ text "Preview geometry. A verified report isn't available yet." ]

        Failed _ ->
            div [ class "desc" ] [ text "This assembly has no verified report." ]

        Verified r ->
            let
                failures =
                    List.filter (\p -> p.status == Fail) r.pairs

                highlights =
                    if List.isEmpty failures then
                        r.pairs
                            |> List.filter (\p -> p.ruleType == "running-clearance" || p.ruleType == "sliding-contact")
                            |> List.take 5

                    else
                        failures

                levelRow l =
                    div [ class "level-row" ]
                        [ div []
                            [ div [ class "level-name" ] [ text ("L" ++ String.fromInt l.level ++ " · " ++ l.name) ]
                            , div [ class "level-detail" ] [ text l.detail ]
                            ]
                        , span [ class (statusClass l.status) ] [ text (statusLabel l.status) ]
                        ]

                pairCard p =
                    div [ classList [ ( "pair-card", True ), ( "pair-fail", p.status == Fail ) ] ]
                        [ div [ class "pair-head" ]
                            [ div []
                                [ div [ class "pair-title" ] [ text (p.refA ++ " ↔ " ++ p.refB) ]
                                , div [ class "pair-sub" ] [ text p.description ]
                                ]
                            , span [ class (statusClass p.status) ] [ text (statusLabel p.status) ]
                            ]
                        , div [ class "pair-metrics" ]
                            [ div [ class "spec" ]
                                [ span [] [ text "Min clearance" ]
                                , strong [] [ text (fixed 1 (p.minDistanceMm * 1000) ++ " µm") ]
                                ]
                            , if p.overlapVolumeMm3 > 0.000001 then
                                div []
                                    [ div [ class "spec warn" ]
                                        [ span [] [ text "Overlap depth" ]
                                        , strong [] [ text (fixed 3 p.overlapDepthMm ++ " mm") ]
                                        ]
                                    , div [ class "spec warn" ]
                                        [ span [] [ text "Overlap volume" ]
                                        , strong [] [ text (fixed 5 p.overlapVolumeMm3 ++ " mm³") ]
                                        ]
                                    ]

                              else
                                text ""
                            ]
                        , div [ class "pair-actions" ]
                            [ button [ class "outline", onClick (PickPart p.partA) ] [ text "Inspect" ]
                            , button [ class "outline", onClick (InspectPair p.partA p.partB 1.8) ] [ text "Section" ]
                            , button [ class "outline", onClick (IsolateParts (p.partA ++ "," ++ p.partB)) ]
                                [ text
                                    (if s.isolatedParts == p.partA ++ "," ++ p.partB then
                                        "Show all"

                                     else
                                        "Isolate"
                                    )
                                ]
                            ]
                        ]

                sweeps =
                    List.drop 8 r.poses

                sweepRow sw =
                    div [ class "level-row" ]
                        [ div []
                            [ div [ class "level-name" ] [ text sw.name ]
                            , div [ class "level-detail" ] [ text sw.note ]
                            ]
                        , span [ class (statusClass sw.status) ] [ text (statusLabel sw.status) ]
                        ]
            in
            div []
                [ div [ class "caption" ] [ text "6-LEVEL VERIFICATION" ]
                , div [ class "level-list" ] (List.map levelRow r.levels)
                , if not (List.isEmpty sweeps) then
                    div []
                        [ div [ class "caption", style "margin-top" "16px" ] [ text "SUBSYSTEM KINEMATIC SWEEPS" ]
                        , div [ class "level-list" ] (List.map sweepRow sweeps)
                        ]

                  else
                    text ""
                , div [ class "caption", style "margin-top" "16px" ]
                    [ text
                        (if List.isEmpty failures then
                            "KEY BEARING & CONTACT PAIRS"

                         else
                            "INTERFERENCES (" ++ String.fromInt (List.length failures) ++ ")"
                        )
                    , if s.isolatedParts /= "" then
                        button [ class "label-switch", onClick ClearIsolation ] [ text "Show all" ]

                      else
                        text ""
                    ]
                , div [ class "pair-list" ] (List.map pairCard highlights)
                ]


stackTab : State -> Html Msg
stackTab s =
    let
        items =
            Maybe.map .stack (report s) |> Maybe.withDefault []

        row item =
            div [ class "stack-row" ]
                [ div [ class "stack-top" ]
                    [ span [ class "stack-name" ] [ text item.name ]
                    , span [ class (statusClass item.status) ] [ text (statusLabel item.status) ]
                    ]
                , div [ class "stack-vals" ]
                    [ strong []
                        [ text
                            (if item.maxMm < 0.5 then
                                fixed 1 (item.actualMm * 1000) ++ " µm"

                             else
                                fixed 3 item.actualMm ++ " mm"
                            )
                        ]
                    , span []
                        [ text
                            ("Range "
                                ++ (if item.maxMm < 0.5 then
                                        fixed 0 (item.minMm * 1000) ++ "–" ++ fixed 0 (item.maxMm * 1000) ++ " µm"

                                    else
                                        fixed 2 item.minMm ++ "–" ++ fixed 2 item.maxMm ++ " mm"
                                   )
                                ++ " · "
                                ++ item.provenance
                            )
                        ]
                    ]
                , div [ class "stack-note" ] [ text item.note ]
                ]
    in
    div []
        [ div [ class "caption" ] [ text "VERTICAL STACK BUDGET" ]
        , div [ class "desc" ] [ text "Casing stack from dial seat to rotor. The central hand posts project through the dial and are measured separately." ]
        , div [ class "stack-list" ] (List.map row items)
        ]


tolerancesTab : State -> Html Msg
tolerancesTab s =
    let
        d =
            s.draft

        dirty =
            perturbationKey s.draft /= perturbationKey s.applied

        slider label val minS maxS stepS msg =
            div [ class "tol-slider" ]
                [ div [ class "caption" ]
                    [ text label
                    , span []
                        [ text
                            ((if val > 0 then
                                "+"

                              else
                                ""
                             )
                                ++ fixed 3 val
                                ++ " mm"
                            )
                        ]
                    ]
                , input
                    [ A.type_ "range"
                    , A.min minS
                    , A.max maxS
                    , A.step stepS
                    , A.value (String.fromFloat val)
                    , onInput msg
                    ]
                    []
                ]

        driverRow drv =
            div [ class "driver-row" ]
                [ div [ class "spec" ]
                    [ span [] [ text drv.parameter ]
                    , strong [] [ text (fixed 1 drv.failureSharePct ++ "%") ]
                    ]
                , div [ class "driver-bar" ] [ span [ style "width" (fixed 0 drv.failureSharePct ++ "%") ] [] ]
                ]
    in
    div []
        [ div [ class "caption" ] [ text "LIVE PERTURBATION LAB" ]
        , div [ class "desc" ] [ text "Shift a dimension and re-verify in Open CASCADE. Collisions render in red inside the 3D cross-section." ]
        , slider "Pallet cock Z offset" d.palletCockZMm "-0.12" "0.12" "0.01" SetPalletZ
        , slider "Escape wheel Z offset" d.escapeWheelZMm "-0.12" "0.12" "0.01" SetEscapeZ
        , slider "Balance pivot radius Δ" d.balancePivotRadiusMm "-0.01" "0.015" "0.001" SetPivotR
        , slider "Balance rim Z offset" d.balanceRimZMm "-0.20" "0.20" "0.01" SetRimZ
        , div [ class "actions", style "margin" "10px 0 18px" ]
            [ button [ class "gold", disabled (busy s || not dirty), onClick ApplyPerturbation ]
                [ text
                    (if busy s then
                        "Verifying…"

                     else
                        "Run Open CASCADE"
                    )
                ]
            , button [ class "outline", disabled (busy s), onClick ResetPerturbation ] [ text "Reset" ]
            ]
        , div [ class "caption" ] [ text "MONTE CARLO SENSITIVITY", span [] [ text (String.fromInt s.mcReport.trials ++ " runs") ] ]
        , div [ class "tol-slider" ]
            [ div [ class "caption" ] [ text "MACHINING TOLERANCE", span [] [ text ("±" ++ fixed 0 (s.mcTolMm * 1000) ++ " µm") ] ]
            , input [ A.type_ "range", A.min "0.005", A.max "0.08", A.step "0.005", A.value (String.fromFloat s.mcTolMm), onInput SetMcTol ] []
            ]
        , div [ class "spec" ] [ span [] [ text "Assembly pass rate" ], strong [] [ text (fixed 1 s.mcReport.passRatePct ++ "%") ] ]
        , div [ class "spec" ] [ span [] [ text "Min balance sideshake" ], strong [] [ text (fixed 1 (s.mcReport.minSideshakeMm * 1000) ++ " µm") ] ]
        , div [ class "spec" ] [ span [] [ text "Min bridge clearance" ], strong [] [ text (fixed 1 (s.mcReport.minBridgeClearanceMm * 1000) ++ " µm") ] ]
        , div [ class "caption", style "margin-top" "12px" ] [ text "FAILURE SENSITIVITY DRIVERS" ]
        , div [] (List.map driverRow s.mcReport.drivers)
        ]


partsTab : State -> Html Msg
partsTab s =
    let
        asm =
            s.assembly

        reportFor id =
            report s
                |> Maybe.andThen (\r -> List.filter (\p -> p.id == id) r.parts |> List.head)

        partItem part =
            let
                chosen =
                    s.selectedPart == part.id

                rep =
                    reportFor part.id
            in
            div [ classList [ ( "cad-part-card", True ), ( "chosen", chosen ) ] ]
                [ button [ class "cad-part-btn", onClick (PickPart part.id) ]
                    [ div []
                        [ div [ class "pair-title" ] [ text part.name ]
                        , div [ class "pair-sub" ] [ text (part.reference ++ " · " ++ Cad.materialName part.material) ]
                        ]
                    , case rep of
                        Just r ->
                            span
                                [ class
                                    (if r.valid then
                                        "badge pass"

                                     else
                                        "badge fail"
                                    )
                                ]
                                [ text (fixed 1 r.massMg ++ " mg") ]

                        Nothing ->
                            span [ class "badge unknown" ] [ text "…" ]
                    ]
                , if chosen then
                    div [ class "cad-part-detail" ]
                        [ case rep of
                            Just r ->
                                div []
                                    [ div [ class "spec" ] [ span [] [ text "B-Rep volume" ], strong [] [ text (fixed 3 r.volumeMm3 ++ " mm³") ] ]
                                    , div [ class "spec" ] [ span [] [ text "Z extent" ], strong [] [ text (fixed 3 r.zMinMm ++ " .. " ++ fixed 3 r.zMaxMm ++ " mm") ] ]
                                    , div [ class "spec" ] [ span [] [ text "B-Rep faces" ], strong [] [ text (String.fromInt r.faceCount) ] ]
                                    ]

                            Nothing ->
                                text ""
                        , div [ class "caption", style "margin-top" "8px" ] [ text "DIMENSION PROVENANCE" ]
                        , div [ class "prov-list" ]
                            (List.map
                                (\( label, dim ) ->
                                    div [ class "prov-row" ]
                                        [ div [ class "prov-head" ]
                                            [ span [] [ text label ]
                                            , strong [] [ text (fixed 3 (Cad.mm dim)) ]
                                            ]
                                        , div [ class "prov-meta" ]
                                            [ span [ class ("prov-tag " ++ String.toLower (Cad.provenanceKind dim)) ] [ text (Cad.provenanceKind dim) ]
                                            , text (" " ++ Cad.provenanceSource dim)
                                            ]
                                        ]
                                )
                                part.dimensions
                            )
                        , div [ class "pair-actions", style "margin-top" "8px" ]
                            [ button [ class "outline", onClick (IsolateParts part.id) ]
                                [ text
                                    (if s.isolatedParts == part.id then
                                        "Show all"

                                     else
                                        "Isolate"
                                    )
                                ]
                            , if part.catalogueStep > 0 then
                                button [ class "outline", onClick (OpenManual part.catalogueStep) ] [ text "Manual" ]

                              else
                                text ""
                            ]
                        ]

                  else
                    text ""
                ]

        subsystemPill label ids =
            button
                [ class
                    (if s.isolatedParts == ids then
                        "chosen"

                     else
                        ""
                    )
                , onClick
                    (if ids == "" then
                        ClearIsolation

                     else
                        IsolateParts ids
                    )
                ]
                [ text label ]

        visibleParts =
            if s.isolatedParts == "" then
                asm.parts

            else
                let
                    allowed =
                        String.split "," s.isolatedParts
                in
                List.filter (\p -> List.member p.id allowed) asm.parts
    in
    div []
        [ div [ class "caption" ] [ text (String.fromInt (List.length visibleParts) ++ " OF " ++ String.fromInt (List.length asm.parts) ++ " VERIFIED CALIBER PARTS") ]
        , div [ class "segmented part-filter" ]
            [ subsystemPill "All" ""
            , subsystemPill "Escapement" "escape-wheel,pallet-fork,pallet-cock,pallet-screws,balance-complete,balance-cock,balance-screw,stud-screw,upper-diashock-spring,lower-diashock-spring"
            , subsystemPill "Train" "barrel-complete,center-wheel,center-cock,center-screw,third-wheel,fourth-wheel,train-bridge,train-screws,ratchet-wheel,crown-wheel,ratchet-screw,click-assembly"
            , subsystemPill "Keyless" keylessParts
            , subsystemPill "Dial" "dial-holding-ring,eccentric-dial-pins,dial-feet"
            ]
        , div [ class "part-cards" ] (List.map partItem visibleParts)
        ]



-- STAGE CONTROLS


picker : State -> Html Msg
picker s =
    Picker.view "Area of the movement"
        SetFocus
        s.focus
        [ ( "", [ ( "full", "Full movement" ) ] )
        , ( "Main plate", [ ( "plate", "Plate" ), ( "dial-feet", "Dial feet" ), ( "screw", "022 468 screw" ) ] )
        , ( "Barrel", [ ( "barrel", "Barrel & ratchet" ), ( "lid", "Open barrel" ), ( "click", "Click" ) ] )
        , ( "Train & escapement", [ ( "train", "Going train" ), ( "escape", "Escape pivot" ), ( "fork", "Fork pivot" ), ( "balance", "Balance pivot" ) ] )
        , ( "Diashock", [ ( "shock", "Upper Diashock" ), ( "shock-dial", "Lower Diashock" ) ] )
        , ( "Dial side", [ ( "keyless", "Keyless works" ) ] )
        ]


dock : Float -> Crown.State -> State -> Html Msg
dock elapsed crownState s =
    let
        tab control label value =
            button [ classList [ ( "chosen", s.control == control ) ], onClick (ShowControl control), pressed (s.control == control) ]
                [ text label
                , if value == "" then
                    text ""

                  else
                    span [] [ text value ]
                ]
    in
    div [ class "card cad-dock" ]
        [ div [ class "segmented" ]
            [ tab Section "Section" (axisName s.sectionAxis)
            , tab Cycle "Cycle" (String.fromInt (s.poseIndex + 1))
            , tab Crown "Crown" ""
            ]
        , div [ class "control-row" ]
            (case s.control of
                Section ->
                    sectionControls s

                Cycle ->
                    cycleControls s

                Crown ->
                    crownControls s elapsed crownState
            )
        ]


segment : Bool -> Msg -> String -> Html Msg
segment on msg label =
    button [ classList [ ( "chosen", on ) ], onClick msg, pressed on ] [ text label ]


axisName : SectionAxis -> String
axisName axis =
    case axis of
        Off ->
            ""

        AxisX ->
            "X"

        AxisY ->
            "Y"

        AxisZ ->
            "Z"


sectionControls : State -> List (Html Msg)
sectionControls s =
    let
        ( minPos, maxPos ) =
            case s.sectionAxis of
                Off ->
                    ( "0", "4.5" )

                AxisX ->
                    ( "-2", "14" )

                AxisY ->
                    ( "-6", "8" )

                AxisZ ->
                    ( "0", "4.4" )

        axis value label =
            segment (s.sectionAxis == value) (SetSectionAxis value) label
    in
    div [ class "segmented axes" ] [ axis Off "Off", axis AxisX "X", axis AxisY "Y", axis AxisZ "Z" ]
        :: (if s.sectionAxis == Off then
                [ span [ class "note" ] [ text "Slice along an axis" ] ]

            else
                [ input
                    [ A.type_ "range"
                    , A.min minPos
                    , A.max maxPos
                    , A.step "0.02"
                    , A.value (String.fromFloat s.sectionPosMm)
                    , A.attribute "aria-label" "Section plane position in mm"
                    , onInput SetSectionPos
                    ]
                    []
                , span [ class "readout" ] [ text (fixed 2 s.sectionPosMm ++ " mm") ]
                ]
           )


serviceAmount : State -> String
serviceAmount s =
    if s.focus /= "dial-feet" then
        String.fromInt (round (s.explode * 100)) ++ "%"

    else if s.explode <= 0.5 then
        String.fromInt (round (360 * s.explode)) ++ "°"

    else
        fixed 2 (1.8 * (2 * s.explode - 1)) ++ " mm"


separation : State -> Html Msg
separation s =
    div [ class "card separation" ]
        [ span [] [ text (serviceName s.focus) ]
        , input
            [ A.type_ "range"
            , A.min "0"
            , A.max "1"
            , A.step "0.02"
            , A.value (String.fromFloat s.explode)
            , A.attribute "aria-label" (serviceName s.focus)
            , onInput SetExplode
            ]
            []
        , span [ class "amount" ] [ text (serviceAmount s) ]
        , if s.focus == "dial-feet" then
            span [ class "note wide" ] [ text "Turn both eccentrics, then withdraw the feet." ]

          else
            text ""
        ]


cycleControls : State -> List (Html Msg)
cycleControls s =
    let
        label =
            if s.cyclePlaying then
                "Pause escapement cycle"

            else
                "Play escapement cycle"

        step idx pose =
            button [ classList [ ( "chosen", idx == s.poseIndex ) ], title pose.name, onClick (SelectPose idx) ] [ text (String.fromInt (idx + 1)) ]
    in
    [ button [ class "tool", title label, A.attribute "aria-label" label, onClick ToggleCyclePlay ]
        [ icon
            (if s.cyclePlaying then
                "Pause"

             else
                "Play"
            )
        ]
    , div [ class "segmented" ] (List.indexedMap step s.assembly.dynamicPoses)
    , case report s |> Maybe.andThen (\r -> List.drop s.poseIndex r.poses |> List.head) of
        Just pose ->
            span [ class "note wide", title pose.note ]
                [ span [ class (statusClass pose.status) ] [ text (statusLabel pose.status) ]
                , text (pose.phase ++ " · " ++ pose.note)
                ]

        Nothing ->
            text ""
    ]


crownControls : State -> Float -> Crown.State -> List (Html Msg)
crownControls s elapsed crownState =
    let
        face =
            Crown.readout elapsed crownState

        pad n =
            String.padLeft 2 '0' (String.fromInt n)

        detent position label =
            segment (crownState.position == position) (Operate (Crown.Pull position)) label

        adjust action label =
            button [ onClick (Operate action) ] [ text label ]

        inLabel =
            if s.canManualWind then
                "In (Wind)"

            else
                "In (Run)"

        outLabel =
            if s.isQuartz || not s.canManualWind then
                "Out (Set / Hack)"

            else
                "Out (Time)"

        inButtons =
            if s.canManualWind then
                [ adjust (Crown.WindCrown 1) "Wind +1", adjust (Crown.WindCrown 5) "Wind +5" ]

            else
                [ adjust (Crown.Pull Crown.Time) "Pull to Set / Hack" ]
    in
    [ div [ class "segmented" ] [ detent Crown.In inLabel, detent Crown.Time outLabel ]
    , span [ class "readout", A.attribute "aria-live" "polite" ] [ text (pad face.hour ++ ":" ++ pad face.minute) ]
    , div [ class "segmented adjust" ]
        (case crownState.position of
            Crown.In ->
                inButtons

            Crown.Time ->
                [ adjust (Crown.Turn -60) "−1 h", adjust (Crown.Turn -1) "−1 m", adjust (Crown.Turn 1) "+1 m", adjust (Crown.Turn 60) "+1 h" ]
        )
    ]
