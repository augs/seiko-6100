module Manual exposing (Msg(..), State, follow, initial, isOpen, pinned, update, view, viewFor)

import Caliber
import Catalogue
import Format exposing (fixed)
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (on, onClick, onInput, preventDefaultOn)
import Html.Keyed
import Json.Decode as D
import Json.Encode as E
import Ui exposing (icon)


type alias ViewPan =
    { zoom : Float, x : Float, y : Float, drag : Maybe ( Float, Float ) }


defaultPan : ViewPan
defaultPan =
    { zoom = 1, x = 0, y = 0, drag = Nothing }


type State
    = Closed
    | Info
    | Preview Int ViewPan
    | Failure String


initial : State
initial =
    Closed


pinned state =
    case state of
        Preview _ _ ->
            True

        _ ->
            False


follow stepNumber state =
    case state of
        Preview _ pan ->
            Preview (Catalogue.page stepNumber) pan

        _ ->
            state


isOpen state =
    state /= Closed


type Msg
    = Close
    | Notes
    | Open Int
    | Wheel Float
    | Grab Float Float
    | Drag Float Float
    | Release
    | Error String
    | Inspect Int
    | TogglePart Int
    | FocusPart Int
    | SoloPart Int
    | BackToMesh
    | ShowAllParts
    | HideCovers
    | ShowGearsOnly
    | HideAllParts


update : Msg -> State -> State
update msg state =
    case ( msg, state ) of
        ( Close, _ ) ->
            Closed

        ( Notes, _ ) ->
            Info

        ( Open n, _ ) ->
            Preview n defaultPan

        ( Wheel dy, Preview n pan ) ->
            let
                nextZoom =
                    clamp 1.0 5.0 (pan.zoom * e ^ (-dy * 0.0022))

                ratio =
                    nextZoom / pan.zoom
            in
            if nextZoom <= 1.01 then
                Preview n { pan | zoom = 1.0, x = 0, y = 0 }

            else
                Preview n { pan | zoom = nextZoom, x = pan.x * ratio, y = pan.y * ratio }

        ( Grab x y, Preview n pan ) ->
            Preview n { pan | drag = Just ( x, y ) }

        ( Drag x y, Preview n pan ) ->
            case pan.drag of
                Just ( px, py ) ->
                    Preview n { pan | x = pan.x + (x - px), y = pan.y + (y - py), drag = Just ( x, y ) }

                Nothing ->
                    state

        ( Release, Preview n pan ) ->
            Preview n { pan | drag = Nothing }

        ( Error problem, Preview _ _ ) ->
            Failure problem

        _ ->
            state


page : Int -> Html Msg
page n =
    node "pdf-page"
        [ property "pageNumber" (E.int n)
        , on "pdf-error" (D.field "detail" (D.map Error D.string))
        ]
        []


para s =
    p [] [ text s ]


guideNavFor : Caliber.Spec -> Int -> Html Msg
guideNavFor spec stepNumber =
    let
        nums =
            Caliber.catalogueNumbers spec

        firstNum =
            List.head nums |> Maybe.withDefault 1

        lastNum =
            List.reverse nums |> List.head |> Maybe.withDefault 56

        choice entry =
            option [ selected (stepNumber == entry.number), value (String.fromInt entry.number) ] [ text (String.fromInt entry.number ++ " · " ++ entry.name) ]

        item =
            Caliber.catalogueGet spec stepNumber

        hasSelected =
            stepNumber > 0 && List.member stepNumber nums
    in
    div [ class "guide-nav" ]
        [ button [ class "gold", title "Previous part", disabled (not hasSelected || stepNumber <= firstNum), onClick (Inspect (Caliber.prevStep spec stepNumber)) ] [ text "‹" ]
        , select [ class "part-select", attribute "aria-label" "Manual part", onInput (String.toInt >> Maybe.withDefault firstNum >> Inspect) ] (option [ disabled True, selected (not hasSelected) ] [ text "Browse catalogue parts" ] :: List.map choice spec.catalogue)
        , button [ class "gold", title "Next part", disabled (not hasSelected || stepNumber >= lastNum), onClick (Inspect (Caliber.nextStep spec stepNumber)) ] [ text "›" ]
        , if hasSelected then
            div [ class "manual-number" ]
                [ text
                    (if item.code == "" then
                        item.name

                     else
                        "PART NO.  " ++ item.code
                    )
                ]

          else
            text ""
        ]


notesFor : Caliber.Spec -> List (Html Msg)
notesFor spec =
    let
        summaryLine =
            spec.brand
                ++ " "
                ++ spec.code
                ++ " ("
                ++ spec.subtitle
                ++ ") — Ø"
                ++ fixed 1 spec.profile.diameter
                ++ " mm × "
                ++ fixed 2 spec.profile.height
                ++ " mm, "
                ++ String.fromInt spec.profile.jewels
                ++ " jewels, "
                ++ Caliber.driveSummary spec
                ++ "."
    in
    case spec.id of
        "seiko-8f56a" ->
            [ para summaryLine
            , para "High-accuracy thermo-compensated 196,608 Hz quartz movement (±20 sec/year) featuring a true independent-hour GMT train driven by a 2-pole step motor (4002 115 coil, 4239 115 stator, 4146 116 rotor) and a perpetual calendar to the year 2100 driven by a piezoelectric ultrasonic motor (4234 115 stator, 4062 117 rotor)."
            , para "Powered by a BR2412 / CR2412 3.0 V lithium cell (~10-year life, < 1.3 µA whole-movement consumption). Battery changes require an AC All-Reset (> 3 s) followed by Ø / Y / M / D perpetual calendar terminal programming."
            , para ("Use Service for the 19-step disassembly and 18-step reassembly & Moebius lubrication checklist, or open the Parts Catalogue to inspect and toggle all " ++ String.fromInt (List.length spec.catalogue) ++ " individual 8F56A components.")
            ]

        "citizen-a710g" ->
            [ para summaryLine
            , para "Citizen Eco-Drive solar quartz movement (32,768 Hz, 9 jewels) with a translucent dial over an amorphous silicon solar cell charging an MT920 secondary capacitor cell."
            , para "Features a 2-pole stepping motor, jewelled 9-jewel going train bridge, dual-time hour correction train, and strict dry-zone assembly around the stator bore, coil leads, and solar contacts."
            , para ("Use Service for the disassembly, lubrication, and reassembly checklist, or open the Parts Catalogue to inspect and toggle all " ++ String.fromInt (List.length spec.catalogue) ++ " individual A710G components.")
            ]

        "seiko-6106a" ->
            [ para summaryLine
            , para "Seiko 6106A (Cal. 6106A 25J, Seiko Five Deluxe) extends the 61A architecture with Seiko's bi-directional Magic Lever automatic winding framework, day/date calendar mechanism, and a second-setting (hacking) lever."
            , para "Automatic-only winding (no manual-wind crown engagement): the oscillating weight drives the pawl lever and transmission wheel to wind the slipping mainspring barrel."
            , para ("Use Service for full disassembly and reassembly checklists with Moebius lubrication points, or open the Parts Catalogue to inspect and toggle all " ++ String.fromInt (List.length spec.catalogue) ++ " individual 6106A components.")
            ]

        _ ->
            [ para summaryLine
            , para "Seiko’s Basic Calibre 61A 21J (Catalog No. 61-00-1, Skyliner 6100-8000) is a 12-ligne (27.0 mm × 3.55 mm) manual-wind, time-only, 21-jewel caliber beating at 21,600 vibrations per hour (3 Hz) with sweep center seconds, Diashock on the balance, and Diafix cap jewels on the third and escape wheels."
            , para "Turning the crown in the In position manually winds the barrel via the 34T captive crown wheel and 52T ratchet wheel; pulling the crown to click 1 sets the hands while the non-hacking sweep seconds continues running."
            , para "Derived from Arkham’s MIT-licensed Seiko 7009A Movement Studio. Includes the verified Seiko 6100A going train (84:12 / 80:10 / 60:8 / 96:8), fixed-end 0401525 mainspring in Ø 9.5 mm barrel, manual-wind 111 614 bridge, four Diafix settings, and interactive disassembly, reassembly & lubrication checklists."
            ]


view : Int -> State -> Html Msg
view =
    viewFor Caliber.default [] False


viewFor : Caliber.Spec -> List String -> Bool -> Int -> State -> Html Msg
viewFor spec hidden isSolo selectedStep state =
    let
        modal heading children =
            div [ class "veil" ]
                [ button [ class "backdrop", attribute "aria-label" "Dismiss", onClick Close ] []
                , section
                    [ class "dialog"
                    , attribute "role" "dialog"
                    , attribute "aria-modal" "true"
                    , attribute "aria-label" heading
                    ]
                    (div [ class "head" ] [ h2 [] [ text heading ], button [ class "tool", attribute "aria-label" "Close", onClick Close ] [ text "×" ] ] :: children)
                ]
    in
    case state of
        Closed ->
            text ""

        Info ->
            modal ("Reconstruction notes · " ++ spec.brand ++ " " ++ spec.code)
                (notesFor spec)

        Failure problem ->
            modal "Parts catalogue"
                [ pre [] [ text problem ] ]

        Preview _ _ ->
            let
                allEntries =
                    Catalogue.Entry 0 0 0 "main-plate" "" "Main plate" :: spec.catalogue

                isHidden entry =
                    List.member (String.fromInt entry.number) hidden || List.member entry.part hidden

                visibleCount =
                    List.length (List.filter (not << isHidden) allEntries)

                totalCount =
                    List.length allEntries

                entryRow entry =
                    let
                        partHidden =
                            isHidden entry
                    in
                    div
                        [ classList
                            [ ( "cat-row", True )
                            , ( "chosen", entry.number == selectedStep )
                            , ( "is-hidden", partHidden )
                            ]
                        ]
                        [ button
                            [ class "cat-eye"
                            , onClick (TogglePart entry.number)
                            , title
                                (if partHidden then
                                    "Show " ++ entry.name

                                 else
                                    "Hide " ++ entry.name
                                )
                            , attribute "aria-label"
                                (if partHidden then
                                    "Show " ++ entry.name

                                 else
                                    "Hide " ++ entry.name
                                )
                            , attribute "aria-pressed"
                                (if partHidden then
                                    "false"

                                 else
                                    "true"
                                )
                            ]
                            [ icon
                                (if partHidden then
                                    "EyeOff"

                                 else
                                    "Eye"
                                )
                            ]
                        , button
                            [ class "cat-main"
                            , onClick
                                (if isSolo then
                                    SoloPart entry.number

                                 else
                                    FocusPart entry.number
                                )
                            , title
                                (if isSolo then
                                    "Solo " ++ entry.name

                                 else
                                    "Highlight " ++ entry.name ++ " in mesh"
                                )
                            ]
                            [ span [ class "cat-num" ] [ text (String.fromInt entry.number) ]
                            , span [ class "cat-name" ] [ text entry.name ]
                            , if entry.code /= "" then
                                span [ class "cat-code" ] [ text entry.code ]

                              else
                                text ""
                            ]
                        , button
                            [ classList
                                [ ( "cat-solo", True )
                                , ( "active", isSolo && entry.number == selectedStep )
                                ]
                            , onClick (SoloPart entry.number)
                            , title ("Solo " ++ entry.name)
                            ]
                            [ text "Solo" ]
                        ]
            in
            section [ class "manual-pane" ]
                [ div [ class "manual-head" ]
                    [ span [] [ text (spec.brand ++ " " ++ spec.code ++ " · Parts Catalogue") ]
                    , button [ class "tool", onClick Close, title "Close catalogue", attribute "aria-label" "Close catalogue" ] [ text "×" ]
                    ]
                , div [ class "manual-tools" ]
                    [ div [ class "manual-status" ]
                        (if isSolo then
                            [ button [ class "back-mesh", onClick BackToMesh ] [ text "← Back to mesh" ]
                            , span [ class "vis-count" ] [ text (String.fromInt visibleCount ++ "/" ++ String.fromInt totalCount ++ " visible") ]
                            ]

                         else
                            [ span [ class "vis-count" ] [ text (String.fromInt visibleCount ++ "/" ++ String.fromInt totalCount ++ " visible · tap eye to inspect mesh") ] ]
                        )
                    , div [ class "preset-row" ]
                        [ button
                            [ classList [ ( "preset-btn", True ), ( "active", not isSolo && visibleCount == totalCount ) ]
                            , onClick ShowAllParts
                            ]
                            [ text "All" ]
                        , button
                            [ class "preset-btn"
                            , onClick HideCovers
                            , title "Hide hands, dial, bridges, plates & covers to inspect internal gears"
                            ]
                            [ text "No covers" ]
                        , button
                            [ class "preset-btn"
                            , onClick ShowGearsOnly
                            , title "Show only gears, pinions, wheels & rotors to inspect tooth meshing"
                            ]
                            [ text "Gears" ]
                        , button
                            [ classList [ ( "preset-btn", True ), ( "active", not isSolo && visibleCount == 0 ) ]
                            , onClick HideAllParts
                            ]
                            [ text "None" ]
                        ]
                    ]
                , div [ class "sheet" ]
                    [ div [ class "cat-list" ]
                        (List.map entryRow allEntries)
                    ]
                , guideNavFor spec selectedStep
                ]
