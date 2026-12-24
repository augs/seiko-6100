module Exploded exposing (Mode(..), Msg(..), State, controls, frame, initial, layout, orientation, parts, shockScene, special, update, view)

import AutomaticSubsystem
import Catalogue
import Crown
import Dict
import Geometry exposing (..)
import Html exposing (Html, aside, button, div, span, text)
import Html.Attributes as A exposing (class)
import Html.Events exposing (onClick, onInput)
import Json.Encode as E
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


type alias State =
    { mode : Mode, amount : Float, diagram : Bool, context : Bool }


type Msg
    = Choose Mode
    | Separate Float
    | Style Bool
    | Context
    | Source Int
    | CrownAction Crown.Action


initial =
    State Stack 0.88 False False


update event s =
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

                        _ ->
                            0
                , diagram =
                    if m == Jewel then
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

        _ ->
            s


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
    E.object [ ( "programs", Shaders.programs ), ( "layers", E.list identity [ layer 0 [ Shock.staff ], layer 1 (List.take 2 Shock.housing), layer 2 [ at 0 0 -0.088 [ Shock.jewel ] ], layer 3 [ Shock.cap ], layer 4 [ Shock.keeper ] ] ) ]


parts mode =
    case mode of
        Stack ->
            0 :: Catalogue.numbers

        Plate ->
            [ 0 ]

        Keys ->
            [ 0, 3, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 50, 51, 52, 53, 55, 56 ]

        Seat ->
            [ 0, 32, 33, 34, 46 ]

        Jewel ->
            [ 2 ]

        Diashock ->
            [ 0, 1, 2, 3, 4 ]

        Part n ->
            [ n ]



-- Reverse the assembly order: back out the two screws, raise the cock,
-- then lift the wheel and fork off their pivots. Both meet at the same level.


layout mode gap =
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
    List.map (\n -> ( n, lift n )) (parts mode)



-- The pallet-cock screws drop freely until the thread engages, then
-- turn clockwise for the last 0.85 mm (estimated 0.18 mm pitch).


screwTurn mode gap =
    if mode == Seat then
        let
            offsets =
                Dict.fromList (layout mode gap)

            lift =
                Dict.get 32 offsets |> Maybe.withDefault 0

            seat =
                Dict.get 33 offsets |> Maybe.withDefault 0
        in
        tau * min 0.85 ((lift - seat) * 1.37) / 0.18

    else
        0


frame v s =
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
            orientation s.mode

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
                                 , (if Catalogue.page n == 2 then
                                        -1

                                    else
                                        1
                                   )
                                    * g
                                    * 7
                                 )
                                    :: ( 0, 0 )
                                    :: List.map (\i -> ( i, 0 )) (List.filter ((<) n) Catalogue.numbers)
                                )
                          )
                        ]

                    else
                        [ ( "layout", coding [ ( n, 0 ) ] ), ( "fit", E.string (String.fromInt n) ) ]

                _ ->
                    [ ( "layout", coding (layout s.mode g) ) ]

        release =
            if s.mode == Part 41 then
                vec AutomaticSubsystem.magicLever.release

            else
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
    , ( "hidden", E.list E.string [] )
    , ( "screwTurn", E.float (screwTurn s.mode g) )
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


view : Float -> Crown.State -> State -> Html Msg
view elapsed crown s =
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

        info =
            case s.mode of
                Seat ->
                    div [] [ preset "Pallet cock · 161 004" "Follow the escape wheel and pallet staff into their bearings, then fit the cock and its two 012 066 screws.", div [ class "steps" ] [ phase 1 "Lift", phase 0.55 "Bridge", phase 0 "Seat" ] ]

                Keys ->
                    Html.map CrownAction (Crown.panel elapsed crown)

                Plate ->
                    preset "Main plate" "The bearing seats, screw bores, stem slot and reliefs share the pivot layout of the train."

                Diashock ->
                    div [] [ preset "Diashock · 014 217" "Turn each foot to the single relief in the rim and lift it through. Reverse the sequence to seat the spring.", div [ class "steps" ] [ phase 0 "Seat", phase 0.2 "1", phase 0.4 "2", phase 0.6 "3", phase 1 "Lift" ] ]

                Jewel ->
                    preset "Hole jewel" "The rounded oil sink leads into a through bore. Tilt to inspect its profile."

                Stack ->
                    preset "Assembly axis" "Adjust separation or drag to orbit. Pick a component to open its service step."

                Part n ->
                    let
                        item =
                            Catalogue.get n
                    in
                    div []
                        [ preset ("Fig. " ++ String.fromInt n ++ " · " ++ item.code) item.name
                        , div [ class "steps" ] [ button [ class "outline", A.disabled (n == 1), onClick (Choose (Part (Catalogue.previous n))) ] [ text "Previous" ], button [ class "outline", A.disabled (n == 56), onClick (Choose (Part (Catalogue.next n))) ] [ text "Next" ] ]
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
    in
    aside [ class "pair-panel build-panel", A.attribute "aria-label" "Exploded view" ]
        [ div [ class "list" ]
            (div [ class "caption" ] [ text "ASSEMBLIES · EXPLODED" ]
                :: List.map menu [ ( Stack, "Complete stack", "01" ), ( Plate, "Main plate", "02" ), ( Seat, "Fit escapement", "03" ), ( Keys, "Keyless works", "04" ), ( Diashock, "Diashock", "05" ), ( Jewel, "Hole jewel", "06" ) ]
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
                            :: List.map (\a -> Html.option [ A.selected (s.mode == Part a.number), A.value (String.fromInt a.number) ] [ text (String.fromInt a.number ++ " · " ++ a.name) ]) Catalogue.entries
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
    in
    if slider then
        div [ class "card separation" ] [ span [] [ text "Separation" ], Html.input [ A.type_ "range", A.min "0", A.max "100", A.attribute "aria-label" "Separation", A.value (String.fromInt (round (100 * s.amount))), onInput (String.toFloat >> Maybe.withDefault 0 >> (\n -> Separate (n / 100))) ] [], span [ class "amount" ] [ text (String.fromInt (round (s.amount * 100)) ++ "%") ] ]

    else
        text ""
