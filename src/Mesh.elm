module Mesh exposing (Msg(..), State, advance, initial, next, overlay, panel, picker, scrubber, stage, update)

import AutomaticSubsystem
import Cycloid
import Dict exposing (Dict)
import Geometry exposing (..)
import Html exposing (Html, button, div, span, text)
import Html.Attributes as A exposing (class, title)
import Html.Events exposing (on, onClick, onInput, preventDefaultOn)
import Json.Decode as D
import Json.Encode as E
import Layout
import Picker
import Profile exposing (Profile)
import Shaders
import Svg
import Svg.Attributes as S
import Train exposing (Pair)
import TrainSubsystem
import Wheel


type alias Study =
    { name : String, left : String, right : String, pair : Pair }


escapeStudy : Profile -> Study
escapeStudy p =
    Study "Fourth → escape" "Fourth wheel" "Escape pinion" (Train.fourth p.rate)


studies : Profile -> List Study
studies p =
    [ Study "Barrel → center" "Barrel" "Center pinion" Train.barrel
    , Study "Center → third" "Center wheel" "Third pinion" Train.center
    , Study "Third → fourth" "Third wheel" "Fourth pinion" Train.third
    , escapeStudy p
    , Study "Cannon → minute" "Cannon pinion" "Minute wheel" Train.cannon
    , Study "Minute → hour" "Minute pinion" "Hour wheel" Train.hour
    , Study "Hour → calendar" "Hour wheel" "Intermediate wheel" Train.calendar
    , Study "Calendar → date" "Intermediate pinion" "Date driver" Train.dateWheel
    , Study "Rotor → reduction" "Rotor pinion" "First reduction" Train.automatic
    , Study "Reduction → ratchet" "Second reduction" "Ratchet wheel" Train.winding
    ]


type alias State =
    { study : Study, world : E.Value, cycles : Float, zoom : Float, tilted : Bool, guides : Bool, fit : Bool, drag : Maybe ( Float, Float ), points : Dict Int ( Float, Float ) }


type Msg
    = Choose Study
    | ToggleGuides
    | Tilt
    | Fit
    | Zoom Float
    | Reset
    | Start Int Float Float
    | Move Int Float Float
    | End Int
    | Scrub String


initial p =
    selectStudy (escapeStudy p)


selectStudy study =
    State study (world study.pair) 0 1 True True False Nothing Dict.empty


advance delta state =
    if state.drag == Nothing then
        { state | cycles = state.cycles + delta * 0.5 }

    else
        state


next state =
    { state | cycles = state.cycles + 1 / 12 }


spread : Dict Int ( Float, Float ) -> Maybe Float
spread points =
    case Dict.values points of
        ( ax, ay ) :: ( bx, by ) :: _ ->
            Just (max 1 (sqrt ((ax - bx) ^ 2 + (ay - by) ^ 2)))

        _ ->
            Nothing


update : Msg -> State -> State
update msg state =
    case msg of
        Choose study ->
            let
                new =
                    selectStudy study
            in
            { new | guides = state.guides, tilted = state.tilted, fit = state.fit }

        ToggleGuides ->
            { state | guides = not state.guides }

        Tilt ->
            { state | tilted = not state.tilted }

        Fit ->
            { state | fit = not state.fit, zoom = 1 }

        Zoom k ->
            { state | zoom = clamp 0.45 5 (state.zoom * k) }

        Reset ->
            { state | zoom = 1, tilted = True, fit = False, cycles = 0 }

        Start id x y ->
            { state
                | points = Dict.insert id ( x, y ) state.points
                , drag =
                    if Dict.isEmpty state.points then
                        Just ( x, y )

                    else
                        Nothing
            }

        Move id x y ->
            let
                points =
                    Dict.update id (Maybe.map (always ( x, y ))) state.points
            in
            case ( state.drag, spread state.points, spread points ) of
                ( _, Just before, Just after ) ->
                    update (Zoom (after / before)) { state | points = points }

                ( Just ( x0, y0 ), _, _ ) ->
                    { state | points = points, drag = Just ( x, y ), cycles = state.cycles + (x - x0 + y0 - y) / 160 }

                _ ->
                    state

        End id ->
            { state | points = Dict.remove id state.points, drag = Nothing }

        Scrub raw ->
            case String.toFloat raw of
                Nothing ->
                    state

                Just phase ->
                    { state | cycles = toFloat (floor state.cycles) + phase / 1000 }



-- The loupe and movement share the same profiles. A unit in this view is one module.


world : Pair -> E.Value
world pair =
    let
        left =
            toFloat pair.wheel / 2

        right =
            toFloat pair.pinion / 2

        dark =
            ( 0x001B1E25, 0 )

        steel =
            ( 0x00C5CBD3, 1 )

        brass =
            ( 0x00E9AF4E, 1 )

        highlight =
            ( 0x00FFE3A1, 2 )

        iron =
            ( 0x00666F7E, 1 )

        blue =
            ( 0x001D4681, 1 )

        ringLine r w z mat =
            insetPlate 0.01 0.003 mat (circle r) [ circle (r - w) ] |> List.singleton |> at 0 0 z

        hub r =
            let
                s =
                    min 2.72 (r * 0.48)
            in
            [ ring 0 0 0 s 0.09 iron (s * 0.9)
            , disc 0 0 0 (s * 0.91) 0.12 dark
            , disc 0 0 0.13 (s * 0.82) 0.19 brass
            , disc 0 0 0.34 (s * 0.715) 0.04 rubyEdge
            , disc 0 0 0.39 (s * 0.64) 0.1 ruby
            , ringLine (s * 0.5) 0.045 0.53 rubyGlint
            , disc 0 0 0.53 (s * 0.37) 0.11 dark
            , disc 0 0 0.66 (s * 0.29) 0.09 steel
            , disc 0 0 0.77 (s * 0.19) 0.05 blue
            ]

        gearGroup name x r n mate gold =
            let
                mat =
                    if gold then
                        brass

                    else
                        steel

                edge =
                    if gold then
                        highlight

                    else
                        steel

                recessed =
                    if gold then
                        ( 0x00946127, 1 )

                    else
                        iron

                spokes =
                    if n == pair.wheel && pair.offset == Layout.escape then
                        4

                    else if n == pair.wheel && (pair == Train.center || pair == Train.third) then
                        3

                    else
                        0

                body =
                    let
                        ratchet =
                            let
                                mm =
                                    Train.moduleSize Train.winding * 1.37
                            in
                            List.map (\( u, v ) -> ( u / mm, v / mm )) TrainSubsystem.ratchetTeeth

                        blank =
                            if pair /= Train.winding then
                                Wheel.cut n mate r 1.4 mat spokes

                            else if n == pair.wheel then
                                insetPlate 1.4 0.038 mat (AutomaticSubsystem.reductionPinion r) []

                            else
                                insetPlate 1.4 0.038 mat ratchet []
                    in
                    at 0 0 -1.4 [ blank ]

                turning =
                    if r > 6 then
                        [ ringLine (r - 1.52) 0.04 0.013 recessed, ringLine (r - 1.61) 0.045 0.014 edge ]

                    else
                        []

                ticks =
                    if n < 25 then
                        []

                    else
                        repeat n
                            (\a i ->
                                radial (r - 1.83)
                                    a
                                    [ bar 0
                                        0
                                        0.017
                                        (if modBy 4 i == 0 then
                                            0.24

                                         else
                                            0.115
                                        )
                                        0.025
                                        0.012
                                        recessed
                                        0
                                    ]
                            )

                windows =
                    if spokes > 0 then
                        Wheel.face r 0.012 recessed edge

                    else
                        []

                recesses =
                    if r < 3.9 || spokes > 0 then
                        []

                    else
                        repeat 6 (\a _ -> radial (r * 0.58) a [ disc 0 0 0.01 0.32 0.018 iron, disc 0 0 0.04 0.25 0.015 dark, disc 0 0 0.066 0.17 0.012 blue ])
            in
            pivot name x (body :: turning ++ ticks ++ windows ++ recesses ++ hub r)

        pivot name x items =
            group name x 0 0 0 0 items

        layer =
            E.object
                [ ( "id", E.string "mesh" )
                , ( "offset", E.float 0 )
                , ( "children"
                  , E.list identity
                        [ gearGroup "input" -left left pair.wheel pair.pinion (left >= right)
                        , gearGroup "output" right right pair.pinion pair.wheel (left < right)
                        ]
                  )
                ]
    in
    E.object [ ( "programs", Shaders.programs ), ( "layers", E.list identity [ layer ] ) ]


layout v state =
    let
        pair =
            state.study.pair

        a =
            toFloat pair.wheel / 2

        b =
            toFloat pair.pinion / 2

        w =
            v.width

        h =
            v.height

        available =
            max 150
                (h
                    - (if w < 600 then
                        213

                       else
                        200
                      )
                )

        unit =
            state.zoom
                * (if state.fit then
                    min ((w - 68) / (2 * (a + b) + 4)) (available / (2 * max a b + 3))

                   else
                    min (w / 21) (available / 13.4)
                  )

        origin =
            if state.fit then
                (a - b) * unit

            else
                clamp -1.1 1.1 ((a - b) / 5) * unit

        tilt =
            if state.tilted then
                -0.32

            else
                0
    in
    { unit = unit
    , tilt = tilt
    , x = w / 2 + origin
    , y =
        h
            / 2
            - (if w < 600 then
                41

               else
                16
              )
    , left = a
    , right = b
    }


stage v state =
    let
        pair =
            state.study.pair

        size =
            layout v state

        angleA =
            (state.cycles * pi - (pi / 4 - 0.003)) / size.left

        angleB =
            if pair == Train.winding then
                let
                    ( dx, dy ) =
                        pair.offset
                in
                Train.mesh Train.barrel 0 - atan2 dy dx - (angleA - AutomaticSubsystem.reductionPhase) * size.left / size.right

            else
                Train.mesh { pair | offset = ( 1, 0 ) } angleA

        pose =
            E.object [ ( "angles", E.object [ ( "input", E.float angleA ), ( "output", E.float angleB ) ] ) ]

        frame =
            E.object
                [ ( "pose", pose )
                , ( "rotation", vec [ size.tilt, 0, 0 ] )
                , ( "position", vec [ (size.x - v.width / 2) / size.unit, (v.height / 2 - size.y) / size.unit, 0 ] )
                , ( "width", E.float (v.width / size.unit) )
                , ( "height", E.float (v.height / size.unit) )
                , ( "spacing", E.float 0 )
                , ( "hidden", E.list E.string [] )
                ]
    in
    [ A.property "world" state.world
    , A.property "frame" frame
    , on "pick" (D.field "detail" (D.map3 Start (D.field "id" D.int) (D.field "x" D.float) (D.field "y" D.float)))
    , on "pointermove" (D.map3 Move (D.field "pointerId" D.int) (D.field "clientX" D.float) (D.field "clientY" D.float))
    , on "pointerup" (D.map End (D.field "pointerId" D.int))
    , on "pointercancel" (D.map End (D.field "pointerId" D.int))
    , preventDefaultOn "wheel" (D.map (\dy -> ( Zoom (e ^ (-dy * 0.0015)), True )) (D.field "deltaY" D.float))
    ]


fraction state =
    state.cycles - toFloat (floor state.cycles)



-- In pitch coordinates the contact locus is a pair of rolling-circle arcs.


contact roller travel =
    let
        a =
            travel / roller
    in
    ( roller
        * (1 - cos a)
        * (if travel < 0 then
            -1

           else
            1
          )
    , roller * sin a
    )


overlay v state =
    let
        s =
            layout v state

        pair =
            state.study.pair

        d =
            Cycloid.dimensions pair.wheel pair.pinion

        mate =
            Cycloid.dimensions pair.pinion pair.wheel

        str =
            String.fromFloat

        toX x =
            str (s.x + x * s.unit)

        toY y =
            str (s.y - y * s.unit * cos s.tilt)

        locus t =
            contact d.roller t

        point t =
            let
                ( x, y ) =
                    locus t
            in
            toX x ++ "," ++ toY y

        path =
            String.join " " (List.map (\i -> point (-mate.roll + toFloat i / 60 * (d.roll + mate.roll))) (List.range 0 60))

        dot t =
            let
                ( x, y ) =
                    locus t
            in
            Svg.circle [ S.cx (toX x), S.cy (toY y), S.r "5", S.fill "#7affdb", S.stroke "#143a34", S.strokeWidth "2" ] []

        ringAt x r =
            Svg.ellipse
                [ S.cx (toX x)
                , S.cy (toY 0)
                , S.rx (str (s.unit * r))
                , S.ry (str (s.unit * r * cos s.tilt))
                , S.fill "none"
                , S.stroke "#f5f8ff"
                , S.strokeDasharray "6 5"
                , S.strokeWidth "1.25"
                , S.opacity "0.88"
                ]
                []

        contacts =
            List.map (\t -> (fraction state + t) * pi) [ -1, 0 ] |> List.filter (\t -> t >= -mate.roll && t <= d.roll) |> List.map dot
    in
    if not state.guides then
        text ""

    else
        div [ class "mesh-lines" ]
            [ Svg.svg [ S.class "trace", S.viewBox ("0 0 " ++ str v.width ++ " " ++ str v.height) ]
                ([ ringAt -s.left s.left
                 , ringAt s.right s.right
                 , Svg.circle [ S.cx (toX 0), S.cy (toY 0), S.r "3", S.fill "#fff" ] []
                 ]
                    ++ (if pair == Train.winding then
                            []

                        else
                            Svg.polyline [ S.points path, S.fill "none", S.stroke "#73ebc7", S.strokeWidth "2.2" ] [] :: contacts
                       )
                )
            , div [ class "mesh-legend" ]
                [ span [] [ text "Pitch circles" ]
                , span []
                    [ text
                        (if pair == Train.winding then
                            "Locking flank"

                         else
                            "Contact path"
                        )
                    ]
                ]
            ]


picker : Profile -> State -> Html Msg
picker p state =
    let
        item study =
            ( study.name, study.name ++ " · " ++ String.fromInt study.pair.wheel ++ ":" ++ String.fromInt study.pair.pinion )

        pick name =
            List.filter (\study -> study.name == name) (studies p) |> List.head |> Maybe.withDefault state.study |> Choose
    in
    Picker.view "Gear pair" pick state.study.name [ ( "", List.map item (studies p) ) ]


scrubber state =
    div [ class "scrubber" ]
        [ Html.input
            [ A.type_ "range"
            , A.min "0"
            , A.max "999"
            , A.step "1"
            , A.value (String.fromInt (floor (fraction state * 1000)))
            , A.attribute "aria-label" "Tooth phase"
            , onInput Scrub
            ]
            []
        , span [] [ text (String.fromInt (floor (fraction state * 100)) ++ "%") ]
        ]


panel p state =
    let
        study =
            state.study

        pair =
            study.pair

        n =
            String.fromInt

        fmt x =
            String.fromFloat (toFloat (round (x * 1000)) / 1000)

        d =
            Cycloid.dimensions pair.wheel pair.pinion

        mate =
            Cycloid.dimensions pair.pinion pair.wheel

        moduleMm =
            Train.moduleSize pair * p.diameter / 20

        row option =
            button
                [ class
                    ("pair"
                        ++ (if option == study then
                                " chosen"

                            else
                                ""
                           )
                    )
                , title (option.left ++ " → " ++ option.right)
                , onClick (Choose option)
                ]
                [ text option.name, span [] [ text (n option.pair.wheel ++ " : " ++ n option.pair.pinion) ] ]

        spec k str =
            div [ class "spec" ] [ span [] [ text k ], Html.strong [] [ text str ] ]
    in
    Html.aside [ class "pair-panel", A.attribute "aria-label" "Gear meshing" ]
        [ div [ class "list" ] (div [ class "caption" ] [ text "GEAR PAIRS", span [] [ text "TEETH" ] ] :: List.map row (studies p))
        , div [ class "details" ]
            [ div [ class "caption" ] [ text "MODEL GEOMETRY" ]
            , spec "Output / input" (fmt (toFloat pair.wheel / toFloat pair.pinion) ++ "×")
            , spec "Module" (fmt moduleMm ++ " mm")
            , spec "Axle spacing" (fmt (moduleMm * (d.pitch + mate.pitch)) ++ " mm")
            , if pair == Train.winding then
                spec "Profile" "Asymmetric"

              else
                spec "Root clearance" (fmt (moduleMm * 0.13 * 1000) ++ " µm")
            , if pair == Train.winding then
                spec "Pinion relief" "5%"

              else
                spec "Contact ratio" (fmt ((d.roll + mate.roll) / pi))
            , div [ class "mesh-note" ] [ text "Estimated profiles, not factory dimensions." ]
            ]
        ]
