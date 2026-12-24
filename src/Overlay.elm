module Overlay exposing (Msg(..), State, controls, initial, panel, picker, stage, tip, update)

import AutomaticSubsystem
import Catalogue
import Crown
import Dynamics
import Geometry exposing (vec)
import Html exposing (Html, a, aside, button, div, input, node, p, span, text)
import Html.Attributes exposing (attribute, class, classList, href, property, target, type_, value)
import Html.Events exposing (onClick, onInput)
import Json.Encode as E
import Movement
import Picker
import Profile
import Ui exposing (pressed)
import Viewport
import Winding


type alias Pair =
    { id : String, title : String, detail : String, supplied : Bool }


assembled =
    Pair "rotor" "Assembled back" "Follow the curved window, bearing and rivets around the oscillating weight." False


pairs =
    [ assembled
    , Pair "click" "Rotor removed" "Compare the bridge screws, the two pawls and the fourth wheel crossing above the balance rim." False
    , Pair "plate" "Main plate" "Compare the stepped rim and bearing seats. The photo retains the stem and case hardware." False
    , Pair "pawl" "Magic Lever" "The loose arms are relaxed. Compare the metal eye, short hook and longer paddle." True
    , Pair "fork" "Pallet bridge" "Follow the lip around each counterbore and the narrow second ledge on the right." True
    , Pair "disk" "Day and date" "Compare the printing and unequal service holes with the calendar set to LUN 19." False
    ]


type Mode
    = Fade
    | Edges
    | Colour



-- Hold the mechanism at the photographed orientation. Use the same
-- movement pose and service steps as the watch and exploded views.


scene id =
    let
        visible step =
            case id of
                "plate" ->
                    step == 0

                "fork" ->
                    step == 33

                "pawl" ->
                    step == 41

                "disk" ->
                    step == 0 || step >= 3

                _ ->
                    step == 0 || (step > 12 && step /= 15 && (id /= "click" || step /= 25))

        angle =
            case id of
                "click" ->
                    -37

                "rotor" ->
                    15

                _ ->
                    0

        rotation =
            case id of
                "disk" ->
                    [ 0, pi, 0 ]

                "pawl" ->
                    [ pi, 0, AutomaticSubsystem.magicLever.photoAngle ]

                _ ->
                    [ 0, 0, degrees -30 ]

        initialCrown =
            Crown.initial

        crown =
            { initialCrown | epoch = 43200, localDate = 18, days = 1, cover = Crown.Discs }

        release =
            if id == "pawl" then
                vec AutomaticSubsystem.magicLever.release

            else
                E.null
    in
    E.object
        [ ( "id", E.string id )
        , ( "pose", Movement.pose Profile.reference Dynamics.initial (Winding.rotate (degrees angle) Winding.initial) crown )
        , ( "layout", E.object (0 :: Catalogue.numbers |> List.filter visible |> List.map (\n -> ( String.fromInt n, E.int 0 ))) )
        , ( "rotation", vec rotation )
        , ( "position", vec [ 0, 0, 0 ] )
        , ( "spacing", E.int 0 )
        , ( "releasePawls", release )
        , ( "hidden", E.list E.string [] )
        ]


type alias State =
    { pair : Pair, mode : Mode, opacity : Int, zoomed : Bool, frame : E.Value }


initial : State
initial =
    State assembled Fade 50 False (scene assembled.id)


type Msg
    = Choose Pair
    | Show Mode
    | Blend Int
    | Zoom


update : Msg -> State -> State
update msg state =
    case msg of
        Choose pair ->
            { state | pair = pair, zoomed = False, frame = scene pair.id }

        Show mode ->
            { state | mode = mode }

        Blend amount ->
            { state | opacity = clamp 0 100 amount }

        Zoom ->
            { state | zoomed = not state.zoomed }


panel : State -> Html Msg
panel state =
    let
        row i pair =
            div [ classList [ ( "row", True ), ( "active", pair == state.pair ) ] ]
                [ button [ class "part", onClick (Choose pair), pressed (pair == state.pair) ]
                    [ span [ class "pair-number" ] [ text ("0" ++ String.fromInt (i + 1)) ], text pair.title ]
                ]
    in
    aside [ class "overlay-panel", attribute "aria-label" "Photo overlays" ]
        [ div [ class "list" ] (div [ class "caption" ] [ text "PHOTOS · REFERENCE" ] :: List.indexedMap row pairs)
        , div [ class "overlay-note" ]
            [ div [ class "caption" ] [ text state.pair.title ]
            , p [] [ text state.pair.detail ]
            , p [] [ text "Alignment is approximate. Lighting and the positions of moving parts can differ." ]
            , if state.pair.supplied then
                text "Supplied photograph"

              else
                a [ href "https://17jewels.info/movements/s/seiko/seiko-7009a/", target "_blank", attribute "rel" "noopener" ] [ text "Photo · 17jewels ↗" ]
            ]
        ]


picker : State -> Html Msg
picker state =
    let
        pick id =
            List.filter (\pair -> pair.id == id) pairs |> List.head |> Maybe.withDefault state.pair |> Choose
    in
    Picker.view "Comparison" pick state.pair.id [ ( "", List.map (\pair -> ( pair.id, pair.title )) pairs ) ]


stage : State -> Html Msg
stage state =
    let
        modeName =
            case state.mode of
                Fade ->
                    "fade"

                Edges ->
                    "edges"

                Colour ->
                    "colour"
    in
    node "photo-overlay"
        [ property "world" Viewport.world
        , property "comparison" state.frame
        , attribute "mode" modeName
        , attribute "blend" (String.fromInt state.opacity)
        , classList [ ( "enlarged", state.zoomed ) ]
        , attribute "role" "img"
        , attribute "aria-label" (state.pair.title ++ ". " ++ state.pair.detail)
        ]
        []


controls : State -> Html Msg
controls state =
    let
        toggle mode label =
            button [ onClick (Show mode), pressed (mode == state.mode), classList [ ( "chosen", mode == state.mode ) ] ] [ text label ]
    in
    div [ class "card overlay-controls" ]
        [ div [ class "control-row" ]
            [ div [ class "segmented" ] [ toggle Fade "Fade", toggle Edges "Edges", toggle Colour "Red / cyan" ]
            , button [ class "readout", onClick Zoom, pressed state.zoomed, attribute "title" "Zoom and drag to pan" ]
                [ text
                    (if state.zoomed then
                        "Fit"

                     else
                        "2×"
                    )
                ]
            ]
        , if state.mode == Fade then
            div [ class "control-row" ]
                [ button [ class "end", onClick (Blend 0) ] [ text "Photo" ]
                , input [ type_ "range", attribute "aria-label" "Simulator opacity", value (String.fromInt state.opacity), onInput (String.toInt >> Maybe.withDefault 50 >> Blend) ] []
                , button [ class "end", onClick (Blend 100) ] [ text "Simulator" ]
                , button [ class "readout", attribute "title" "Reset to 50%", onClick (Blend 50) ] [ text (String.fromInt state.opacity ++ "%") ]
                ]

          else
            div [ class "control-row overlay-legend" ] [ span [] [ text "Red · photo" ], span [] [ text "Cyan · simulator" ] ]
        ]


tip : State -> ( String, String )
tip state =
    if state.zoomed then
        ( "Drag to pan", "Fit to zoom out" )

    else if state.mode == Fade then
        ( "Slide to compare", "2× to zoom in" )

    else
        ( "Red and cyan mark differences", "2× to zoom in" )
