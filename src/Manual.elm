module Manual exposing (Msg(..), State, follow, initial, isOpen, pinned, update, view)

import Catalogue
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (on, onClick, onInput, preventDefaultOn)
import Html.Keyed
import Json.Decode as D
import Json.Encode as E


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


guideNav stepNumber =
    let
        choice entry =
            option [ selected (stepNumber == entry.number), value (String.fromInt entry.number) ] [ text (String.fromInt entry.number ++ " · " ++ entry.name) ]

        item =
            Catalogue.get stepNumber
    in
    div [ class "guide-nav" ]
        [ button [ class "gold", title "Previous part", disabled (stepNumber <= 1), onClick (Inspect (Catalogue.previous stepNumber)) ] [ text "‹" ]
        , select [ class "part-select", attribute "aria-label" "Manual part", onInput (String.toInt >> Maybe.withDefault 1 >> Inspect) ] (option [ disabled True, selected (stepNumber == 0) ] [ text "Browse service steps" ] :: List.map choice Catalogue.entries)
        , button [ class "gold", title "Next part", disabled (stepNumber >= 56), onClick (Inspect (Catalogue.next stepNumber)) ] [ text "›" ]
        , if stepNumber > 0 then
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


view : Int -> State -> Html Msg
view selectedStep state =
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
            modal "Reconstruction notes · Seiko 6100A"
                [ para "Seiko’s Basic Calibre 61A 21J (Catalog No. 61-00-1, Skyliner 6100-8000) is a 12-ligne (27.0 mm × 3.55 mm) manual-wind, time-only, 21-jewel caliber beating at 21,600 vibrations per hour (3 Hz) with sweep center seconds, Diashock on the balance, and Diafix cap jewels on the third and escape wheels."
                , para "The balance model integrates spring motion, friction and impulse work. Turning the crown in the In position manually winds the barrel via the 34T captive crown wheel and 52T ratchet wheel; pulling the crown to click 1 sets the hands while the non-hacking sweep seconds continues running."
                , para "In Escapement → Dynamics, drag and release the brass rim, cut impulse, or adjust friction. In Back, select Mainspring barrel to inspect the spring pack or wind the crown. The speaker plays synthesized escapement impacts."
                , para "Derived from Arkham’s MIT-licensed Seiko 7009A Movement Studio. Includes the verified Seiko 6100A going train (84:12 / 80:10 / 60:8 / 96:8), fixed-end 0401525 mainspring in Ø 9.5 mm barrel, clean manual-wind 111 614 bridge with captive 34T crown wheel and 52T ratchet, four Diafix cap-jewel settings, authentic SEIKO 6100A bridge engravings, and an interactive Service reassembly & lubrication checklist."
                ]

        Failure problem ->
            modal "Parts catalogue"
                [ pre [] [ text problem ] ]

        Preview _ _ ->
            let
                entryRow entry =
                    button
                        [ classList [ ( "pair", True ), ( "chosen", entry.number == selectedStep ) ]
                        , onClick (Inspect entry.number)
                        ]
                        [ span [] [ text (String.fromInt entry.number ++ " · " ++ entry.name) ]
                        , span [] [ text entry.code ]
                        ]
            in
            section [ class "manual-pane" ]
                [ div [ class "manual-head" ]
                    [ span [] [ text "Seiko 61A 21J · Parts Catalogue (61-00-1)" ]
                    , button [ class "tool", onClick Close, title "Close catalogue", attribute "aria-label" "Close catalogue" ] [ text "×" ]
                    ]
                , div [ class "sheet" ]
                    [ div [ class "list", style "padding" "16px", style "overflow-y" "auto", style "width" "100%" ]
                        (List.map entryRow Catalogue.entries)
                    ]
                , guideNav selectedStep
                ]
