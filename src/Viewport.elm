module Viewport exposing (Msg(..), State, XY, advance, animated, initial, render, reset, resetFor, side, update, view, viewFor, world, worldFor)

import CadScene
import Caliber
import Crown
import Dict exposing (Dict)
import Dynamics
import Exploded
import Geometry
import Html exposing (Html, node)
import Html.Attributes exposing (property)
import Html.Events exposing (on, preventDefaultOn)
import Json.Decode as D
import Json.Encode as E
import Layout
import Movement
import Profile exposing (Profile)
import Shaders
import Train
import Winding


type alias XY =
    { x : Float, y : Float }


type alias Contact =
    { id : Int, pos : XY }


type alias Hit =
    { contact : Contact, layer : String, names : List String, shift : Bool, button : Int, left : Float, top : Float }


type Action
    = Pan
    | Orbit
    | SetTime


type alias Drag =
    { start : XY
    , layer : String
    , action : Action
    , origin : XY
    , axis : XY
    }


type alias State =
    { width : Float
    , height : Float
    , x : Float
    , y : Float
    , zoom : Float
    , pan : XY
    , spread : Float
    , winding : Winding.State
    , crown : Crown.State
    , points : Dict Int XY
    , drag : Maybe Drag
    , spot : XY
    , lightTarget : XY
    , exhibit : Exploded.State
    , aim : Maybe XY
    }


type Msg
    = Resize Float Float
    | Down Hit
    | Move Contact
    | Up Contact
    | Cancel Int
    | Zoom Float
    | Flip
    | Home
    | CrownAction Crown.Action
    | WindTurns Float
    | Light Float Float


worldFor : Caliber.Spec -> E.Value
worldFor spec =
    E.object
        [ ( "worldKey", E.string (spec.id ++ ":full") )
        , ( "bundle", E.string spec.bundleBase )
        , ( "cad", spec.cadAssemblyJson )
        , ( "layers", Movement.sceneFor spec )
        , ( "programs", Shaders.programs )
        ]


world : E.Value
world =
    worldFor Caliber.default


initial : State
initial =
    State
        1000
        800
        0
        pi
        1
        (XY 0 0)
        0
        Winding.initial
        Crown.initial
        Dict.empty
        Nothing
        (XY 0 0)
        (XY 0 0)
        Exploded.initial
        Nothing


side dial v =
    let
        goal =
            Maybe.withDefault (XY v.x v.y) v.aim
    in
    if (cos goal.x * cos goal.y < 0) == dial then
        v

    else
        { v
            | aim =
                Just
                    (XY goal.x
                        (goal.y
                            + (if dial then
                                pi

                               else
                                -pi
                              )
                        )
                    )
        }


resetFor : Caliber.Spec -> Bool -> State -> State
resetFor spec exploded v =
    { v
        | aim =
            Just
                (if exploded then
                    let
                        ( x, y, _ ) =
                            Exploded.orientationForSpec spec v.exhibit
                    in
                    XY x y

                 else
                    XY 0 0
                )
        , zoom = 1
        , pan = XY 0 0
    }


reset : Bool -> State -> State
reset =
    resetFor Caliber.default


target exploded v =
    if exploded then
        v.exhibit.amount

    else
        0


animated exploded v =
    v.spot /= v.lightTarget || v.spread /= target exploded v || v.aim /= Nothing || Crown.moving v.crown


advance dt exploded v =
    let
        end =
            target exploded v

        ease start goal =
            let
                remaining =
                    (start - goal) * e ^ (-9 * dt)
            in
            if abs remaining < 0.001 then
                goal

            else
                goal + remaining

        nearest start goal =
            start - Geometry.tau * toFloat (round ((start - goal) / Geometry.tau))

        next =
            { v
                | spread = ease v.spread end
                , spot = XY (ease v.spot.x v.lightTarget.x) (ease v.spot.y v.lightTarget.y)
                , crown = Crown.advance dt v.crown
            }
    in
    case v.aim of
        Nothing ->
            next

        Just goal ->
            let
                x =
                    ease (nearest v.x goal.x) goal.x

                y =
                    ease (nearest v.y goal.y) goal.y
            in
            { next
                | x = x
                , y = y
                , aim =
                    if x == goal.x && y == goal.y then
                        Nothing

                    else
                        Just goal
            }


scale v =
    let
        guard =
            if v.width < 600 then
                54

            else
                135

        h =
            min (v.height * 0.45)
                (if v.width < 600 then
                    134

                 else
                    202
                )
    in
    max 100 (min (v.width - guard) (v.height - h)) / (21.25 + v.spread * 14) * v.zoom


center v =
    XY (v.width / 2 + v.pan.x + 10 * cos v.y) (v.height / 2 - v.pan.y - 14)


project v layer ( x, y, z ) =
    let
        origin =
            center v

        unit =
            scale v

        depth =
            z + (layer + 0.86) * 3.26 * v.spread

        rotatedY =
            y * cos v.x - depth * sin v.x

        rotatedZ =
            y * sin v.x + depth * cos v.x
    in
    XY (origin.x + unit * (x * cos v.y + rotatedZ * sin v.y)) (origin.y - unit * (rotatedY - 0.32))


distance a b =
    sqrt ((a.x - b.x) ^ 2 + (a.y - b.y) ^ 2)


separation points =
    case Dict.values points of
        a :: b :: _ ->
            max 1 (distance a b)

        _ ->
            1


magnify k v =
    { v | zoom = clamp 0.42 5 (v.zoom * k) }


applyCrown : Float -> Crown.Action -> State -> State
applyCrown elapsed action v =
    let
        nextCrown =
            Crown.update elapsed action v.crown

        deltaTurns =
            nextCrown.windTurns - v.crown.windTurns
    in
    { v
        | crown = nextCrown
        , winding =
            if deltaTurns > 0 then
                Winding.wind (deltaTurns * Geometry.tau) v.winding

            else
                v.winding
    }


update : Float -> Msg -> Bool -> String -> State -> ( State, Maybe String )
update elapsed msg exploded _ v =
    let
        done state =
            ( state, Nothing )

        move d prev pos =
            let
                dx =
                    pos.x - prev.x

                dy =
                    pos.y - prev.y
            in
            case d.action of
                Orbit ->
                    { v
                        | aim = Nothing
                        , x = v.x + dy * 0.008
                        , y = v.y + dx * 0.008
                    }

                Pan ->
                    { v | pan = XY (v.pan.x + dx) (v.pan.y - dy) }

                SetTime ->
                    let
                        totalX =
                            pos.x - d.start.x

                        totalY =
                            pos.y - d.start.y

                        totalAlong =
                            totalX * d.axis.x + totalY * d.axis.y

                        totalAcross =
                            -totalX * d.axis.y + totalY * d.axis.x
                    in
                    applyCrown elapsed (Crown.Drag totalAlong totalAcross) v
    in
    case msg of
        Resize w h ->
            done { v | width = max 1 w, height = max 1 h }

        Flip ->
            let
                goal =
                    Maybe.withDefault (XY v.x v.y) v.aim
            in
            done { v | aim = Just (XY goal.x (goal.y + pi)) }

        Home ->
            if not exploded && cos v.x * cos v.y < 0 then
                done { v | aim = Just (XY 0 pi), zoom = 1, pan = XY 0 0 }

            else
                done (reset exploded v)

        Zoom k ->
            done (magnify k v)

        Light x y ->
            done { v | lightTarget = XY (clamp -1 1 (2 * x / v.width - 1)) (clamp -1 1 (1 - 2 * y / v.height)) }

        WindTurns turns ->
            done
                { v
                    | crown = Crown.update elapsed (Crown.WindCrown turns) v.crown
                    , winding = Winding.wind (turns * Geometry.tau) v.winding
                }

        CrownAction action ->
            done (applyCrown elapsed action v)

        Down hit ->
            let
                action =
                    if hit.shift || hit.button == 2 then
                        Pan

                    else if not exploded && List.member "crown" hit.names then
                        SetTime

                    else
                        Orbit

                c =
                    project v 3.25 ( 0, 0, 2.95 )

                stemAxisZ =
                    -1.04 + 8 * Train.moduleSize Train.cannon

                p0 =
                    project v 0 ( 0, 0, stemAxisZ )

                direction =
                    Layout.stemDirection

                p1 =
                    project v 0 ( 10 * cos direction, 10 * sin direction, stemAxisZ )

                ax =
                    p1.x - p0.x

                ay =
                    p1.y - p0.y

                aLen =
                    max 1 (sqrt (ax * ax + ay * ay))

                stemAxis =
                    XY (ax / aLen) (ay / aLen)

                drag =
                    Drag hit.contact.pos hit.layer action (XY (hit.left + c.x) (hit.top + c.y)) stemAxis
            in
            done
                { v
                    | crown = Crown.update elapsed (Crown.Release False) v.crown
                    , points = Dict.insert hit.contact.id hit.contact.pos v.points
                    , drag =
                        if Dict.isEmpty v.points then
                            Just drag

                        else
                            Nothing
                }

        Move contact ->
            case Dict.get contact.id v.points of
                Nothing ->
                    done v

                Just prev ->
                    let
                        points =
                            Dict.insert contact.id contact.pos v.points

                        next =
                            case v.drag of
                                Just drag ->
                                    move drag prev contact.pos

                                Nothing ->
                                    magnify (separation points / separation v.points) v
                    in
                    done { next | points = points }

        Up contact ->
            let
                pick =
                    case v.drag of
                        Just d ->
                            if d.action /= Pan && distance d.start contact.pos < 4 then
                                Just
                                    (if d.layer == "" then
                                        "all"

                                     else
                                        d.layer
                                    )

                            else
                                Nothing

                        Nothing ->
                            Nothing

                released =
                    { v | drag = Nothing, points = Dict.remove contact.id v.points }
            in
            case v.drag of
                Just d ->
                    if d.action == SetTime then
                        let
                            moved =
                                case Dict.get contact.id v.points of
                                    Just prev ->
                                        if prev /= contact.pos then
                                            move d prev contact.pos

                                        else
                                            released

                                    Nothing ->
                                        released
                        in
                        done (applyCrown elapsed (Crown.Release (pick /= Nothing)) { moved | drag = Nothing, points = released.points })

                    else
                        ( released, pick )

                Nothing ->
                    ( released, pick )

        Cancel id ->
            done { v | drag = Nothing, points = Dict.remove id v.points, crown = Crown.update elapsed (Crown.Release False) v.crown }


contactDecoder id x y =
    D.map2 Contact (D.field id D.int) (D.map2 XY (D.field x D.float) (D.field y D.float))


cadBarrelWorldFor : Caliber.Spec -> E.Value
cadBarrelWorldFor spec =
    E.object
        [ ( "worldKey", E.string (spec.id ++ ":barrel") )
        , ( "bundle", E.string spec.bundleBase )
        , ( "cad", spec.cadAssemblyJson )
        , ( "barrelOnly", E.bool True )
        , ( "layers", CadScene.barrel )
        , ( "programs", Shaders.programs )
        ]


viewFor : Caliber.Spec -> Dynamics.State -> String -> List String -> Bool -> Bool -> State -> Html Msg
viewFor spec physics selected hidden cutaway exploded v =
    let
        bare =
            selected == "stem" && v.crown.cover == Crown.Bare

        unit =
            if cutaway then
                scale { v | spread = 0 } * 2.26

            else
                scale v

        c =
            center v

        position =
            Geometry.vec [ (c.x - v.width / 2) / unit, (v.height / 2 - c.y) / unit - 0.32, 0 ]

        frame =
            if exploded then
                let
                    crown =
                        v.crown
                in
                E.object (( "pose", Movement.poseFor spec physics v.winding { crown | cover = Crown.Dial } ) :: ( "numbered", E.bool (v.exhibit.mode == Exploded.Stack) ) :: Exploded.frameForWithHidden spec hidden v v.exhibit)

            else
                E.object
                    [ ( "pose"
                      , Movement.poseFor spec
                            physics
                            v.winding
                            (if List.member selected [ "all", "pointers", "dial", "stem" ] then
                                v.crown

                             else
                                Crown.update 0 (Crown.Reveal Crown.Dial) v.crown
                            )
                      )
                    , ( "rotation", Geometry.vec [ v.x, v.y, 0 ] )
                    , ( "position", position )
                    , ( "width", E.float (v.width / unit) )
                    , ( "height", E.float (v.height / unit) )
                    , ( "spacing", E.float v.spread )
                    , ( "crownFlash", E.float (v.crown.snap ^ 2) )
                    , ( "spot", Geometry.vec [ v.spot.x, v.spot.y ] )
                    , ( "selected", E.string selected )
                    , ( "discOpacity", E.float 1 )
                    , ( "hidden"
                      , E.list E.string
                            (if bare then
                                List.map String.fromInt [ 1, 2, 3 ] ++ hidden

                             else
                                hidden
                            )
                      )
                    , ( "tint"
                      , E.float
                            (if cutaway || bare then
                                0

                             else
                                0.31
                            )
                      )
                    ]
    in
    render
        (if exploded && Exploded.special v.exhibit.mode then
            Exploded.shockScene

         else if cutaway then
            cadBarrelWorldFor spec

         else
            worldFor spec
        )
        frame


view : Profile -> Dynamics.State -> String -> List String -> Bool -> Bool -> State -> Html Msg
view p physics selected hidden cutaway exploded v =
    let
        base =
            Caliber.default
    in
    viewFor { base | profile = p } physics selected hidden cutaway exploded v


render scene frame =
    let
        pointer =
            contactDecoder "pointerId" "clientX" "clientY"

        hit =
            D.map7 Hit (contactDecoder "id" "x" "y") (D.field "layer" D.string) (D.field "names" (D.list D.string)) (D.field "shift" D.bool) (D.field "button" D.int) (D.field "left" D.float) (D.field "top" D.float)
    in
    node "watch-stage"
        [ property "world" scene
        , property "frame" frame
        , on "viewport" (D.field "detail" (D.map2 Resize (D.field "width" D.float) (D.field "height" D.float)))
        , on "mousemove" (D.map2 Light (D.field "offsetX" D.float) (D.field "offsetY" D.float))
        , on "pick" (D.field "detail" (D.map Down hit))
        , on "pointermove" (D.map Move pointer)
        , on "pointerup" (D.map Up pointer)
        , on "pointercancel" (D.map Cancel (D.field "pointerId" D.int))
        , preventDefaultOn "contextmenu" (D.succeed ( Zoom 1, True ))
        , preventDefaultOn "wheel" (D.map (\dy -> ( Zoom (e ^ (-dy * 0.0015)), True )) (D.field "deltaY" D.float))
        ]
        []
