module CadScene exposing (assembly, barrel, bench, escapement, layers, motion, motionFor, nominal, quartzMotion)

import Cad
import CadDrive
import Catalogue
import Crown
import Dial
import EscapementSubsystem
import Geometry exposing (Node, vec)
import Json.Encode as E
import Lever
import Train
import Winding


nominal : Cad.Assembly
nominal =
    EscapementSubsystem.assembly Cad.nominalPerturbation


assembly : E.Value
assembly =
    Cad.encodeAssembly nominal



-- A node requests every tessellated solid belonging to this service step.
-- Hands and dial artwork are presentation layers.


step n =
    E.object [ ( "cadStep", E.int n ) ]


layers : List ( Int, Float, List Node )
layers =
    let
        contents n =
            case n of
                1 ->
                    Dial.hands

                2 ->
                    step 2 :: Dial.face

                _ ->
                    [ step n ]
    in
    List.map2 (\n z -> ( n, z, contents n ))
        (0 :: Catalogue.numbers)
        [ -3.0
        , -5.52
        , -5.14
        , -4.795
        , -3.71
        , -3.42
        , -3.29
        , 2.77
        , 2.389
        , 1.34
        , 0.729
        , 0.541
        , 0.098
        , -0.31
        , 2.19
        , 1.72
        , 1.522
        , 1.082
        , 1.38
        , -2.475
        , -0.932
        , -2.022
        , -1.266
        , -0.612
        , -1.53
        , -1.644
        , -2.025
        , -3.75
        , -3.64
        , -3.24
        , -3.44
        , -3.0
        , -3.0
        ]


barrel : E.Value
barrel =
    E.list identity [ E.object [ ( "id", E.string "barrel" ), ( "key", E.string "44" ), ( "offset", E.float 0 ), ( "children", E.list identity [ step 44 ] ) ] ]


pivot id =
    nominal.parts |> List.filter (\p -> p.id == id) |> List.head |> Maybe.map (\p -> ( p.pivotX, p.pivotY )) |> Maybe.withDefault ( 0, 0 )


bench : E.Value -> E.Value
bench programs =
    let
        ( x, y ) =
            pivot "balance-complete"

        ( ex, ey ) =
            pivot "escape-wheel"

        ( bx, by ) =
            Lever.balance

        ( tx, ty ) =
            Lever.escape

        mm =
            sqrt (((ex - x) ^ 2 + (ey - y) ^ 2) / ((tx - bx) ^ 2 + (ty - by) ^ 2))

        angle =
            Lever.axis - atan2 (ey - y) (ex - x)

        center =
            vec [ bx - (x * cos angle - y * sin angle) / mm, by - (x * sin angle + y * cos angle) / mm, -0.8 / mm ]

        layer id =
            E.object [ ( "id", E.string id ), ( "offset", E.float 0 ), ( "children", E.list identity [ E.object [ ( "cadStep", E.string id ) ] ] ) ]
    in
    E.object [ ( "cad", assembly ), ( "programs", programs ), ( "bench", E.object [ ( "origin", center ), ( "mmPerUnit", E.float mm ), ( "angle", E.float angle ) ] ), ( "layers", E.list layer [ "rim", "spring", "roller", "fork", "escape" ] ) ]


leverMotions sample =
    let
        lock =
            Lever.sample Lever.amplitude 0
    in
    [ CadDrive.turn "escape-wheel" (sample.escape - lock.escape)
    , CadDrive.turn "balance-complete" (sample.balance - lock.balance)
    , CadDrive.turn "pallet-fork" (sample.fork - lock.fork)
    ]


escapement sample =
    Cad.encodeDrivePose (Cad.DrivePose "escapement" (leverMotions sample))



-- The nominal solids already contain their assembly phases. Apply only
-- angular travel since the CAD entry-lock position, about each CAD pivot.


motionFor : Bool -> Lever.Sample -> Winding.State -> Crown.State -> E.Value
motionFor hasAuto sample input state =
    let
        train =
            Train.atRelease 21600 sample.release

        zero =
            Train.atRelease 21600 0

        ratchet =
            Winding.ratchet input

        crownWheel =
            -ratchet / Winding.crownToRatchetRatio

        drive =
            CadDrive.crown train.elapsed state

        windingMotions =
            if hasAuto then
                [ CadDrive.turn "oscillating-weight" (ratchet * 2.2)
                , CadDrive.turn "transmission-wheel" (-ratchet * 0.85)
                ]

            else
                [ CadDrive.turn "crown-wheel" crownWheel ]

        running =
            [ CadDrive.turn "barrel-complete" train.drum
            , CadDrive.turn "arbor" ratchet
            , CadDrive.turn "ratchet-wheel" ratchet
            , CadDrive.turn "ratchet-screw" ratchet
            , CadDrive.turn "center-wheel" (train.center - zero.center)
            , CadDrive.turn "third-wheel" (train.third - zero.third)
            , CadDrive.turn "fourth-wheel" (train.fourth - zero.fourth)
            ]
                ++ windingMotions
    in
    Cad.encodeDrivePose { drive | motions = leverMotions sample ++ running ++ drive.motions }


motion : Lever.Sample -> Winding.State -> Crown.State -> E.Value
motion =
    motionFor False


quartzMotion : Float -> Float -> E.Value
quartzMotion clock pulses =
    let
        tauVal =
            2 * pi
    in
    Cad.encodeDrivePose
        { id = "quartz-step"
        , motions =
            [ CadDrive.turn "a710-rotor" (pi * pulses)
            , CadDrive.turn "a710-fifth" (-tauVal * pulses / 10)
            , CadDrive.turn "a710-fourth" (tauVal * pulses / 60)
            , CadDrive.turn "a710-third" (-tauVal * pulses / 450)
            , CadDrive.turn "a710-cannon-pinion" (-tauVal * clock / 3600)
            , CadDrive.turn "a710-hour-wheel" (-tauVal * clock / 43200)
            , CadDrive.turn "s8f56-rotor" (pi * pulses)
            , CadDrive.turn "s8f56-fifth" (-tauVal * pulses / 10)
            , CadDrive.turn "s8f56-fourth" (tauVal * pulses / 60)
            , CadDrive.turn "s8f56-third" (-tauVal * pulses / 450)
            , CadDrive.turn "s8f56-center" (-tauVal * clock / 3600)
            , CadDrive.turn "s8f56-hour-wheel" (-tauVal * clock / 43200)
            , CadDrive.turn "s8f56-24h-clutch" (-tauVal * clock / 86400)
            ]
        }
