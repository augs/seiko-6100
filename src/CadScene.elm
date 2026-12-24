module CadScene exposing (assembly, barrel, bench, escapement, layers, motion, nominal)

import AutomaticSubsystem
import Cad exposing (CrownState(..))
import CadDrive
import Catalogue
import Crown
import DatePrint
import Dial
import DialType
import EscapementSubsystem
import Geometry exposing (Node, group, repeat, vec)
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
-- Hands and printing are presentation layers.


step n =
    E.object [ ( "cadStep", E.int n ) ]


layers : List ( Int, Float, List Node )
layers =
    let
        print name z labels =
            group "" 0 0 0 pi 0 [ group name 0 0 z 0 0 labels ]

        contents n =
            case n of
                1 ->
                    Dial.hands

                2 ->
                    step 2 :: Dial.face

                5 ->
                    [ step 5, print "day" 0.02 (DatePrint.dayMarks ++ List.indexedMap DialType.weekday Crown.labels) ]

                12 ->
                    [ step 12, print "date" -0.018 (repeat 31 DatePrint.number) ]

                _ ->
                    [ step n ]
    in
    List.map2 (\n z -> ( n, z, contents n ))
        (0 :: Catalogue.numbers)
        [ -3
        , -5.52
        , -5.14
        , -4.795
        , -4.66
        , -4.53
        , -4.38
        , -4.24
        , -4.23
        , -4.165
        , -4.082
        , -3.97
        , -3.89
        , -3.77
        , -3.71
        , -3.626
        , -3.637
        , -3.624
        , -3.5
        , -3.406
        , -3.451
        , -3.82
        , -3.314
        , -3.42
        , -3.29
        , 3.25
        , 3.02
        , 2.58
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
        , 1.854
        , 2.04
        , 2.25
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
        , -3
        , -3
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


motion : Lever.Sample -> Winding.State -> Crown.State -> E.Value
motion sample input state =
    let
        train =
            Train.atRelease 21600 sample.release

        zero =
            Train.atRelease 21600 0

        first =
            Winding.eccentric input - Winding.eccentric Winding.initial

        second =
            Winding.second input

        ratchet =
            Train.mesh Train.winding second - Train.mesh Train.winding 0

        drive =
            CadDrive.crown train.elapsed state

        running =
            [ CadDrive.turn "barrel-complete" train.drum
            , CadDrive.turn "arbor" ratchet
            , CadDrive.turn "ratchet-wheel" ratchet
            , CadDrive.turn "ratchet-screw" ratchet
            , CadDrive.turn "center-wheel" (train.center - zero.center)
            , CadDrive.turn "third-wheel" (train.third - zero.third)
            , CadDrive.turn "fourth-wheel" (train.fourth - zero.fourth)
            , CadDrive.turn "oscillating-weight" input.angle
            , CadDrive.turn "bearing-cage" (AutomaticSubsystem.cageTravel input.angle)
            , CadDrive.turn "bearing-balls" (AutomaticSubsystem.cageTravel input.angle)
            , CadDrive.turn "first-reduction" first
            , CadDrive.magicLever first
            , CadDrive.turn "second-reduction" second
            ]
    in
    Cad.encodeDrivePose { drive | motions = leverMotions sample ++ running ++ drive.motions }
