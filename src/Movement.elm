module Movement exposing (pose, scene, springPack)

import CadScene
import Catalogue
import Crown
import Dynamics
import Geometry exposing (Node, tau)
import Json.Encode as E
import Mainspring
import Profile exposing (Profile)
import Train
import Winding


springProfile reserve =
    let
        p =
            Mainspring.pack Mainspring.seiko7009 reserve
    in
    E.object
        [ ( "turns", E.float p.turns )
        , ( "radii", E.list (\i -> E.float (Mainspring.packRadius p (toFloat i * p.turns / 384))) (List.range 0 384) )
        ]


seatedPack =
    springProfile (Dynamics.initial.reserve / Dynamics.capacity)


springPack reserve =
    E.object
        [ ( "reference", seatedPack )
        , ( "current", springProfile reserve )
        , ( "phase", E.float (Train.mesh Train.barrel 0 - 0.38) )
        ]


pigment n =
    if List.member n [ 1, 6, 8, 10, 18, 20, 26, 28, 30, 32, 35, 37, 47, 50 ] then
        0x00797D84

    else if List.member n [ 31, 5, 9, 17, 51 ] then
        0x00C788CE

    else if List.member n [ 46, 24, 13, 41, 52 ] then
        0x0056C1B4

    else if List.member n [ 34, 40, 23, 16, 53 ] then
        0x00529EE3

    else if List.member n [ 44, 42, 15, 21 ] then
        0x00DC6058

    else if List.member n [ 49, 36, 14, 56, 27 ] then
        0x00E6BB4F

    else if List.member n [ 45, 43, 7, 22 ] then
        0x0097BD54

    else
        0x00CACACB


scene : Node
scene =
    let
        layer ( n, z, children ) =
            E.object
                [ ( "id", E.string (Catalogue.get n).part )
                , ( "key", E.string (String.fromInt n) )
                , ( "color", E.int (pigment n) )
                , ( "offset", E.float ((z + 1.06) * 3.5) )
                , ( "children", E.list identity children )
                ]
    in
    E.list layer CadScene.layers


pose : Profile -> Dynamics.State -> Winding.State -> Crown.State -> Node
pose p physics input crown =
    let
        regulator =
            Dynamics.sample physics

        gears =
            Train.atRelease p.rate regulator.release

        display =
            Crown.readout gears.elapsed crown

        clock =
            display.clock

        -- Non-hacking: sweep seconds sits on the fourth wheel, decoupled from cannon-pinion time setting.
        trainClock =
            clock - crown.time

        angles =
            [ ( "hours", -clock * tau / 43200 )
            , ( "minutes", -clock * tau / 3600 )
            , ( "seconds", -trainClock * tau / 60 )
            , ( "day", display.dayWheel * tau / 14 )
            , ( "date", -display.dateWheel * tau / 31 )
            ]
    in
    E.object
        [ ( "cad", CadScene.motion regulator input crown )
        , ( "angles", E.object (List.map (Tuple.mapSecond E.float) angles) )
        , ( "springPack", springPack (physics.reserve / Dynamics.capacity) )
        , ( "visibility", E.object [ ( "dial", E.bool (crown.cover == Crown.Dial) ), ( "pointers", E.bool (crown.cover == Crown.Dial) ), ( "day", E.bool (crown.cover /= Crown.Works && crown.cover /= Crown.Driver) ) ] )
        ]
