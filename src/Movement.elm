module Movement exposing (pose, poseFor, scene, sceneFor, springPack)

import CadScene
import Caliber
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
            Mainspring.pack Mainspring.seiko6100 reserve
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


sceneFor : Caliber.Spec -> Node
sceneFor spec =
    let
        layer ( n, z, children ) =
            E.object
                [ ( "id", E.string (Caliber.catalogueGet spec n).part )
                , ( "key", E.string (String.fromInt n) )
                , ( "color", E.int (spec.pigment n) )
                , ( "offset", E.float ((z + 1.06) * 3.5) )
                , ( "children", E.list identity children )
                ]
    in
    E.list layer spec.cadLayers


scene : Node
scene =
    sceneFor Caliber.seiko6100A


poseFor : Caliber.Spec -> Dynamics.State -> Winding.State -> Crown.State -> Node
poseFor spec physics input crown =
    let
        p =
            spec.profile

        regulator =
            Dynamics.sample physics

        gears =
            Train.atRelease p.rate regulator.release

        display =
            Crown.readout gears.elapsed crown

        clock =
            display.clock
    in
    case spec.drive of
        Caliber.Quartz q ->
            let
                interval =
                    max 0.1 q.stepIntervalSec

                rawSteps =
                    clock / interval

                whole =
                    toFloat (floor rawSteps)

                frac =
                    rawSteps - whole

                -- Crisp 45 ms Lavet stepping pulse transition once per interval
                snap =
                    clamp 0 1 (frac / 0.045)

                easedSnap =
                    snap * snap * (3 - 2 * snap)

                pulses =
                    whole + easedSnap

                steppedSec =
                    pulses * interval

                angles =
                    [ ( "hours", -clock * tau / 43200 )
                    , ( "minutes", -clock * tau / 3600 )
                    , ( "seconds", -steppedSec * tau / 60 )
                    ]
            in
            E.object
                [ ( "cad", CadScene.quartzMotion clock pulses )
                , ( "angles", E.object (List.map (Tuple.mapSecond E.float) angles) )
                , ( "springPack", E.null )
                , ( "visibility", E.object [ ( "dial", E.bool (crown.cover == Crown.Dial) ), ( "pointers", E.bool (crown.cover == Crown.Dial) ) ] )
                ]

        Caliber.Mechanical _ ->
            let
                -- Non-hacking: sweep seconds sits on the fourth wheel, decoupled from cannon-pinion time setting.
                trainClock =
                    clock - crown.time

                angles =
                    [ ( "hours", -clock * tau / 43200 )
                    , ( "minutes", -clock * tau / 3600 )
                    , ( "seconds", -trainClock * tau / 60 )
                    ]
            in
            E.object
                [ ( "cad", CadScene.motionFor spec.capabilities.hasAutoWinding regulator input crown )
                , ( "angles", E.object (List.map (Tuple.mapSecond E.float) angles) )
                , ( "springPack", springPack (physics.reserve / Dynamics.capacity) )
                , ( "visibility", E.object [ ( "dial", E.bool (crown.cover == Crown.Dial) ), ( "pointers", E.bool (crown.cover == Crown.Dial) ) ] )
                ]


pose : Profile -> Dynamics.State -> Winding.State -> Crown.State -> Node
pose p physics input crown =
    let
        base =
            Caliber.seiko6100A
    in
    poseFor { base | profile = p } physics input crown
