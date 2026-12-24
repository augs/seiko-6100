port module ViewExport exposing (main)

import Bench
import CadScene
import Crown
import Inspection
import Json.Encode as E
import KeylessSubsystem
import Lever
import Movement
import Viewport
import Winding


port output : E.Value -> Cmd msg


camSample i =
    let
        angle =
            degrees (toFloat i / 10)

        ( swing, clutch ) =
            KeylessSubsystem.camMotion angle
    in
    E.list E.float [ angle, swing, clutch ]


windSample i =
    let
        wound =
            Winding.wind (toFloat i * pi / 180) Winding.initial
    in
    CadScene.motion (Lever.sample Lever.amplitude 0) wound Crown.initial


main : Program () () ()
main =
    Platform.worker
        { init =
            \_ ->
                ( ()
                , output
                    (E.object
                        [ ( "watch", Viewport.world )
                        , ( "bench", Bench.world )
                        , ( "barrel", CadScene.barrel )
                        , ( "packs", E.list Movement.springPack [ 0, 0.25, 0.5, 0.75, 1 ] )
                        , ( "winding", E.list windSample (List.range -360 360) )
                        , ( "cam", E.list camSample (List.range -60 200) )
                        , ( "inspection", Inspection.initial.assemblyJson )
                        ]
                    )
                )
        , update = \_ m -> ( m, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
