port module ViewExport exposing (main)

import Bench
import CadDrive
import CadScene
import CalendarIndex
import Crown
import DateJumper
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



-- Exercise the same coupled rotor and eccentric motions as the watch.


windSample i =
    let
        rotor =
            Winding.rotate (toFloat i * pi / 180) Winding.initial
    in
    CadScene.motion (Lever.sample Lever.amplitude 0) rotor Crown.initial


fitting =
    let
        ( view, _ ) =
            Viewport.update 0 Viewport.FitRotor False "rotor" Viewport.initial
    in
    CadScene.motion (Lever.sample Lever.amplitude 0) view.rotor view.crown


calendarSample minute =
    let
        elapsed =
            toFloat minute * 60

        state =
            Crown.initial

        pose =
            CadDrive.crown elapsed state

        face =
            Crown.readout elapsed state

        angle id =
            pose.motions |> List.filter (\m -> m.id == id) |> List.head |> Maybe.map .radians |> Maybe.withDefault (0 / 0)
    in
    E.list E.float [ elapsed, angle "date-driving-wheel", angle "date-dial", angle "day-disk-star", face.dateWheel, face.dayWheel, angle "date-jumper", angle "date-finger", angle "date-pin", angle "date-carrier" ]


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
                        , ( "fitting", fitting )
                        , ( "winding", E.list windSample (List.range -360 360) )
                        , ( "cam", E.list camSample (List.range -60 200) )
                        , ( "calendar", E.list calendarSample (List.range 720 2160) )
                        , ( "pusher", E.list (\i -> E.float (CalendarIndex.pushDay (toFloat i / 720))) (List.range 0 720) )
                        , ( "jumper", E.list (\i -> E.float (DateJumper.lift (toFloat i / 720))) (List.range 0 720) )
                        , ( "inspection", Inspection.initial.assemblyJson )
                        ]
                    )
                )
        , update = \_ m -> ( m, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
