port module CadExport exposing (main)

import Cad
import EscapementSubsystem
import Json.Encode as E


port output : E.Value -> Cmd msg


main : Program () () ()
main =
    Platform.worker
        { init = \_ -> ( (), output (Cad.encodeAssembly (EscapementSubsystem.assembly Cad.nominalPerturbation)) )
        , update = \_ m -> ( m, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
