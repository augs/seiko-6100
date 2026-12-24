port module CaliberExport exposing (main)

import Caliber
import Json.Encode as E


port output : E.Value -> Cmd msg


encodeCaliber : Caliber.Spec -> E.Value
encodeCaliber spec =
    let
        targetPath =
            if String.startsWith "./" spec.bundleBase then
                "public/" ++ String.dropLeft 2 spec.bundleBase

            else
                "public/" ++ spec.bundleBase
    in
    E.object
        [ ( "id", E.string spec.id )
        , ( "target", E.string targetPath )
        , ( "assembly", spec.cadAssemblyJson )
        ]


main : Program () () ()
main =
    Platform.worker
        { init = \_ -> ( (), output (E.list encodeCaliber Caliber.all) )
        , update = \_ m -> ( m, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
