module Shock exposing (cap, housing, jewel, keeper, staff)

import Diashock
import Geometry exposing (..)
import Json.Encode as E



-- Meridian in radius / height. The lower lip, cylindrical pivot hole and oil
-- sink are continuous surfaces, not painted rings on a cylinder.


turned name mat points =
    E.object (material mat ++ [ ( "name", E.string name ), ( "profile", pathData points ) ])


bearing name r hole =
    let
        section =
            curve ( hole, 0.031 ) ( hole, 0.071 ) ( hole * 1.06, 0.073 ) ( hole * 1.16, 0.081 )
                ++ curve ( hole * 1.18, 0.082 ) ( r * 0.51, 0.088 ) ( r * 0.643, 0.134 ) ( r * 0.698, 0.161 )
                ++ curve ( r * 0.715, 0.163 ) ( r * 0.96, 0.163 ) ( r, 0.154 ) ( r, 0.119 )
                ++ curve ( r, 0.017 ) ( r, -0.004 ) ( r * 0.926, -0.014 ) ( r * 0.86, -0.014 )
                ++ [ ( hole + 0.009, -0.014 ), ( hole, -0.005 ), ( hole, 0.031 ) ]
    in
    turned name ( 0x00FF88AD, 11 ) section


jewel =
    bearing "hole-jewel" 0.513 0.078


housing =
    [ group "shock-frame"
        0
        0
        0
        0
        0
        [ turned "keeper-channel"
            ( 0x00CBCAD0, 1 )
            [ ( 0.702, -0.234 ), ( 0.826, -0.226 ), ( 0.876, -0.193 ), ( 0.876, 0.011 ), ( 1.12, 0.046 ), ( 1.24, 0.078 ), ( 1.24, Diashock.channelRoof ), ( Diashock.channelRadius, Diashock.channelRoof ), ( Diashock.channelRadius, 0.119 ), ( 0.702, 0.119 ), ( 0.702, -0.234 ) ]
        , at 0 0 Diashock.channelRoof [ insetPlate (Diashock.lipTop - Diashock.channelRoof) 0.008 ( 0x00D8D0BA, 1 ) Diashock.rim [] ]
        ]
    , turned "jewel-setting" ( 0x00BA8846, 1 ) [ ( 0.39, -0.142 ), ( 0.615, -0.142 ), ( 0.701, -0.064 ), ( 0.688, 0.008 ), ( 0.595, 0.061 ), ( 0.533, 0.061 ), ( 0.516, -0.101 ), ( 0.39, -0.102 ), ( 0.39, -0.142 ) ]
    , at 0 0 -0.088 [ jewel ]
    ]


cap =
    turned "cap-jewel"
        ( 0x00F888B9, 11 )
        [ ( 0, 0.081 ), ( 0.617, 0.081 ), ( 0.664, 0.096 ), ( 0.68, 0.108 ), ( 0.506, 0.121 ), ( 0, 0.13 ) ]


keeper =
    group "shock-spring"
        0
        0
        Diashock.springZ
        0
        0
        [ insetPlate Diashock.springHeight 0.006 ( 0x00F9C568, 1 ) (Diashock.springEdge Diashock.halfWidth) [ Diashock.springEdge -Diashock.halfWidth ] ]


staff =
    turned "staff" ( 0x00CBCAC7, 7 ) [ ( 0, -1.18 ), ( 0.192, -1.18 ), ( 0.207, -0.59 ), ( 0.215, -0.478 ), ( 0.121, -0.403 ), ( 0.085, -0.35 ), ( 0.067, -0.206 ), ( 0.067, 0.051 ), ( 0.054, 0.071 ), ( 0, 0.075 ) ]
