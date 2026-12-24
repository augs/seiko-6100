module Dial exposing (face, hands)

import DialMount
import DialType
import Geometry exposing (..)
import HandFit
import Wordmark


polished =
    ( 0x00E1DBCF, 7 )


shadow =
    ( 0x00423F40, 7 )


light =
    ( 0x00FFF7DE, 7 )


lume =
    ( 0x00E2D7AB, 9 )


ink =
    ( 0x00221E21, 9 )


rounded width height radius =
    let
        corner x y first =
            shift x y (arc radius first (first + pi / 2) 12)

        a =
            width / 2 - radius

        b =
            height / 2 - radius
    in
    corner a b 0 ++ corner -a b (pi / 2) ++ corner -a -b pi ++ corner a -b (3 * pi / 2)



-- The dial aperture is a punched opening with a stepped, rounded surround.


window width height radius =
    shift 5.81 0 (rounded width height radius)


bezel =
    [ bar 6.11 0 1.079 0.48 1.91 0.008 ( 0x00F4EBDD, 9 ) 0
    , plate 0 0 1.403 0.061 0.014 shadow (window 5.81 2.25 0.55) [ window 5.32 1.88 0.403 ]
    , plate 0 0 1.428 0.089 0.036 polished (window 5.57 2.054 0.47) [ window 5.16 1.66 0.306 ]
    , plate 0 0 1.341 0.095 0.012 ( 0x00635644, 0 ) (window 5.36 1.98 0.37) [ window 5.095 1.59 0.28 ]
    ]


index y =
    at 0
        y
        0
        [ bar 0 0 1.414 2.49 0.381 0.105 shadow 0
        , at 0 0 1.51 [ insetPlate 0.094 0.049 ( 0x00A4A2A1, 7 ) (rounded 2.466 0.354 0.046) [] ]
        , bar 0 0 1.656 2.338 0.224 0.012 ( 0x00EADAB0, 9 ) 0
        , bar 1.26 0 1.46 0.302 0.359 0.117 lume 0
        ]


marker a i =
    if i == 0 then
        radial 9.06 a [ disc 0 0 1.421 0.221 0.062 lume, disc 0 0 1.498 0.151 0.014 ( 0x00EFE6C6, 9 ) ]

    else if modBy 5 i == 0 then
        radial 7.737
            a
            (if i == 15 then
                [ index 0.218, index -0.218, bar 0 0 1.54 2.412 0.059 0.044 polished 0 ]

             else
                [ index 0 ]
            )

    else
        radial 9.155 a [ bar 0 0 1.399 0.295 0.048 0.006 ( 0x00F2EEE4, 9 ) 0 ]



-- Separate faces give the two polished flanks opposite reflections as the hands rotate.


facet x width start finish tilt metal =
    group "" x ((start + finish) / 2) 0.106 tilt 0 [ insetPlate 0.015 0.003 metal (rounded width (finish - start) 0.012) [] ]


baton name reach width tail start stop z =
    let
        mid =
            (reach - tail) / 2

        strip =
            width * 0.596

        center =
            (start + stop) / 2

        opening =
            shift 0 center (rounded strip (stop - start) 0.045)

        shape =
            shift 0 mid (rounded width (reach + tail) 0.134)

        edge side =
            facet (side * width * 0.401)
                (0.271 * width)
                (-tail + 0.082)
                (reach - 0.096)
                (side * 0.42)
                (if side < 0 then
                    shadow

                 else
                    light
                )
    in
    group name
        0
        0
        z
        0
        0
        [ insetPlate 0.091 0.037 ( 0x0074716B, 7 ) shape [ opening ]
        , edge -1
        , edge 1
        , facet 0 (width * 0.324) (-tail + 0.043) (start - 0.016) -0.146 ( 0x00FFFCEB, 9 )
        , facet 0 (width * 0.517) (stop + 0.026) (reach - 0.051) 0.21 light
        , at 0 center 0.018 [ insetPlate 0.056 0.012 lume (rounded (strip + 0.007) (stop - start + 0.004) 0.044) [] ]
        , disc 0 0 -0.007 (width * 0.704) 0.097 polished
        , let
            seat =
                if name == "hours" then
                    HandFit.hour

                else
                    HandFit.minute
          in
          ring 0 0 (-0.007 - seat.collar) (seat.radius / 1.37 + 0.055) seat.collar polished (seat.radius / 1.37)
        , ring 0 0 0.094 (width * 0.635) 0.024 shadow (width * 0.53)
        ]


seconds =
    group "seconds"
        0
        0
        HandFit.seconds.elevation
        0
        0
        [ insetPlate 0.049 0.012 polished [ ( -0.041, -2.68 ), ( -0.068, 0 ), ( -0.025, 9.135 ), ( 0.025, 9.135 ), ( 0.068, 0 ), ( 0.041, -2.68 ) ] []
        , facet -0.011 0.031 -2.65 9.122 -0.23 light
        , disc 0 0 -0.066 0.342 0.126 polished
        , ring 0 0 (-0.066 - HandFit.seconds.collar) 0.125 HandFit.seconds.collar polished (HandFit.seconds.radius / 1.37)
        , disc 0 0 0.074 0.278 0.05 shadow
        , disc 0 0 0.147 0.104 0.041 polished
        ]



-- The two staggered triangles are the Daini Seikosha factory mark.


daini =
    let
        upper =
            [ ( -0.427, 0.013 ), ( 0.021, 0.236 ), ( -0.018, 0.102 ), ( 0.081, -0.019 ) ]
    in
    at 0 -5.161 1.408 [ insetPlate 0.005 0.001 ink upper [], insetPlate 0.005 0.001 ink (List.map (\( x, y ) -> ( -x, -y )) upper) [] ]


footer =
    let
        code =
            "JAPAN 7009 - 809LR"

        glyph i ch =
            radial 9.486 (-pi / 2 + (toFloat i - 8.5) * 0.0237) [ label 0 0 1.412 4.04 0.476 (pi / 2) "#e5e2dd" "500 82px Noto Sans Display Variable" (String.fromChar ch) ]
    in
    List.indexedMap glyph (String.toList code)


hands =
    [ group "pointers"
        0
        0
        -0.32
        pi
        0
        [ baton "hours" 5.25 0.826 1.74 2.616 4.61 HandFit.hour.elevation
        , baton "minutes" 8.836 0.658 1.627 3.32 8.175 HandFit.minute.elevation
        , seconds
        ]
    ]


face : List Node
face =
    let
        -- Central dial hole (Ø 1.70 mm) clearing concentric hour/minute/seconds hand pipes + 3 o'clock day-date aperture
        cut =
            [ circle 0.62, window 5.46 1.948 0.441 ]

        foot m =
            let
                ( x, y ) =
                    m.foot
            in
            disc (x / 1.37) (-y / 1.37) 1.16 (DialMount.radius / 1.37) 0.04 ( 0x00DFB054, 1 )
    in
    [ group "dial"
        0
        0
        -0.32
        pi
        0
        ([ plate 0 0 1.2 0.16 0.026 ( 0x00C8C6C2, 6 ) (circle 9.79) cut
         , group "dial-brazes" 0 0 0 0 0 (List.map foot DialMount.locations)
         , band 0 0 1.38 9.771 0.071 polished
         , Wordmark.badge ( 0x00DCD9D5, 10 )
         , DialType.automatic
         , DialType.jewels
         ]
            ++ bezel
            ++ (daini :: footer)
            ++ repeat 60 marker
        )
    ]
