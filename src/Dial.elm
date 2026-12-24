module Dial exposing (face, faceFor, hands)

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
    if modBy 5 i == 0 then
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



-- The interlocking swirl is the Suwa Seikosha factory mark (Seiko 6100A).


suwa =
    let
        arm =
            [ ( -0.24, 0.24 ), ( 0.08, 0.28 ), ( 0.31, 0.12 ), ( 0.22, -0.08 ), ( 0.04, 0.12 ), ( -0.14, 0.12 ) ]
    in
    at 0 -5.161 1.408 [ insetPlate 0.005 0.001 ink arm [], insetPlate 0.005 0.001 ink (List.map (\( x, y ) -> ( -x, -y )) arm) [] ]


footerWith : String -> String -> List Node
footerWith textColor code =
    let
        half =
            toFloat (String.length code - 1) / 2

        glyph i ch =
            radial 9.486 (-pi / 2 + (toFloat i - half) * 0.0237) [ label 0 0 1.412 4.04 0.476 (pi / 2) textColor "500 82px Noto Sans Display Variable" (String.fromChar ch) ]
    in
    List.indexedMap glyph (String.toList code)


footer =
    footerWith "#e5e2dd" "JAPAN 6100 - 8000T"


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
    faceFor "seiko-6100a"


faceFor : String -> List Node
faceFor caliberId =
    let
        foot m =
            let
                ( x, y ) =
                    m.foot
            in
            disc (x / 1.37) (-y / 1.37) 1.16 (DialMount.radius / 1.37) 0.04 ( 0x00DFB054, 1 )

        dialPlate color cuts =
            plate 0 0 1.2 0.16 0.026 ( color, 6 ) (circle 9.79) cuts

        dateCut =
            shift 6.8 0 (rounded 2.25 1.85 0.14)

        dayDateCut =
            shift 6.3 0 (rounded 4.35 2.05 0.14)

        markers skipThree =
            List.filterMap
                (\i ->
                    if skipThree && i == 0 then
                        Nothing

                    else
                        Just (marker (toFloat i * tau / 60) i)
                )
                (List.range 0 59)

        topLabel y textColor font txt =
            label 0 y 1.425 5.4 0.92 0 textColor font txt
    in
    case caliberId of
        "seiko-8f56a" ->
            [ group "dial"
                0
                0
                -0.32
                pi
                0
                ([ dialPlate 0x001D283A [ circle 0.62, dateCut ]
                 , group "dial-brazes" 0 0 0 0 0 (List.map foot DialMount.locations)
                 , band 0 0 1.38 9.771 0.071 polished
                 , Wordmark.badge ( 0x00E4E1DC, 10 )
                 , topLabel 2.35 "#e2c478" "600 44px Noto Sans Display Variable" "PERPETUAL CALENDAR"
                 , topLabel -3.15 "#d9dee8" "600 46px Noto Sans Display Variable" "GMT · 196 kHz"
                 , topLabel -4.45 "#9aa6ba" "500 38px Noto Sans Display Variable" "8F56A · 4 JEWELS"
                 ]
                    ++ footerWith "#c9d2e0" "JAPAN 8F56 - 00A0T"
                    ++ markers True
                )
            ]

        "citizen-a710g" ->
            [ group "dial"
                0
                0
                -0.32
                pi
                0
                ([ dialPlate 0x00232C38 [ circle 0.62, dateCut ]
                 , group "dial-brazes" 0 0 0 0 0 (List.map foot DialMount.locations)
                 , band 0 0 1.38 9.771 0.071 polished
                 , topLabel 4.15 "#eceef2" "700 104px Jost Variable" "CITIZEN"
                 , topLabel 2.35 "#88c4d8" "500 54px Noto Sans Display Variable" "Eco-Drive"
                 , topLabel -3.35 "#d8dde6" "600 46px Noto Sans Display Variable" "CHRONOMASTER"
                 , topLabel -4.6 "#9aa6ba" "500 38px Noto Sans Display Variable" "CAL. A710 · 9 JEWELS"
                 ]
                    ++ footerWith "#c6ceda" "JAPAN A710 - T001"
                    ++ markers True
                )
            ]

        "seiko-6106a" ->
            [ group "dial"
                0
                0
                -0.32
                pi
                0
                ([ dialPlate 0x00C8C6C2 [ circle 0.62, dayDateCut ]
                 , group "dial-brazes" 0 0 0 0 0 (List.map foot DialMount.locations)
                 , band 0 0 1.38 9.771 0.071 polished
                 , Wordmark.badge ( 0x00DCD9D5, 10 )
                 , topLabel 2.35 "#262326" "600 54px Noto Sans Display Variable" "5 DELUXE"
                 , topLabel -3.35 "#262326" "600 46px Noto Sans Display Variable" "25 JEWELS · AUTOMATIC"
                 ]
                    ++ (suwa :: footerWith "#e5e2dd" "JAPAN 6106 - 8000T")
                    ++ markers True
                )
            ]

        _ ->
            [ group "dial"
                0
                0
                -0.32
                pi
                0
                ([ dialPlate 0x00C8C6C2 [ circle 0.62 ]
                 , group "dial-brazes" 0 0 0 0 0 (List.map foot DialMount.locations)
                 , band 0 0 1.38 9.771 0.071 polished
                 , Wordmark.badge ( 0x00DCD9D5, 10 )
                 , DialType.skyliner
                 , DialType.jewels
                 ]
                    ++ (suwa :: footer)
                    ++ repeat 60 marker
                )
            ]
