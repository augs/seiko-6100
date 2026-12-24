module Click exposing (anchor, blade, bottom, halfWidth, landing, post, postRadius, socket, spanToPost, tail, tip, top)

import Geometry exposing (Path, Point, tau)
import Layout
import PlateSurvey
import Train


socket : Point
socket =
    let
        ( x, y, _ ) =
            PlateSurvey.clickSocket
    in
    Layout.back x y



-- The heel is trapped between the landing and the round post.


spanToPost =
    1.345


postRadius =
    0.585


station along across =
    let
        ( x, y ) =
            socket

        ( u, v ) =
            tip

        a =
            atan2 (v - y) (u - x)
    in
    ( x + (along * cos a - across * sin a) / 1.37
    , y + (along * sin a + across * cos a) / 1.37
    )


landing =
    station 1.1 0


anchor =
    station (1.1 + spanToPost) 0


post =
    station (1.1 + spanToPost) -(postRadius + halfWidth)


halfWidth =
    0.0625


bottom =
    2.11


top =
    2.23


tail =
    2.47


tip : Point
tip =
    let
        ( bx, by ) =
            Layout.barrel

        ( px, py ) =
            Layout.back 212 182

        start =
            Train.mesh Train.barrel 0

        pitch =
            tau / toFloat Train.winding.pinion

        tooth =
            round ((atan2 (py - by) (px - bx) - start) / pitch)

        a =
            start + (toFloat tooth + 0.68) * pitch
    in
    ( bx + 4.267 / 1.37 * cos a, by + 4.267 / 1.37 * sin a )


blade : Float -> Path
blade length =
    [ ( length, -0.04 )
    , ( length + 0.115, -halfWidth )
    , ( length + tail, -halfWidth )
    , ( length + tail, halfWidth )
    , ( length + 0.26, halfWidth )
    , ( length + 0.115, halfWidth + 0.005 )
    ]
