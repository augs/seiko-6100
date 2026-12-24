module Diashock exposing (channelRadius, channelRoof, flat, frame, halfWidth, lipBore, lipTop, rim, spring, springEdge, springHeight, springZ)

import Cad exposing (..)
import Geometry exposing (Path, Point, arc, polar, shift, tau)
import Layout



-- The 17jewels views show one entry scallop, not three cutouts. All
-- axial positions here are relative to the flat face of the endstone.


lipBore =
    0.938


lipTop =
    0.27


notchRadius =
    0.48


notch =
    polar lipBore (degrees 60)


springZ =
    0.145


springHeight =
    0.08


channelRoof =
    springZ + springHeight + 0.007


halfWidth =
    0.125


channelRadius =
    1.105



-- The entry scallop crosses the outside edge of the lip.


rim : Path
rim =
    let
        outer =
            1.24

        a =
            degrees 60

        ( x, y ) =
            notch

        opening r =
            acos ((r * r + lipBore ^ 2 - notchRadius ^ 2) / (2 * r * lipBore))

        gateAngle r =
            acos ((r * r - lipBore ^ 2 - notchRadius ^ 2) / (2 * lipBore * notchRadius))

        gate sign from to =
            shift x y (arc notchRadius (a + sign * gateAngle from) (a + sign * gateAngle to) 12)
                |> List.drop 1
                |> List.take 11
    in
    arc outer (a + opening outer) (a + tau - opening outer) 96
        ++ gate -1 outer lipBore
        ++ arc lipBore (a - opening lipBore) (a - tau + opening lipBore) 80
        ++ gate 1 lipBore outer


springEdge : Float -> Path
springEdge offset =
    let
        pt i =
            let
                u =
                    clamp 0 1 ((abs (toFloat (modBy 24 i) * 5 - 60) - 13) / 41)

                r =
                    0.925 - 0.375 * u * u * (3 - 2 * u)
            in
            polar (r + offset) (degrees (5 * toFloat i - 60))
    in
    List.map pt (List.range 0 71)



-- The dial-side lip has to fit between the staff and the swept
-- tooth circle. The pressed barrel below the guard keeps its full OD.


radial upper =
    if upper then
        1

    else
        0.94


flat upper =
    if upper then
        3.85

    else
        0.37


frame : Point -> Bool -> Solid
frame ( x, y ) upper =
    let
        z d =
            flat upper
                + (if upper then
                    d

                   else
                    -d
                  )

        r =
            radial upper

        bore =
            0.69

        seat =
            Revolve
                { x = x
                , y = y
                , z = 0
                , profile =
                    List.map (\( radius, h ) -> ( radius, z h ))
                        ([ ( bore, -0.16 ), ( 1.17, -0.16 ), ( 1.24, -0.11 ) ]
                            ++ (if upper then
                                    []

                                else
                                    [ ( 1.24, 0.142 ), ( 1.215, 0.16 ), ( 1.24 * r, 0.16 ) ]
                               )
                            ++ [ ( 1.24 * r, 0.235 )
                               , ( 1.205 * r, lipTop )
                               , ( (lipBore + 0.025) * r, lipTop )
                               , ( lipBore * r, 0.245 )
                               , ( lipBore * r, channelRoof )
                               , ( channelRadius * r, channelRoof )
                               , ( channelRadius * r, 0.119 )
                               , ( bore * r, 0.119 )
                               ]
                            ++ (if upper then
                                    []

                                else
                                    [ ( bore, 0.09 ) ]
                               )
                        )
                }

        ( nx, ny ) =
            polar (lipBore * r) (Layout.orientation + degrees 60)

        gate =
            let
                bottom =
                    channelRoof - 0.01

                top =
                    lipTop + 0.02
            in
            Cylinder { x = x + nx, y = y + ny, zMin = min (z bottom) (z top), radius = notchRadius * r, height = top - bottom, bore = 0 }
    in
    Paint 0x00CBC6B8 (Cut seat [ gate ])


spring : Point -> Bool -> Part
spring ( x, y ) upper =
    let
        side =
            if upper then
                "upper"

            else
                "lower"

        edge width =
            List.map (\( u, v ) -> ( u * radial upper, v * radial upper )) (springEdge width)

        base =
            flat upper
                + (if upper then
                    springZ

                   else
                    -springZ - springHeight
                  )
    in
    { id = side ++ "-diashock-spring"
    , name = side ++ " Diashock retaining spring"
    , reference = "014 217"
    , catalogueStep =
        if upper then
            29

        else
            0
    , material = HardenedSteel
    , solid = Transform { x = x, y = y, z = 0, rz = Layout.orientation, solid = Prism { outline = edge halfWidth, holes = [ edge -halfWidth ], zMin = base, height = springHeight } }
    , datums = [ Axis "keeper" ( x, y, base ) ( 0, 0, 1 ) ]
    , dimensions = [ ( "Thickness", Estimated springHeight "Captive under the retaining lip" ), ( "Radial strip width", Estimated (2 * halfWidth * radial upper) "Fitted to the three-lobed keeper in the macro" ), ( "Entry relief radius", Estimated (notchRadius * radial upper) "Single scallop visible in the upper and lower seats on 17jewels" ) ]
    , color = 0x00F9C568
    , pivotX = x
    , pivotY = y
    }
