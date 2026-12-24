module StemProfile exposing (cap, flutes, gasket, gasketWidth, gripDiameter, gripLength, gripStart, pilot, shaft, squareEnd, squareStart, tube)

import Geometry exposing (Path, polar, tau)



-- Radius and distance along the stem in mm. The external fittings are
-- estimated from the user's blue-tray photo, not caliber dimensions.
--
-- Axial stations registered on the groove in the 194 × 386 tray photo.
-- The pilot, flats and collar share their endpoints with the square drive.


station y =
    10.41 + (202.5 - y) / 20.6


squareStart =
    station 309


squareEnd =
    station 242


pilot : Path
pilot =
    [ ( 0, station 346 ), ( 0.101, station 346 ), ( 0.137, station 345 ), ( 0.144, station 343 ), ( 0.144, station 312 ), ( 0.161, station 310 ), ( 0.18, squareStart ), ( 0, squareStart ) ]


shaft : Path
shaft =
    let
        thread i =
            let
                start =
                    14.47 + 0.18 * toFloat i
            in
            [ ( 0.155, start ), ( 0.19, start + 0.067 ), ( 0.19, start + 0.094 ) ]
    in
    [ ( 0, squareEnd )
    , ( 0.27, squareEnd )
    , ( 0.341, station 240 )
    , ( 0.378, station 238 )
    , ( 0.378, station 218 )
    , ( 0.362, station 216 )
    , ( 0.31, station 214 )
    , ( 0.194, 9.961 )
    , ( 0.173, 10.002 )
    , ( 0.173, 10.79 )
    , ( 0.184, 10.835 )
    , ( 0.3, station 192 )
    , ( 0.386, station 190 )
    , ( 0.386, station 177 )
    , ( 0.347, station 175 )
    , ( 0.239, station 173 )
    , ( 0.233, station 133 )
    , ( 0.266, station 131 )
    , ( 0.322, station 129 )
    , ( 0.322, 14.35 )
    , ( 0.155, 14.35 )
    ]
        ++ List.concatMap thread (List.range 0 7)
        ++ [ ( 0.155, 15.9 ), ( 0.115, 15.98 ), ( 0, 15.98 ) ]


gripStart =
    17.68


gripDiameter =
    3.92


headRadius r =
    r * gripDiameter / 3.5


gripLength =
    1.02



-- The tapped bore ends before the seal land, leaving a solid web.


gasketWidth =
    0.36


land =
    16.84


tube : Path
tube =
    [ ( 0.2, 14.35 )
    , ( 0.36, 14.35 )
    , ( 0.45, 14.43 )
    , ( 0.48, 14.62 )
    , ( 0.54, 15.65 )
    , ( 0.69, 15.72 )
    , ( 0.69, land - 0.02 )
    , ( 0.49, land - 0.02 )
    , ( 0.49, land + gasketWidth + 0.02 )
    , ( 0.69, land + gasketWidth + 0.02 )
    , ( 0.69, 17.51 )
    , ( headRadius 1.43, 17.51 )
    , ( headRadius 1.58, gripStart )
    , ( 0, gripStart )
    , ( 0, 16.08 )
    , ( 0.2, 16.02 )
    ]


gasket : Path
gasket =
    [ ( 0.49, 0.24 )
    , ( 0.51, 0.09 )
    , ( 0.56, 0 )
    , ( 0.62, 0.04 )
    , ( 0.66, 0.15 )
    , ( 0.69, 0.34 )
    , ( 0.69, 0.66 )
    , ( 0.66, 0.85 )
    , ( 0.62, 0.96 )
    , ( 0.56, 1 )
    , ( 0.51, 0.91 )
    , ( 0.49, 0.76 )
    , ( 0.49, 0.24 )
    ]
        |> List.map (\( r, t ) -> ( r, land + t * gasketWidth ))


flutes : Path
flutes =
    let
        flute i =
            let
                a =
                    toFloat i * tau / 32
            in
            [ polar (headRadius 1.59) a, polar (headRadius 1.735) (a + 0.048), polar (gripDiameter / 2) (a + 0.098), polar (headRadius 1.735) (a + 0.148) ]
    in
    List.concatMap flute (List.range 0 31)


cap : Path
cap =
    let
        z =
            gripStart + gripLength
    in
    [ ( 0, z )
    , ( 1.58, z )
    , ( 1.53, z + 0.09 )
    , ( 1.41, z + 0.155 )
    , ( 1.19, z + 0.205 )
    , ( 0.78, z + 0.24 )
    , ( 0, z + 0.26 )
    ]
        |> List.map (Tuple.mapFirst headRadius)
