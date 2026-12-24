module PlateSurvey exposing (centerWindow, clickSocket, edge, ports, rearHoles, stemWindow)

import Geometry exposing (Path, arc, segment)
import Layout
import PlateDeck


{-| Train-side 800 px Grundplatine view. The photograph locates the centers
and outlines; the depths of blind recesses cannot be read from this view.
-}
barrelPort =
    ( 209, 177, 48 )


clickSocket =
    ( 542, 57.3, 9 )


ports =
    [ barrelPort
    , ( 690, 506, 49 )
    , ( 697, 202, 24 )
    , ( 170, 682, 25 )
    , clickSocket
    ]



-- Pixel radii locate the hole and the outer rim. Heights refer to the
-- local machined surface, not a common drill start.


rearHoles =
    [ ( ( 277, 222 ), ( 7, 13 ), 0.822 )
    , ( ( 435, 214 ), ( 8, 14 ), 0.94 )
    , ( ( 239, 255 ), ( 6, 9 ), 0.94 )
    , ( ( 244, 300 ), ( 8, 17 ), 0.94 )
    , ( ( 531, 291 ), ( 9, 17 ), PlateDeck.eastHeight )
    , ( ( 528, 531 ), ( 8, 15 ), PlateDeck.forkFloor )
    , ( ( 734, 349 ), ( 8, 13 ), PlateDeck.eastHeight )
    , ( ( 261, 578 ), ( 9, 17 ), 1 )
    , ( ( 140, 579 ), ( 10, 25 ), 2.26 )
    , ( ( 65, 477 ), ( 9, 15 ), 1.25 )
    ]


trace : Path -> Path
trace =
    List.map (\( x, y ) -> Layout.back x y)


centerWindow =
    trace
        (segment ( 410, 316 ) ( 428, 297 ) ( 446, 284 ) ( 460, 298 )
            ++ [ ( 514, 366 ) ]
            ++ segment ( 515, 367 ) ( 529, 390 ) ( 485, 430 ) ( 463, 406 )
            ++ segment ( 463, 406 ) ( 411, 348 ) ( 394, 333 ) ( 410, 316 )
        )


stemWindow =
    trace
        [ ( 124, 397 )
        , ( 135, 382 )
        , ( 138, 364 )
        , ( 144, 360 )
        , ( 222, 360 )
        , ( 222, 378 )
        , ( 250, 378 )
        , ( 260, 385 )
        , ( 260, 435 )
        , ( 246, 449 )
        , ( 141, 449 )
        , ( 137, 441 )
        , ( 137, 431 )
        , ( 124, 419 )
        ]


edge =
    let
        rim a b =
            arc PlateDeck.rimRadius (degrees a + Layout.orientation) (degrees b + Layout.orientation) (ceiling ((b - a) / 1.5))
    in
    PlateDeck.perimeter 2 148
        ++ trace
            ([ ( 72, 239 ), ( 56, 277 ), ( 28, 293 ) ]
                ++ segment ( 28, 293 ) ( 9, 309 ) ( 36, 341 ) ( 36, 382 )
                ++ [ ( 36, 382 ) ]
                ++ segment ( 36, 425 ) ( 36, 453 ) ( 20, 457 ) ( 16, 474 )
                ++ segment ( 16, 474 ) ( 15, 479 ) ( 19, 491 ) ( 20.74, 499.1 )
            )
        ++ rim 194 348
        ++ trace [ ( 780, 426 ), ( 768, 416 ), ( 768, 393 ), ( 778, 390 ) ]
