module PlateDeck exposing (balanceFoot, bridgeSeat, clickSeat, east, eastHeight, forkFloor, forkPocket, lip, north, outerShelf, perimeter, rimRadius, shoulder, stemLand, trainPocket)

{-| Land boundaries in the 800 px 17jewels Grundplatine frame. The oblique
train photograph and the 06:50 teardown distinguish the steps from shadows.
-}

import Geometry exposing (Path, arc, curve, polar, segment)
import Layout


bridgeSeat : Float
bridgeSeat =
    2.26



-- The two breaks below the train are at y ≈ 735 and 775, not at the blank edge (794).


rim radius a b =
    arc (radius / 39) (Layout.orientation + degrees a) (Layout.orientation + degrees b) (ceiling (abs (b - a) / 1.5))



-- Use the blank's own vertices on every ledge that reaches the rim.


rimRadius =
    9.971


perimeter a b =
    arc rimRadius (Layout.orientation + degrees a) (Layout.orientation + degrees b) (ceiling (abs (b - a)))


clickSeat : Path
clickSeat =
    perimeter 30 96 ++ rim 327 96 30


outerShelf : Path
outerShelf =
    rim 370 189 307 ++ rim 312 307 189



-- In the bare plate photo the outer land continues over the stem bore
-- from the upper shoulder to the fixing beside the stem.


stemLand : Path
stemLand =
    (segment ( 48, 285 ) ( 37, 325 ) ( 36, 366 ) ( 36, 398 )
        ++ segment ( 36, 398 ) ( 36, 418 ) ( 33, 437 ) ( 33, 457 )
        ++ segment ( 33, 457 ) ( 33, 474 ) ( 46, 480 ) ( 57, 480 )
        ++ [ ( 57, 480 ), ( 83, 480 ) ]
        |> List.map (\( x, y ) -> Layout.back x y)
    )
        ++ rim 312 189 161



-- The inner wall follows the centre cock, not the outside of the gears.


shoulder : Path
shoulder =
    (segment ( 94, 282 ) ( 128, 278 ) ( 145, 254 ) ( 147, 231 )
        ++ segment ( 147, 231 ) ( 158, 231 ) ( 157, 243 ) ( 162, 261 )
        ++ segment ( 162, 261 ) ( 172, 301 ) ( 184, 316 ) ( 220, 356 )
        ++ [ ( 220, 356 ), ( 220, 377 ), ( 239, 378 ), ( 239, 447 ) ]
        ++ segment ( 159, 449 ) ( 137, 491 ) ( 169, 586 ) ( 219, 610 )
        ++ segment ( 219, 610 ) ( 241, 623 ) ( 314, 648 ) ( 365, 664 )
        ++ segment ( 365, 664 ) ( 431, 684 ) ( 484, 644 ) ( 496, 581 )
        ++ segment ( 496, 581 ) ( 504, 562 ) ( 525, 561 ) ( 545, 572 )
        ++ segment ( 545, 572 ) ( 566, 583 ) ( 588, 586 ) ( 610, 585 )
        ++ segment ( 610, 585 ) ( 620, 585 ) ( 624, 591 ) ( 626, 604 )
        ++ segment ( 626, 604 ) ( 631, 624 ) ( 643, 625 ) ( 636, 633 )
        |> List.map (\( x, y ) -> Layout.back x y)
    )
        ++ rim 330 316 158



-- The fork and escape wheel share the broad sweep under the centre well.


forkFloor : Float
forkFloor =
    0.74


forkPocket : Path
forkPocket =
    segment ( 486, 387 ) ( 526, 391 ) ( 540, 395 ) ( 565, 405 )
        ++ segment ( 565, 405 ) ( 574, 400 ) ( 583, 396 ) ( 598, 395 )
        ++ segment ( 598, 395 ) ( 618, 395 ) ( 626, 428 ) ( 616, 444 )
        ++ segment ( 616, 444 ) ( 607, 452 ) ( 599, 456 ) ( 589, 458 )
        ++ segment ( 589, 458 ) ( 583, 477 ) ( 574, 499 ) ( 561, 523 )
        ++ [ ( 561, 523 ), ( 537, 512 ), ( 340, 510 ), ( 322, 480 ), ( 348, 430 ) ]
        |> List.map (\( x, y ) -> Layout.back x y)



-- The barrel recess meets the straight step above the balance.


north : Path
north =
    [ ( 479, 86.8 ), ( 501, 80 ), ( 606, 116 ), ( 635, 158 ), ( 696, 237 ), ( 691, 248 ) ]
        ++ curve ( 517, 248 ) ( 522, 184 ) ( 505, 126 ) ( 479, 86.8 )
        |> List.map (\( x, y ) -> Layout.back x y)


lip : Path
lip =
    [ ( 594, 138 ), ( 648, 144 ) ]
        ++ segment ( 659, 160 ) ( 664, 150 ) ( 668, 149 ) ( 673, 154 )
        ++ segment ( 673, 154 ) ( 691, 171 ) ( 716, 225 ) ( 720, 248 )
        ++ [ ( 720, 248 ), ( 565, 248 ), ( 565, 141 ) ]
        |> List.map (\( x, y ) -> Layout.back x y)



-- A single flat ledge clears the rim at the top of the balance well.


eastHeight : Float
eastHeight =
    1.54


east : Path
east =
    let
        trace =
            List.map (\( x, y ) -> Layout.back x y)

        join a =
            polar rimRadius (Layout.orientation + degrees a)
    in
    trace [ ( 517, 248 ), ( 535, 107 ) ]
        ++ segment (Layout.back 575 80) (Layout.back 585 79) (Layout.back 592 69) (join 59)
        ++ perimeter 59 30
        ++ List.drop 1 (segment (join 30) (Layout.back 758 250) (Layout.back 766 316) (Layout.back 770 366))
        ++ trace
            ([ ( 770, 366 ), ( 725, 366 ) ]
                ++ segment ( 720, 361 ) ( 657, 282 ) ( 569, 296 ) ( 520, 346 )
                ++ [ ( 520, 346 ), ( 514, 345 ), ( 490, 318 ) ]
            )



-- The loose cock carries its own foot between the seat and the regulator.


balanceFoot : Path
balanceFoot =
    segment ( 389, 703 ) ( 461, 667 ) ( 531, 605 ) ( 604, 590 )
        ++ segment ( 604, 590 ) ( 641, 585 ) ( 636, 626 ) ( 613, 641 )
        ++ segment ( 613, 641 ) ( 539, 700 ) ( 455, 726 ) ( 402, 726 )
        ++ curve ( 402, 726 ) ( 380, 726 ) ( 376, 711 ) ( 389, 703 )
        |> List.map (\( x, y ) -> Layout.back x y)


trainPocket : Path
trainPocket =
    segment ( 256, 423 ) ( 264, 455 ) ( 272, 478 ) ( 281, 506 )
        ++ segment ( 281, 506 ) ( 288, 526 ) ( 307, 536 ) ( 332, 530 )
        ++ [ ( 332, 530 ), ( 392, 520 ), ( 385, 402 ), ( 262, 382 ) ]
        |> List.map (\( x, y ) -> Layout.back x y)
