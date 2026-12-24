module Catalogue exposing (Entry, entries, get, markers, next, numbers, page, previous)

import Html exposing (Html, button, text)
import Html.Attributes exposing (class, style, title)
import Html.Events exposing (onClick)



-- Seiko 6100A / Basic Calibre 61A 21J (Catalog No. 61-00-1) parts list.
-- Step indices preserve the existing CAD layer keys for the retained manual-wind
-- time-only assemblies while removing automatic winding and day/date calendar parts.


type alias Entry =
    { number : Int, x : Int, y : Int, part : String, code : String, name : String }


page : Int -> Int
page n =
    if n >= 28 && n <= 49 then
        3

    else
        2


entries : List Entry
entries =
    [ Entry 1 830 503 "pointers" "" "Hour, minute and second hands"
    , Entry 2 830 581 "dial" "" "Dial (Skyliner 6100-8000)"
    , Entry 3 830 613 "dial" "884 520" "Holding ring for dial"
    , Entry 14 121 942 "stem" "271 612" "Hour wheel"
    , Entry 23 120 1453 "stem" "261 615" "Minute wheel"
    , Entry 24 120 1403 "stem" "225 612" "Cannon pinion"
    , Entry 28 184 878 "balance" "022 271" "Balance cock screw"
    , Entry 29 184 1004 "balance" "171 524" "Balance cock"
    , Entry 30 184 1050 "balance" "022 150" "Stud screw"
    , Entry 31 184 1103 "balance" "310 611" "Balance complete with stud"
    , Entry 32 182 1188 "bridges" "022 468" "Pallet cock screws (2)"
    , Entry 33 182 1259 "bridges" "161 805" "Pallet cock"
    , Entry 34 187 1335 "escape" "301 611" "Jewelled pallet fork and staff"
    , Entry 35 833 610 "barrel" "022 380" "Ratchet wheel screw"
    , Entry 36 833 666 "barrel" "285 613" "Ratchet wheel"
    , Entry 37 833 852 "bridges" "022 271" "Bridge screws (3)"
    , Entry 38 831 770 "bridges" "111 614" "Barrel and train-wheel bridges"
    , Entry 39 833 720 "barrel" "111 614" "Captive crown wheel (34T)"
    , Entry 42 833 1196 "barrel" "382 612" "Click and click spring"
    , Entry 43 833 918 "train" "241 613" "Sweep second (fourth) wheel and pinion"
    , Entry 44 833 1130 "barrel" "205 617" "Complete barrel with arbor and mainspring"
    , Entry 45 833 966 "train" "231 617" "Third wheel and pinion"
    , Entry 46 833 1070 "escape" "251 613" "Escape wheel and pinion"
    , Entry 47 184 770 "bridges" "022 351" "Center wheel bridge screw"
    , Entry 48 833 1016 "bridges" "122 612" "Center wheel bridge"
    , Entry 49 833 1258 "train" "224 613" "Center wheel with cannon pinion"
    , Entry 50 834 928 "stem" "022 662" "Setting lever spring screw"
    , Entry 51 834 973 "stem" "388 612" "Setting lever spring"
    , Entry 52 836 1070 "stem" "384 611" "Yoke (clutch lever)"
    , Entry 53 836 1021 "stem" "383 612" "Setting lever with axle"
    , Entry 55 840 1286 "stem" "354 615" "Winding stem"
    , Entry 56 836 1133 "stem" "282 615" "Clutch wheel"
    ]


numbers : List Int
numbers =
    List.map .number entries


next : Int -> Int
next n =
    List.filter ((<) n) numbers |> List.head |> Maybe.withDefault n


previous : Int -> Int
previous n =
    List.filter ((>) n) numbers |> List.reverse |> List.head |> Maybe.withDefault n


get : Int -> Entry
get n =
    let
        plate =
            Entry 0 0 0 "main-plate" "" "Main plate"
    in
    if n == 0 then
        plate

    else
        List.filter (\item -> item.number == n) entries |> List.head |> Maybe.withDefault plate


markers : Int -> Int -> (Int -> msg) -> List (Html msg)
markers n focus inspect =
    let
        percent pos size =
            String.fromFloat (100 * toFloat pos / size) ++ "%"

        marker e =
            button
                [ class
                    (if e.number == focus then
                        "reference chosen"

                     else
                        "reference"
                    )
                , title (String.trim (e.code ++ " " ++ e.name))
                , style "left" (percent e.x 1200)
                , style "top" (percent e.y 1694)
                , onClick (inspect e.number)
                ]
                [ text (String.fromInt e.number) ]
    in
    List.filter (\e -> page e.number == n) entries |> List.map marker
