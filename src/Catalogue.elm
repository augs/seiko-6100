module Catalogue exposing (Entry, entries, get, markers, next, numbers, page, previous)

import Html exposing (Html, button, text)
import Html.Attributes exposing (class, style, title)
import Html.Events exposing (onClick)



-- Coordinates on the 1200 × 1694 catalogue scans, independent of zoom.


type alias Entry =
    { number : Int, x : Int, y : Int, part : String, code : String, name : String }


page n =
    if n >= 25 && n <= 49 then
        3

    else
        2


entries =
    [ Entry 1 830 503 "pointers" "" "Hour, minute and second hands"
    , Entry 2 830 581 "dial" "" "Dial"
    , Entry 3 830 613 "dial" "884 283" "Holding ring for dial"
    , Entry 4 830 676 "calendar" "963 001" "Snap for day star"
    , Entry 5 832 734 "calendar" "870 046" "Day star with dial disk"
    , Entry 6 833 786 "calendar" "012 736" "Day jumper screws (2)"
    , Entry 7 833 833 "calendar" "873 004" "Day jumper"
    , Entry 8 121 702 "calendar" "012 354" "Date driving wheel screw"
    , Entry 9 121 749 "calendar" "868 003" "Day finger"
    , Entry 10 121 660 "calendar" "012 354" "Date dial guard screws (2)"
    , Entry 11 121 793 "calendar" "808 005" "Date dial guard"
    , Entry 12 121 850 "calendar" "801 008" "Date dial"
    , Entry 13 121 898 "stem" "810 002" "Date jumper"
    , Entry 14 121 942 "stem" "271 007" "Hour wheel"
    , Entry 15 121 1114 "calendar" "556 004" "Date finger"
    , Entry 16 121 1154 "stem" "817 024" "Intermediate date wheel"
    , Entry 17 121 1276 "stem" "802 005" "Date driving wheel"
    , Entry 18 121 1215 "stem" "012 424" "Day corrector spring B screw"
    , Entry 19 121 1322 "stem" "720 002" "Day corrector spring B"
    , Entry 20 121 988 "stem" "012 354" "Day corrector screw"
    , Entry 21 121 1033 "stem" "719 001" "Day corrector"
    , Entry 22 121 1074 "stem" "720 001" "Day corrector spring A"
    , Entry 23 120 1453 "stem" "261 006" "Minute wheel"
    , Entry 24 120 1403 "stem" "225 005" "Cannon pinion"
    , Entry 25 836 346 "rotor" "509 069" "Oscillating weight with bearing"
    , Entry 26 833 468 "rotor" "012 539" "Second reduction screw · left-hand"
    , Entry 27 833 537 "rotor" "514 002" "Second reduction wheel"
    , Entry 28 184 878 "balance" "012 420" "Balance cock screw"
    , Entry 29 184 1004 "balance" "171 022" "Balance cock"
    , Entry 30 184 1050 "balance" "012 123" "Stud screw"
    , Entry 31 184 1103 "balance" "310 020" "Balance complete with stud"
    , Entry 32 182 1188 "bridges" "012 066" "Pallet cock screws (2)"
    , Entry 33 182 1259 "bridges" "161 004" "Pallet cock"
    , Entry 34 187 1335 "escape" "301 009" "Jewelled pallet fork and staff"
    , Entry 35 833 610 "barrel" "012 919" "Ratchet wheel screw"
    , Entry 36 833 666 "barrel" "285 013" "Ratchet wheel"
    , Entry 37 833 852 "bridges" "012 420" "Bridge screws (3)"
    , Entry 38 831 770 "bridges" "112 143" "Barrel and train-wheel bridge"
    , Entry 39 184 691 "rotor" "836 002" "First reduction wheel holder"
    , Entry 40 184 482 "rotor" "511 002" "First reduction wheel"
    , Entry 41 184 553 "rotor" "831 001" "Pawl lever"
    , Entry 42 833 1196 "barrel" "381 004" "Click"
    , Entry 43 833 918 "train" "241 010" "Fourth wheel and pinion"
    , Entry 44 833 1130 "barrel" "201 024" "Barrel, arbor and mainspring"
    , Entry 45 833 966 "train" "231 006" "Third wheel and pinion"
    , Entry 46 833 1070 "escape" "251 012" "Escape wheel and pinion"
    , Entry 47 184 770 "bridges" "012 424" "Center wheel bridge screw"
    , Entry 48 833 1016 "bridges" "122 004" "Center wheel bridge"
    , Entry 49 833 1258 "train" "224 007" "Center wheel with cannon pinion"
    , Entry 50 834 928 "stem" "012 424" "Setting lever spring screw"
    , Entry 51 834 973 "stem" "388 003" "Setting lever spring"
    , Entry 52 836 1070 "stem" "384 007" "Yoke (clutch lever)"
    , Entry 53 836 1021 "stem" "383 005" "Setting lever"
    , Entry 55 840 1286 "stem" "354 022" "Winding stem"
    , Entry 56 836 1133 "stem" "282 003" "Clutch wheel"
    ]


numbers =
    List.map .number entries


next n =
    List.filter ((<) n) numbers |> List.head |> Maybe.withDefault n


previous n =
    List.filter ((>) n) numbers |> List.reverse |> List.head |> Maybe.withDefault n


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
