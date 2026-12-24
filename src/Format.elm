module Format exposing (fixed)


fixed : Int -> Float -> String
fixed digits value =
    let
        scale =
            toFloat (10 ^ digits)

        n =
            round (abs value * scale)

        sign =
            if value < 0 && n > 0 then
                "−"

            else
                ""

        whole =
            n // (10 ^ digits)

        frac =
            modBy (10 ^ digits) n
    in
    sign
        ++ String.fromInt whole
        ++ (if digits == 0 then
                ""

            else
                "." ++ String.padLeft digits '0' (String.fromInt frac)
           )
