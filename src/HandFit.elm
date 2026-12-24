module HandFit exposing (Fit, hour, minute, seconds)

{-| Hand elevations in scene units; post diameters and projections are
estimated in millimetres from the dial seat, not published case heights.
-}


type alias Fit =
    { elevation : Float, radius : Float, tip : Float, collar : Float }


fit elevation radius underside collar =
    Fit elevation radius ((1.48 - 0.32 - elevation + underside) * 1.37) collar


hour =
    fit 1.727 0.75 0.007 0.16


minute =
    fit 1.94 0.45 0.007 0.078


seconds =
    fit 2.161 0.095 0.066 0.03
