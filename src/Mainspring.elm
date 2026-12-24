module Mainspring exposing
    ( barrelInnerRadiusMm
    , barrelTorqueNm
    , compute
    , driveFactor
    , pack
    , packRadius
    , reserveSeconds
    , seiko6100
    , seiko7009
    , torqueCurve
    )

{-| First-principles horological mainspring & barrel physics.

Includes both the Seiko 6100A / Cal. 61A manual-wind mainspring specification
(`0401525` / `MS-295P`: `1.10 mm × 0.12 mm × 320 mm` in a `Ø 9.5 mm` inner
barrel with a fixed tongue end, `bridleSlipFactor = 1.0`) and the baseline
`seiko7009` cavity profile retained until Milestone 2 updates the 61A B-Rep
barrel solid.

-}

import Geometry exposing (eased)
import Train


type alias Spec =
    { youngsModulusGPa : Float
    , heightMm : Float
    , thicknessMm : Float
    , lengthMm : Float
    , barrelInnerDiameterMm : Float
    , arborDiameterMm : Float
    , bridleSlipFactor : Float
    , trainEfficiency : Float
    , escapementEfficiency : Float
    }


type alias StateMetrics =
    { usableTurns : Float
    , currentTurns : Float
    , reserveHours : Float
    , plateauTorqueMNm : Float
    , currentTorqueMNm : Float
    , escapeEnergyPerBeatNJ : Float
    , balanceEnergyPerBeatNJ : Float
    }


{-| Seiko 6100A / Cal. 61A manual-wind mainspring (`0401525` / `MS-295P`).
Fixed tongue end (`TON`): winds to a positive stop (`bridleSlipFactor = 1.0`).
-}
seiko6100 : Spec
seiko6100 =
    { youngsModulusGPa = 220.0
    , heightMm = 1.1
    , thicknessMm = 0.12
    , lengthMm = 320.0
    , barrelInnerDiameterMm = 9.5
    , arborDiameterMm = 3.2
    , bridleSlipFactor = 1.0
    , trainEfficiency = 0.36
    , escapementEfficiency = 0.68
    }


seiko7009 : Spec
seiko7009 =
    { youngsModulusGPa = 220.0
    , heightMm = 0.95
    , thicknessMm = 0.115
    , lengthMm = 380.0
    , barrelInnerDiameterMm = 10.3
    , arborDiameterMm = 3.4
    , bridleSlipFactor = 0.94
    , trainEfficiency = 0.36
    , escapementEfficiency = 0.68
    }


barrelInnerRadiusMm : Spec -> Float
barrelInnerRadiusMm spec =
    spec.barrelInnerDiameterMm / 2


arborRadiusMm : Spec -> Float
arborRadiusMm spec =
    spec.arborDiameterMm / 2


{-| Cross-sectional second moment of area `I = h · t³ / 12` (in m⁴).
-}
secondMomentM4 : Spec -> Float
secondMomentM4 spec =
    let
        h =
            spec.heightMm * 1.0e-3

        t =
            spec.thicknessMm * 1.0e-3
    in
    h * (t ^ 3) / 12.0


type alias Pack =
    { inner : Float, pitch : Float, turns : Float, opening : Float, transfer : Float }


{-| A smooth exchange between two packs leaves free space for the ribbon.
Solve L = 2π ∫ r(n) dn for turn count, neglecting the small radial slope.
One captive turn at each end accommodates the hook and bridle.
-}
pack : Spec -> Float -> Pack
pack spec reserve =
    let
        fraction =
            0.075 + 0.85 * clamp 0 1 reserve

        inner =
            arborRadiusMm spec + spec.thicknessMm / 2 + 0.008

        outer =
            barrelInnerRadiusMm spec - 0.14

        pitch =
            spec.thicknessMm + 0.008

        start =
            inner + 0.04

        a =
            outer - fraction * (outer - start)

        b =
            pitch * (fraction - 0.5)

        length =
            spec.lengthMm / (2 * pi)

        turns =
            2 * length / (a + sqrt (a * a + 4 * b * length))
    in
    { inner = inner, pitch = pitch, turns = turns, opening = outer - start - pitch * turns, transfer = fraction * turns }


packRadius : Pack -> Float -> Float
packRadius packing n =
    packing.inner
        + n
        * packing.pitch
        + 0.04
        * eased n
        + packing.opening
        * eased ((n - packing.transfer) / 1.15 + 0.5)
        + 0.05
        * eased (1 + 2 * (n - packing.turns))


{-| Turns packed tightly around the barrel arbor when fully wound.
-}
woundTurns : Spec -> Float
woundTurns spec =
    let
        ra =
            arborRadiusMm spec

        rOuter =
            sqrt (ra ^ 2 + spec.lengthMm * spec.thicknessMm / pi)
    in
    (rOuter - ra) / spec.thicknessMm


{-| Turns expanded tightly against the inner barrel wall when unwound.
-}
unwoundTurns : Spec -> Float
unwoundTurns spec =
    let
        rb =
            barrelInnerRadiusMm spec

        rInner =
            sqrt (max 0 (rb ^ 2 - spec.lengthMm * spec.thicknessMm / pi))
    in
    (rb - rInner) / spec.thicknessMm


{-| Usable working turns between full unwind and slipping-bridle threshold.
-}
usableTurns : Spec -> Float
usableTurns spec =
    max 0 ((woundTurns spec - unwoundTurns spec) * spec.bridleSlipFactor)


{-| Barrel-to-center gear ratio (`84 / 14 = 6.0` hours per barrel revolution).
-}
hoursPerBarrelTurn : Float
hoursPerBarrelTurn =
    toFloat Train.barrel.wheel / toFloat Train.barrel.pinion


{-| Total going-train step-up ratio from barrel to escape wheel:
`(84/14) × (64/10) × (75/8) × (84/7) = 4,320 : 1`.
-}
totalTrainRatio : Float
totalTrainRatio =
    let
        f4 =
            Train.fourth 21600
    in
    (toFloat Train.barrel.wheel / toFloat Train.barrel.pinion)
        * (toFloat Train.center.wheel / toFloat Train.center.pinion)
        * (toFloat Train.third.wheel / toFloat Train.third.pinion)
        * (toFloat f4.wheel / toFloat f4.pinion)


{-| Full power reserve in seconds derived directly from spring geometry & gear ratio.
-}
reserveSeconds : Spec -> Float
reserveSeconds spec =
    usableTurns spec * hoursPerBarrelTurn * 3600.0


{-| Nominal plateau torque `M = E · I · (2π · N_usable) / L` (in N·m).
-}
plateauTorqueNm : Spec -> Float
plateauTorqueNm spec =
    let
        ePa =
            spec.youngsModulusGPa * 1.0e9

        lM =
            spec.lengthMm * 1.0e-3

        nRaw =
            woundTurns spec - unwoundTurns spec
    in
    ePa * secondMomentM4 spec * (2 * pi * nRaw) / lM


{-| Realistic S-curved automatic mainspring normalized torque curve as a function
of fractional wind `u ∈ [0, 1]`.

  - Rapid rise over the first ~15% of wind as coils pull off the barrel wall
  - Flat horological plateau across `15%–92%` (thanks to reverse S-temper)
  - Slight final rise capped cleanly at `1.05` when the slipping bridle yields

-}
torqueCurve : Float -> Float
torqueCurve rawU =
    let
        u =
            clamp 0 1 rawU
    in
    if u <= 0 then
        0

    else if u < 0.12 then
        0.96 * sqrt (u / 0.12)

    else if u < 0.92 then
        0.96 + 0.05 * ((u - 0.12) / 0.8)

    else
        1.01 + 0.03 * ((u - 0.92) / 0.08)


{-| Fraction of the full wind left at the given remaining reserve (seconds).
-}
windFraction : Spec -> Float -> Float
windFraction spec reserveSec =
    let
        cap =
            reserveSeconds spec
    in
    if cap > 0 then
        clamp 0 1 (reserveSec / cap)

    else
        0


{-| Instantaneous barrel torque in N·m at the given remaining reserve (seconds).
-}
barrelTorqueNm : Spec -> Float -> Float
barrelTorqueNm spec reserveSec =
    plateauTorqueNm spec * driveFactor spec reserveSec


{-| Normalized drive factor (`1.0` on plateau, falling smoothly near empty)
consumed by `Dynamics.elm` for the balance oscillator.
-}
driveFactor : Spec -> Float -> Float
driveFactor spec reserveSec =
    torqueCurve (windFraction spec reserveSec)


{-| Physical telemetry for the barrel & mainspring at `reserveSec`.
-}
compute : Spec -> Float -> StateMetrics
compute spec reserveSec =
    let
        turns =
            usableTurns spec

        torque =
            barrelTorqueNm spec reserveSec

        -- Escape wheel advances 12° (π / 15 rad) per beat (15 teeth, 2 beats/tooth)
        escapeEnergy =
            torque * spec.trainEfficiency / totalTrainRatio * (pi / 15.0)
    in
    { usableTurns = turns
    , currentTurns = windFraction spec reserveSec * turns
    , reserveHours = reserveSeconds spec / 3600.0
    , plateauTorqueMNm = plateauTorqueNm spec * 1000.0
    , currentTorqueMNm = torque * 1000.0
    , escapeEnergyPerBeatNJ = escapeEnergy * 1.0e9
    , balanceEnergyPerBeatNJ = escapeEnergy * spec.escapementEfficiency * 1.0e9
    }
