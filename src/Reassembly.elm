module Reassembly exposing
    ( Checkpoint(..)
    , Phase
    , Step
    , allSteps
    , completedCount
    , completedCountIn
    , installedBefore
    , installedBeforeIn
    , phases
    , stepAt
    , stepAtIn
    , stepCount
    , visibleSpots
    , visibleSpotsIn
    )

{-| Watchmaker reassembly sequence for the Seiko 6100A (Cal. 61A 21J).

Follows the official Seiko Cal. 61xx factory assembly order adapted for the
manual-wind, time-only 6100A:
  1. Main plate, Diashock & lower Diafix pre-assembly
  2. Dial side: keyless / shifting mechanism & minute wheel
  3. Center wheel, center bridge & cannon pinion
  4. Train side: barrel & going train wheels
  5. Train bridge, click, captive 34T crown wheel & 52T ratchet
  6. Escapement, pallet oiling & balance complete
  7. Dial side: hour wheel, Skyliner dial & hands

-}

import Lubrication exposing (Side(..), Spot)
import Set exposing (Set)


type Checkpoint
    = NoCheckpoint
    | KeylessDetent
    | WindTrain
    | AcReset


type alias Step =
    { id : Int
    , phaseIndex : Int
    , title : String
    , side : Side
    , activeCadSteps : List Int
    , partCodes : String
    , instructions : String
    , spotIds : List String
    , checkpoint : Checkpoint
    , verifyNote : Maybe String
    }


type alias Phase =
    { index : Int
    , title : String
    , sideLabel : String
    }


phases : List Phase
phases =
    [ Phase 1 "1 · Plate, Diashock & Lower Diafix" "Dial side"
    , Phase 2 "2 · Keyless Works & Minute Wheel" "Dial side"
    , Phase 3 "3 · Center Wheel & Cannon Pinion" "Train → Dial"
    , Phase 4 "4 · Barrel & Going Train" "Train side"
    , Phase 5 "5 · Train Bridge, Click & Winding" "Train side"
    , Phase 6 "6 · Escapement & Balance" "Train side"
    , Phase 7 "7 · Hour Wheel, Dial & Hands" "Dial side"
    ]


allSteps : List Step
allSteps =
    [ -- PHASE 1: PLATE, DIASHOCK & LOWER DIAFIX
      { id = 1
      , phaseIndex = 1
      , title = "Inspect main plate & oil lower Diashock"
      , side = DialSide
      , activeCadSteps = [ 0 ]
      , partCodes = "Main plate · 014 365 / 011 210 / 014 317"
      , instructions = "Confirm main plate and all jewel bores are spotless. Place a centered 9010 droplet on the lower Diashock cap jewel (011 210), assemble onto the hole jewel frame, and lock the 3-foot Diashock spring."
      , spotIds = [ "diashock-lower" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Check cap jewel under loupe: oil drop should form a crisp ring centered over the pivot bore."
      }
    , { id = 2
      , phaseIndex = 1
      , title = "Oil & seat lower Diafix (3rd & escape)"
      , side = DialSide
      , activeCadSteps = []
      , partCodes = "015 421 / 015 411 · 011 206 (×2) · 015 113 (×2)"
      , instructions = "Place a small 9010 droplet at the center of each lower Diafix cap jewel (011 206) for the third and escape wheels, seat them in the dial-side recesses, and clip both brass diamond springs (015 113)."
      , spotIds = [ "diafix-third-lower", "diafix-escape-lower" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Ensure both brass diamond springs sit flush below the dial face."
      }

    -- PHASE 2: DIAL SIDE — KEYLESS WORKS & MINUTE WHEEL
    , { id = 3
      , phaseIndex = 2
      , title = "Grease & fit winding stem and clutch wheel"
      , side = DialSide
      , activeCadSteps = [ 55, 56 ]
      , partCodes = "354 615 · 282 615"
      , instructions = "Lightly grease the winding stem square, pilot, and groove (9504 or HP-1300). Thread the clutch wheel (282 615) onto the stem square with Breguet teeth facing the winding pinion side, then slide into the main-plate bore."
      , spotIds = [ "stem-square", "clutch-groove" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 4
      , phaseIndex = 2
      , title = "Grease & seat setting lever and yoke"
      , side = DialSide
      , activeCadSteps = [ 53, 52 ]
      , partCodes = "383 612 · 384 611"
      , instructions = "Apply 9504 (or HP-1300) to the setting lever axle and cam nose. Drop setting lever (383 612) onto its pin engaging the stem groove, then fit yoke (384 611) into the clutch wheel groove."
      , spotIds = [ "setting-lever-cam", "yoke-slot" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 5
      , phaseIndex = 2
      , title = "Fit setting lever spring & screw (detent check)"
      , side = DialSide
      , activeCadSteps = [ 51, 50 ]
      , partCodes = "388 612 · 022 662"
      , instructions = "Seat setting lever spring (388 612) over the setting lever and yoke tail, and tighten screw 022 662. Hold the spring tip down with pegwood while tightening so it cannot launch."
      , spotIds = []
      , checkpoint = KeylessDetent
      , verifyNote = Just "Checkpoint: pull crown to Time and push back to In — verify crisp 2-position detent click and clean clutch travel."
      }
    , { id = 6
      , phaseIndex = 2
      , title = "Oil minute-wheel pin & fit minute wheel"
      , side = DialSide
      , activeCadSteps = [ 23 ]
      , partCodes = "261 615"
      , instructions = "Apply a small drop of 9010 to the main-plate minute-wheel pin and seat the minute wheel (261 615). Keep all teeth completely dry."
      , spotIds = [ "minute-wheel-post" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }

    -- PHASE 3: CENTER WHEEL, CENTER BRIDGE & CANNON PINION
    , { id = 7
      , phaseIndex = 3
      , title = "Flip to train side: oil & seat center wheel"
      , side = TrainSide
      , activeCadSteps = [ 49 ]
      , partCodes = "224 613 (80T / 12L)"
      , instructions = "Flip the movement holder to the train side. Apply HP-1300 (S-4) to the lower center jewel (011 146) and seat the 80-tooth, 5-spoke center wheel (224 613)."
      , spotIds = [ "center-lower-jewel" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 8
      , phaseIndex = 3
      , title = "Fit center wheel bridge & screw"
      , side = TrainSide
      , activeCadSteps = [ 48, 47 ]
      , partCodes = "122 612 · 022 351"
      , instructions = "Align center wheel bridge (122 612) over both main-plate steady pins, tighten screw 022 351, and oil the upper center ruby (011 145) with HP-1300 without flooding the hollow center bore."
      , spotIds = [ "center-upper-jewel" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Confirm the center wheel spins freely with slight axial endshake."
      }
    , { id = 9
      , phaseIndex = 3
      , title = "Flip to dial side: press cannon pinion"
      , side = DialSide
      , activeCadSteps = [ 24 ]
      , partCodes = "225 612"
      , instructions = "Support the upper center wheel jewel on an anvil, wipe a thin trace of 9504 (or HP-1300) on the center post, and snap cannon pinion (225 612) home until it meshes cleanly with the minute wheel."
      , spotIds = [ "cannon-pinion-post" ]
      , checkpoint = KeylessDetent
      , verifyNote = Just "Checkpoint: pull crown to Time and turn — cannon pinion should slip smoothly without binding."
      }

    -- PHASE 4: TRAIN SIDE — BARREL & GOING TRAIN
    , { id = 10
      , phaseIndex = 4
      , title = "Lubricate mainspring & seat complete barrel"
      , side = TrainSide
      , activeCadSteps = [ 44 ]
      , partCodes = "205 617 · 0401525 (84T)"
      , instructions = "Flip to train side. Place 3 tiny dabs of 8200/9504 on the barrel floor & lid (never automatic braking grease — 0401525 is a fixed-end spring), oil barrel arbor journals with HP-1300, snap lid shut, and seat barrel."
      , spotIds = [ "barrel-mainspring", "barrel-arbor-upper" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Confirm barrel arbor turns freely inside the closed drum before seating."
      }
    , { id = 11
      , phaseIndex = 4
      , title = "Seat third wheel (60T) & escape wheel (15T)"
      , side = TrainSide
      , activeCadSteps = [ 45, 46 ]
      , partCodes = "231 617 · 251 613"
      , instructions = "Seat the 4-spoke third wheel (231 617) engaging the center wheel, then drop the 15-tooth steel escape wheel (251 613) into its lower Diafix bearing. Keep all wheel teeth and pinion leaves strictly dry."
      , spotIds = [ "dry-wheel-teeth" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 12
      , phaseIndex = 4
      , title = "Oil sweep shaft & seat fourth wheel (96T)"
      , side = TrainSide
      , activeCadSteps = [ 43 ]
      , partCodes = "241 613 (96T / 8L)"
      , instructions = "Wipe a microscopic trace of 9010 on the fourth-wheel shaft and carefully thread the long sweep-seconds arbor coaxially down through the hollow center wheel bore."
      , spotIds = [ "fourth-shaft" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }

    -- PHASE 5: TRAIN BRIDGE, CLICK & WINDING
    , { id = 13
      , phaseIndex = 5
      , title = "Seat 111 614 bridge, 3 screws & upper Diafix"
      , side = TrainSide
      , activeCadSteps = [ 38, 37 ]
      , partCodes = "111 614 · 022 271 (×3) · 011 306 · Diafix"
      , instructions = "Guide barrel, fourth, third, and escape pivots gently into 111 614 without forcing, fasten all 3 bridge screws (022 271), then oil upper fourth ruby (011 306) and both upper Diafix cap jewels with 9010."
      , spotIds = [ "fourth-upper-ruby", "diafix-third-upper", "diafix-escape-upper" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Checkpoint: nudge the barrel gear with pegwood — the entire going train should whirl freely and recoil cleanly."
      }
    , { id = 14
      , phaseIndex = 5
      , title = "Fit click spring (382 612)"
      , side = TrainSide
      , activeCadSteps = [ 42 ]
      , partCodes = "382 612"
      , instructions = "Seat the vertical click spring foot into the main-plate socket with its leaf resting against the landing. Apply a micro-trace of 9504 at the abutment."
      , spotIds = [ "click-abutment" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 15
      , phaseIndex = 5
      , title = "Oil boss & fit captive 34T crown wheel"
      , side = TrainSide
      , activeCadSteps = [ 39 ]
      , partCodes = "111 614 (34T captive crown wheel)"
      , instructions = "Apply 2 tiny drops of HP-1300 (S-4) to the captive crown-wheel boss on bridge 111 614 and confirm the 34-tooth crown wheel rotates smoothly under its retaining cap."
      , spotIds = [ "crown-wheel-boss" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 16
      , phaseIndex = 5
      , title = "Seat 52T ratchet wheel & wide-brim screw"
      , side = TrainSide
      , activeCadSteps = [ 36, 35 ]
      , partCodes = "285 613 · 022 380"
      , instructions = "Place the 52-tooth ratchet wheel (285 613) onto the barrel arbor square while holding back the click nose, verify 34:52 mesh with the crown wheel, and tighten wide-brim screw 022 380."
      , spotIds = []
      , checkpoint = WindTrain
      , verifyNote = Just "Checkpoint: push crown to In and wind 1 turn CW — verify smooth crown-to-ratchet advance, click lock, and free train spin."
      }

    -- PHASE 6: ESCAPEMENT & BALANCE
    , { id = 17
      , phaseIndex = 6
      , title = "Fit pallet fork (DRY pivots) & pallet cock"
      , side = TrainSide
      , activeCadSteps = [ 34, 33, 32 ]
      , partCodes = "301 611 · 161 805 · 022 468 (×2)"
      , instructions = "Verify mainspring is completely let down. Seat pallet fork (301 611) with strictly DRY pivots, align pallet cock (161 805) onto its two stand-off tubes, and tighten both 022 468 screws."
      , spotIds = [ "dry-pallet-pivots" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Never oil pallet pivots! Check slight endshake and free swing between banking pins."
      }
    , { id = 18
      , phaseIndex = 6
      , title = "Test pallet snap & oil exit stone (9415)"
      , side = TrainSide
      , activeCadSteps = []
      , partCodes = "301 611 · 251 613 impulse faces"
      , instructions = "Wind the crown 2–3 turns. Touch the pallet tail gently with pegwood to confirm crisp snap from bank to bank, then apply a tiny smear of Moebius 9415 to the exit stone impulse face every 3rd escape tooth (5 passes)."
      , spotIds = [ "pallet-stones" ]
      , checkpoint = WindTrain
      , verifyNote = Just "Checkpoint: wind 2–3 turns and confirm brisk, equal lock and impulse on both stones before fitting the balance."
      }
    , { id = 19
      , phaseIndex = 6
      , title = "Mount balance on cock (DRY hairspring & roller)"
      , side = TrainSide
      , activeCadSteps = [ 31, 30 ]
      , partCodes = "310 611 · 022 150"
      , instructions = "Ensure the impulse roller jewel (331 610) and hairspring are completely dry. Seat the hairspring stud into the balance cock stud holder, tighten stud screw 022 150, and center the terminal curve between the regulator pins."
      , spotIds = [ "dry-roller-jewel" ]
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Do not widen the gap between the regulator pin and regulator key."
      }
    , { id = 20
      , phaseIndex = 6
      , title = "Seat balance cock & oil upper Diashock"
      , side = TrainSide
      , activeCadSteps = [ 29, 28 ]
      , partCodes = "171 524 · 022 271 · 011 210"
      , instructions = "With crown in In (Run) position, lower the balance complete and balance cock (171 524) over the steady pin so the impulse pin enters the pallet fork horns, tighten screw 022 271, then oil & fit upper Diashock (9010)."
      , spotIds = [ "diashock-upper" ]
      , checkpoint = WindTrain
      , verifyNote = Just "Checkpoint: balance should spring to life immediately with crisp 21,600 vph beats and flat, concentric hairspring breathing."
      }

    -- PHASE 7: DIAL SIDE — HOUR WHEEL, DIAL & HANDS
    , { id = 21
      , phaseIndex = 7
      , title = "Flip to dial side: fit hour wheel & dial ring"
      , side = DialSide
      , activeCadSteps = [ 14, 3 ]
      , partCodes = "271 612 · 884 520"
      , instructions = "Flip carefully to the dial side (movement on a ring holder so the balance clears). Drop hour wheel (271 612) over the cannon pinion and seat the dial holding ring (884 520)."
      , spotIds = []
      , checkpoint = NoCheckpoint
      , verifyNote = Nothing
      }
    , { id = 22
      , phaseIndex = 7
      , title = "Seat Skyliner 6100-8000 dial & lock dial pins"
      , side = DialSide
      , activeCadSteps = [ 2 ]
      , partCodes = "Skyliner 6100-8000 Dial · Eccentric dial pins"
      , instructions = "Align the brazed dial feet cleanly into the main-plate holes over the dial holding ring, seat the Skyliner 6100-8000 dial flat, and turn both eccentric dial pins to lock."
      , spotIds = []
      , checkpoint = NoCheckpoint
      , verifyNote = Just "Confirm the dial sits completely flat and centered around the cannon pinion pipe before fitting hands."
      }
    , { id = 23
      , phaseIndex = 7
      , title = "Press hour, minute & sweep hands at 12:00"
      , side = DialSide
      , activeCadSteps = [ 1 ]
      , partCodes = "Hour · Minute · Sweep-seconds hands"
      , instructions = "Press the hour hand aligned at 12:00, then the minute hand aligned precisely with 12:00, and finally press the sweep-seconds hand onto the fourth-wheel tip."
      , spotIds = []
      , checkpoint = KeylessDetent
      , verifyNote = Just "Final check: pull crown to Time, sweep hands a full 12 hours to verify zero hand-to-hand or index contact, then push In and wind fully."
      }
    ]


stepCount : Int
stepCount =
    List.length allSteps


stepAtIn : List Step -> Int -> Step
stepAtIn steps id =
    steps
        |> List.filter (\s -> s.id == id)
        |> List.head
        |> Maybe.withDefault
            (List.head steps
                |> Maybe.withDefault
                    { id = 1
                    , phaseIndex = 1
                    , title = "Inspect main plate"
                    , side = DialSide
                    , activeCadSteps = [ 0 ]
                    , partCodes = "Main plate"
                    , instructions = ""
                    , spotIds = []
                    , checkpoint = NoCheckpoint
                    , verifyNote = Nothing
                    }
            )


stepAt : Int -> Step
stepAt =
    stepAtIn allSteps


{-| All CAD step numbers already seated strictly before reassembly step `currentId`.
Main plate (0) is always present as the base datum.
-}
installedBeforeIn : List Step -> Int -> List Int
installedBeforeIn steps currentId =
    let
        prior =
            steps
                |> List.filter (\s -> s.id < currentId)
                |> List.concatMap .activeCadSteps
    in
    if List.member 0 prior then
        prior

    else
        0 :: prior


installedBefore : Int -> List Int
installedBefore =
    installedBeforeIn allSteps


completedCountIn : List Step -> Set Int -> Int
completedCountIn steps done =
    steps
        |> List.filter (\s -> Set.member s.id done)
        |> List.length


completedCount : Set Int -> Int
completedCount =
    completedCountIn allSteps


visibleSpotsIn : List Spot -> List Step -> Int -> Lubrication.Filter -> List Spot
visibleSpotsIn spotList steps currentId filter =
    let
        current =
            stepAtIn steps currentId
    in
    spotList
        |> List.filter (Lubrication.matchesFilter current.spotIds filter)


visibleSpots : Int -> Lubrication.Filter -> List Spot
visibleSpots =
    visibleSpotsIn Lubrication.spots allSteps
