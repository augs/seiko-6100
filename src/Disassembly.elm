module Disassembly exposing
    ( Action(..)
    , Beacon
    , Phase
    , Risk(..)
    , Step
    , allSteps
    , completedCount
    , completedCountIn
    , encodeBeacon
    , phases
    , remainingAfter
    , remainingAfterIn
    , riskColorHex
    , riskColorInt
    , riskLabel
    , stepAt
    , stepAtIn
    , stepCount
    )

{-| Watchmaker disassembly sequence for the Seiko 6100A (Cal. 61A 21J),
plus reusable disassembly types and query helpers shared across mechanical
and quartz calibers.

Follows the official Seiko Cal. 61xx factory teardown order adapted for the
manual-wind, time-only 6100A, including mandatory mainspring let-down before
pallet removal, spring-launch precautions, and Diashock/Diafix handling:
  1. Dial side: hands, Skyliner dial, holding ring & hour wheel
  2. Train side: balance cock, balance complete, mainspring let-down & pallet
  3. Train side: ratchet, click, train bridge, going train & barrel
  4. Cannon pinion, center bridge & center wheel
  5. Dial side: minute wheel & keyless works
  6. Diashock, Diafix & ultrasonic cleaning prep

-}

import CadFrame exposing (barrelXY, crownXY, escXY, thirdXY, toMm)
import Click
import Json.Encode as E
import Layout
import Lubrication exposing (Point3D, Side(..))
import Set exposing (Set)


type Risk
    = SpringLaunch
    | TensionHazard
    | DelicatePart
    | CleaningNote
    | EsdHazard


type Action
    = NoAction
    | PullToTime
    | LetDownSpring
    | DisconnectCell


type alias Beacon =
    { id : String
    , label : String
    , risk : Risk
    , side : Side
    , cadStep : Int
    , position : Point3D
    , note : String
    }


type alias Step =
    { id : Int
    , phaseIndex : Int
    , title : String
    , side : Side
    , activeCadSteps : List Int
    , partCodes : String
    , instructions : String
    , cautionNote : Maybe String
    , beacons : List Beacon
    , action : Action
    }


type alias Phase =
    { index : Int
    , title : String
    , sideLabel : String
    }


riskLabel : Risk -> String
riskLabel risk =
    case risk of
        TensionHazard ->
            "POWER HAZARD"

        SpringLaunch ->
            "SPRING RISK"

        DelicatePart ->
            "DELICATE"

        CleaningNote ->
            "CLEANING"

        EsdHazard ->
            "ESD / COIL"


riskColorHex : Risk -> String
riskColorHex risk =
    case risk of
        TensionHazard ->
            "#ef4444"

        SpringLaunch ->
            "#f97316"

        DelicatePart ->
            "#a855f7"

        CleaningNote ->
            "#38bdf8"

        EsdHazard ->
            "#14b8a6"


riskColorInt : Risk -> Int
riskColorInt risk =
    case risk of
        TensionHazard ->
            0x00EF4444

        SpringLaunch ->
            0x00F97316

        DelicatePart ->
            0x00A855F7

        CleaningNote ->
            0x0038BDF8

        EsdHazard ->
            0x0014B8A6


encodeBeacon : Beacon -> E.Value
encodeBeacon b =
    E.object
        [ ( "id", E.string b.id )
        , ( "x", E.float b.position.x )
        , ( "y", E.float b.position.y )
        , ( "z", E.float b.position.z )
        , ( "step", E.string (String.fromInt b.cadStep) )
        , ( "color", E.int (riskColorInt b.risk) )
        , ( "dry", E.bool (b.risk == TensionHazard || b.risk == SpringLaunch || b.risk == EsdHazard) )
        , ( "dir"
          , E.float
                (case b.side of
                    TrainSide ->
                        1

                    DialSide ->
                        -1
                )
          )
        ]


phases : List Phase
phases =
    [ Phase 1 "1 · Hands, Dial & Hour Wheel" "Dial side"
    , Phase 2 "2 · Balance, Let-Down & Pallet" "Train side"
    , Phase 3 "3 · Winding, Train Bridge & Train" "Train side"
    , Phase 4 "4 · Cannon Pinion & Center Wheel" "Dial → Train"
    , Phase 5 "5 · Minute Wheel & Keyless Works" "Dial side"
    , Phase 6 "6 · Diashock, Diafix & Cleaning" "Both sides"
    ]


allSteps : List Step
allSteps =
    let
        ( bx, by ) =
            barrelXY

        ( tx, ty ) =
            thirdXY

        ( ex, ey ) =
            escXY

        ( cx, cy ) =
            crownXY

        ( balX, balY ) =
            toMm Layout.balance

        ( clickX, clickY ) =
            toMm Click.anchor

        ( forkX, forkY ) =
            ( 4.722, 0.575 )
    in
    [ -- PHASE 1: DIAL SIDE — HANDS, DIAL & HOUR WHEEL
      { id = 1
      , phaseIndex = 1
      , title = "Align at 12:00 & lift hands"
      , side = DialSide
      , activeCadSteps = [ 1 ]
      , partCodes = "Hour · Minute · Sweep-seconds hands"
      , instructions = "Pull the crown to Time, align all three hands neatly at 12:00, slip a thin poly dial protector beneath the hands, and lift sweep-seconds, minute, and hour hands straight up with Presto puller or matched levers."
      , cautionNote = Just "Never lever directly against the Skyliner dial lacquer or bend the slender 0.19 mm fourth-wheel sweep tip."
      , beacons =
            [ Beacon "dis-hands" "Slender sweep-seconds post" DelicatePart DialSide 1 (Point3D 0 0 -1.2) "Pull strictly axially so the 241 613 fourth-wheel tip does not bend." ]
      , action = PullToTime
      }
    , { id = 2
      , phaseIndex = 1
      , title = "Unlock eccentric pins & lift Skyliner dial"
      , side = DialSide
      , activeCadSteps = [ 2 ]
      , partCodes = "Skyliner 6100-8000 Dial · Eccentric dial pins"
      , instructions = "Turn both eccentric dial pins at the rim with a small screwdriver until their flat reliefs release the dial feet, then lift the dial straight up evenly."
      , cautionNote = Just "Do not pry one edge up sharply or you can snap the brazed dial feet."
      , beacons = []
      , action = NoAction
      }
    , { id = 3
      , phaseIndex = 1
      , title = "Remove dial holding ring & hour wheel"
      , side = DialSide
      , activeCadSteps = [ 3, 14 ]
      , partCodes = "884 520 · 271 612"
      , instructions = "Lift the dial holding ring (884 520) off the rim and slip the hour wheel (271 612) straight off the cannon pinion pipe. Push crown back to In."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }

    -- PHASE 2: TRAIN SIDE — BALANCE, MAINSPRING LET-DOWN & PALLET
    , { id = 4
      , phaseIndex = 2
      , title = "Flip to train side: remove balance cock & balance"
      , side = TrainSide
      , activeCadSteps = [ 28, 29 ]
      , partCodes = "022 271 · 171 524 · 310 611"
      , instructions = "Flip the movement onto a clean ring holder with crown in In (Run). Loosen balance cock screw 022 271 and lift the balance cock (171 524) straight up together with the hanging balance complete."
      , cautionNote = Just "Keep tweezers clear of the hairspring coils and never twist the balance cock while lifting off the steady pin."
      , beacons =
            [ Beacon "dis-balance" "Balance hairspring & staff" DelicatePart TrainSide 29 (Point3D balX balY 3.95) "Lift straight vertically so the balance pivots and hairspring clear the rim and pallet fork." ]
      , action = NoAction
      }
    , { id = 5
      , phaseIndex = 2
      , title = "Separate balance complete from balance cock"
      , side = TrainSide
      , activeCadSteps = [ 30, 31 ]
      , partCodes = "022 150 · 310 611"
      , instructions = "Rest the balance cock inverted on the bench. Gently rotate the regulator key in the arrow direction to free the hairspring, loosen stud screw 022 150, and lift balance complete (310 611) clear of the cock."
      , cautionNote = Just "Seiko guide warning: turning the regulator key opposite the arrow can bend the stud due to the asymmetric key profile."
      , beacons =
            [ Beacon "dis-stud" "Stud screw & regulator key" DelicatePart TrainSide 31 (Point3D balX balY 3.1) "Loosen 022 150 only 1–2 turns; do not force the hairspring through closed regulator pins." ]
      , action = NoAction
      }
    , { id = 6
      , phaseIndex = 2
      , title = "CRITICAL: Let down mainspring power completely"
      , side = TrainSide
      , activeCadSteps = []
      , partCodes = "382 612 Click · 285 613 Ratchet · 354 615 Crown"
      , instructions = "Hold the crown firmly between thumb and forefinger, apply slight CW winding pressure to unload the click, gently nudge click spring (382 612) clear of the 52T ratchet teeth, and let the crown slip slowly CCW until all tension is gone."
      , cautionNote = Just "MANDATORY SAFETY STEP: Never unscrew the pallet cock or train bridge under power — stored barrel energy can shatter pallet stones or strip escape teeth!"
      , beacons =
            [ Beacon "dis-letdown" "Unload click & let down spring" TensionHazard TrainSide 42 (Point3D clickX clickY 2.86) "Hold the crown securely before lifting the click nose off the 52T ratchet wheel." ]
      , action = LetDownSpring
      }
    , { id = 7
      , phaseIndex = 2
      , title = "Remove pallet cock screws, cock & pallet fork"
      , side = TrainSide
      , activeCadSteps = [ 32, 33, 34 ]
      , partCodes = "022 468 (×2) · 161 805 · 301 611"
      , instructions = "Confirm zero train tension. Back out both pallet cock screws (022 468), lift pallet cock (161 805) straight off its two stand-off tubes, and remove jewelled pallet fork (301 611) cleanly by its shank."
      , cautionNote = Just "Store the pallet fork separately so shellac-mounted ruby stones are never exposed to alcohol."
      , beacons =
            [ Beacon "dis-pallet" "Shellac-set ruby pallet stones" DelicatePart TrainSide 34 (Point3D forkX forkY 1.65) "Lift straight out without prying; keep ruby impulse stones away from aggressive solvents." ]
      , action = NoAction
      }

    -- PHASE 3: TRAIN SIDE — WINDING, TRAIN BRIDGE & GOING TRAIN
    , { id = 8
      , phaseIndex = 3
      , title = "Remove ratchet screw & 52T ratchet wheel"
      , side = TrainSide
      , activeCadSteps = [ 35, 36 ]
      , partCodes = "022 380 · 285 613 (52T)"
      , instructions = "Unscrew the wide-brim ratchet wheel screw (022 380 — standard right-hand thread on 61A) and lift the 52-tooth ratchet wheel (285 613) straight off the barrel arbor square."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }
    , { id = 9
      , phaseIndex = 3
      , title = "Lift click spring (382 612)"
      , side = TrainSide
      , activeCadSteps = [ 42 ]
      , partCodes = "382 612"
      , instructions = "Place a touch of Rodico or pegwood over the click leaf as a shield, then lift the vertical click spring (382 612) straight up out of its main-plate socket."
      , cautionNote = Just "Spring-launch risk: keep the click leaf covered while lifting out of the socket."
      , beacons =
            [ Beacon "dis-click" "Click spring launch hazard" SpringLaunch TrainSide 42 (Point3D clickX clickY 2.84) "Shield click spring 382 612 while lifting from its main-plate landing." ]
      , action = NoAction
      }
    , { id = 10
      , phaseIndex = 3
      , title = "Inspect captive 34T crown wheel on bridge"
      , side = TrainSide
      , activeCadSteps = [ 39 ]
      , partCodes = "111 614 (34T captive crown wheel)"
      , instructions = "Check the 34-tooth crown wheel for tooth wear and smooth spin under its captive retaining cap on barrel/train bridge 111 614. On the 6100A it stays captive on the bridge during ultrasonic cleaning."
      , cautionNote = Just "Do not pry the riveted retaining boss off bridge 111 614; flush and re-oil in place."
      , beacons =
            [ Beacon "dis-crown" "Captive crown wheel (do not pry)" CleaningNote TrainSide 39 (Point3D cx cy 2.98) "Crown wheel is permanently captive on bridge 111 614 — clean in place and inspect teeth." ]
      , action = NoAction
      }
    , { id = 11
      , phaseIndex = 3
      , title = "Unscrew 3 bridge screws & lift 111 614 bridge"
      , side = TrainSide
      , activeCadSteps = [ 37, 38 ]
      , partCodes = "022 271 (×3) · 111 614"
      , instructions = "Remove all three barrel/train bridge screws (022 271) and lift bridge 111 614 straight up off the steady pin, checking that no train wheel sticks to an upper jewel."
      , cautionNote = Just "If a wheel lifts with the bridge, nudge its pivot free gently with pegwood so pivots cannot snap."
      , beacons = []
      , action = NoAction
      }
    , { id = 12
      , phaseIndex = 3
      , title = "Remove fourth, third, escape wheels & barrel"
      , side = TrainSide
      , activeCadSteps = [ 43, 45, 46, 44 ]
      , partCodes = "241 613 · 231 617 · 251 613 · 205 617"
      , instructions = "Withdraw the fourth (sweep-seconds) wheel (241 613) straight up out of the hollow center arbor, then lift third wheel (231 617), escape wheel (251 613), and complete barrel (205 617). Open barrel lid to inspect fixed-end mainspring 0401525."
      , cautionNote = Just "Note the barrel mainspring coil winding direction before removing 0401525 from the drum."
      , beacons =
            [ Beacon "dis-barrel" "Fixed-end mainspring 0401525" TensionHazard TrainSide 44 (Point3D bx by 1.95) "Wear finger cots and control coils carefully when unwinding 0401525 out of the Ø 9.5 mm drum." ]
      , action = NoAction
      }

    -- PHASE 4: CANNON PINION & CENTER WHEEL
    , { id = 13
      , phaseIndex = 4
      , title = "Flip to dial side: pull cannon pinion"
      , side = DialSide
      , activeCadSteps = [ 24 ]
      , partCodes = "225 612"
      , instructions = "Flip carefully to the dial side. Using a Presto puller or cannon pinion tweezers, pull cannon pinion (225 612) straight upward off the center wheel post."
      , cautionNote = Just "Always remove the cannon pinion BEFORE unscrewing the center bridge so you don't stress the center wheel pivots."
      , beacons =
            [ Beacon "dis-cannon" "Pull cannon pinion axially" DelicatePart DialSide 24 (Point3D 0 0 -0.45) "Pull straight up — never pry against the dial side of the main plate." ]
      , action = NoAction
      }
    , { id = 14
      , phaseIndex = 4
      , title = "Flip to train side: remove center bridge & wheel"
      , side = TrainSide
      , activeCadSteps = [ 47, 48, 49 ]
      , partCodes = "022 351 · 122 612 · 224 613"
      , instructions = "Flip back to the train side, remove center bridge screw 022 351, lift center wheel bridge (122 612) off its two steady pins, and lift the 80T center wheel (224 613)."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }

    -- PHASE 5: DIAL SIDE — MINUTE WHEEL & KEYLESS WORKS
    , { id = 15
      , phaseIndex = 5
      , title = "Flip to dial side: remove minute wheel"
      , side = DialSide
      , activeCadSteps = [ 23 ]
      , partCodes = "261 615"
      , instructions = "Flip to the dial side and lift the minute wheel (261 615) straight off its main-plate post."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }
    , { id = 16
      , phaseIndex = 5
      , title = "Remove setting lever spring screw & spring"
      , side = DialSide
      , activeCadSteps = [ 50, 51 ]
      , partCodes = "022 662 · 388 612"
      , instructions = "Hold the tensioned setting lever spring (388 612) firmly down with pegwood or Rodico while backing out screw 022 662, then release tension slowly and lift the spring."
      , cautionNote = Just "HIGH SPRING-LAUNCH RISK: 388 612 is under strong yoke spring preload — always pin it down before loosening 022 662!"
      , beacons =
            [ Beacon "dis-spring" "Setting lever spring launch hazard" SpringLaunch DialSide 51 (Point3D -7.6 -7.4 0.12) "Pin 388 612 down with pegwood before turning screw 022 662." ]
      , action = NoAction
      }
    , { id = 17
      , phaseIndex = 5
      , title = "Remove yoke, setting lever, stem & clutch"
      , side = DialSide
      , activeCadSteps = [ 52, 53, 55, 56 ]
      , partCodes = "384 611 · 383 612 · 354 615 · 282 615"
      , instructions = "Lift yoke (384 611) and setting lever (383 612) off their posts, then withdraw winding stem (354 615) straight out of the main-plate tunnel while catching clutch wheel (282 615)."
      , cautionNote = Nothing
      , beacons = []
      , action = NoAction
      }

    -- PHASE 6: DIASHOCK, DIAFIX & CLEANING
    , { id = 18
      , phaseIndex = 6
      , title = "Remove upper & lower Diashock settings"
      , side = DialSide
      , activeCadSteps = []
      , partCodes = "014 317 (×2) · 011 210 (×2) · 014 365 (×2)"
      , instructions = "Rotate each 3-foot Diashock spring (014 317) to align its legs with the rim relief, lift out the spring, cap jewel (011 210), and hole jewel frame (014 365) on both main plate and balance cock."
      , cautionNote = Just "Work inside a glass tray or Rodico-guarded bench — Diashock springs and cap jewels are microscopic."
      , beacons =
            [ Beacon "dis-diashock-l" "Lower Diashock spring (014 317)" SpringLaunch DialSide 0 (Point3D balX balY 0.28) "Align feet with single entry scallop before lifting." ]
      , action = NoAction
      }
    , { id = 19
      , phaseIndex = 6
      , title = "Remove all 4 Diafix cap jewels & diamond clips"
      , side = DialSide
      , activeCadSteps = []
      , partCodes = "015 113 (×4) · 011 206 (×4) · 015 421 / 015 411"
      , instructions = "Slide out each brass Diafix diamond clip (015 113) and lift the 011 206 cap jewels from both upper (111 614 bridge) and lower (main plate) bearings of the third and escape wheels."
      , cautionNote = Just "Keep Diafix springs cupped under a finger or Rodico while sliding free so they cannot ping away."
      , beacons =
            [ Beacon "dis-diafix-3" "Lower 3rd-wheel Diafix clip" SpringLaunch DialSide 0 (Point3D tx ty 0.34) "Slide brass diamond spring 015 113 carefully while shielded."
            , Beacon "dis-diafix-e" "Lower escape-wheel Diafix clip" SpringLaunch DialSide 0 (Point3D ex ey 0.34) "Slide brass diamond spring 015 113 carefully while shielded."
            ]
      , action = NoAction
      }
    , { id = 20
      , phaseIndex = 6
      , title = "Ultrasonic clean, peg jewels & dry for reassembly"
      , side = TrainSide
      , activeCadSteps = [ 0 ]
      , partCodes = "Main plate & all 36 cleaned caliber parts"
      , instructions = "Peg all jewel bores (center, fourth, third, escape, pallet) with sharpened pegwood, run plates, bridges, and wheels through watch cleaning wash + 2 rinses + warm dry, and clean pallet fork & balance hairspring briefly in One-Dip."
      , cautionNote = Just "Inspect every jewel under 10× loupe for dried oil or lint before switching to the Reassembly & Oiling checklist!"
      , beacons =
            [ Beacon "dis-clean-center" "Peg jewel bores before wash" CleaningNote TrainSide 0 (Point3D 0 0 0.65) "Peg center, third, fourth, and escape jewels cleanly before ultrasonic wash." ]
      , action = NoAction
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
                    , title = "Lift hands"
                    , side = DialSide
                    , activeCadSteps = [ 1 ]
                    , partCodes = "Hands"
                    , instructions = ""
                    , cautionNote = Nothing
                    , beacons = []
                    , action = NoAction
                    }
            )


stepAt : Int -> Step
stepAt =
    stepAtIn allSteps


{-| All CAD step numbers still seated in the movement strictly AFTER disassembly
step `currentId` (i.e. not yet removed). Main plate (0) remains present throughout.
-}
remainingAfterIn : List Step -> Int -> List Int
remainingAfterIn steps currentId =
    let
        remaining =
            steps
                |> List.filter (\s -> s.id > currentId)
                |> List.concatMap .activeCadSteps
    in
    if List.member 0 remaining then
        remaining

    else
        0 :: remaining


remainingAfter : Int -> List Int
remainingAfter =
    remainingAfterIn allSteps


completedCountIn : List Step -> Set Int -> Int
completedCountIn steps done =
    steps
        |> List.filter (\s -> Set.member s.id done)
        |> List.length


completedCount : Set Int -> Int
completedCount =
    completedCountIn allSteps
