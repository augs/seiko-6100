module ServiceTest exposing (suite)

import Caliber
import Catalogue
import Disassembly
import Expect
import Exploded
import Lubrication exposing (Filter(..), Oil(..), Side(..))
import Reassembly
import Set
import Test exposing (..)


stepIndexOf : Int -> Maybe Int
stepIndexOf cadStep =
    Reassembly.allSteps
        |> List.filter (\s -> List.member cadStep s.activeCadSteps)
        |> List.head
        |> Maybe.map .id


disassemblyIndexOf : Int -> Maybe Int
disassemblyIndexOf cadStep =
    Disassembly.allSteps
        |> List.filter (\s -> List.member cadStep s.activeCadSteps)
        |> List.head
        |> Maybe.map .id


suite : Test
suite =
    describe "Seiko 6100A Service Checklists (Disassembly, Reassembly & Lubrication)"
        [ test "reassembly steps are numbered contiguously 1..23 across all 7 phases" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        Reassembly.allSteps
                            |> List.map .id
                            |> Expect.equal (List.range 1 Reassembly.stepCount)
                    , \_ ->
                        Reassembly.phases
                            |> List.map .index
                            |> Expect.equal [ 1, 2, 3, 4, 5, 6, 7 ]
                    ]
                    ()
        , test "reassembly covers every retained 61A catalogue part and main plate exactly once" <|
            \_ ->
                let
                    assigned =
                        Reassembly.allSteps
                            |> List.concatMap .activeCadSteps
                            |> List.sort

                    expected =
                        (0 :: Catalogue.numbers) |> List.sort
                in
                Expect.equal expected assigned
        , test "every lubrication spot referenced by a step exists and has valid oil metadata" <|
            \_ ->
                let
                    missing =
                        Reassembly.allSteps
                            |> List.concatMap .spotIds
                            |> List.filter (\id -> Lubrication.byId id == Nothing)

                    emptyMeta =
                        Lubrication.spots
                            |> List.filter (\s -> String.isEmpty s.label || String.isEmpty s.quantity || String.isEmpty s.note)
                in
                Expect.all
                    [ \_ -> Expect.equal [] missing
                    , \_ -> Expect.equal [] emptyMeta
                    ]
                    ()
        , test "reassembly honors mechanical dependencies (barrel -> bridge -> ratchet -> pallet -> balance -> dial -> hands)" <|
            \_ ->
                let
                    before a b =
                        case ( stepIndexOf a, stepIndexOf b ) of
                            ( Just i, Just j ) ->
                                i < j

                            _ ->
                                False
                in
                Expect.all
                    [ \_ -> Expect.equal True (before 49 48)
                    , \_ -> Expect.equal True (before 48 24)
                    , \_ -> Expect.equal True (before 44 38)
                    , \_ -> Expect.equal True (before 45 38)
                    , \_ -> Expect.equal True (before 43 38)
                    , \_ -> Expect.equal True (before 38 36)
                    , \_ -> Expect.equal True (before 39 36)
                    , \_ -> Expect.equal True (before 36 34)
                    , \_ -> Expect.equal True (before 34 31)
                    , \_ -> Expect.equal True (before 31 2)
                    , \_ -> Expect.equal True (before 2 1)
                    ]
                    ()
        , test "pallet pivots, impulse roller jewel, and gear teeth are marked DRY" <|
            \_ ->
                let
                    isDry id =
                        Lubrication.byId id |> Maybe.map (\s -> s.oil == Dry) |> Maybe.withDefault False
                in
                Expect.all
                    [ \_ -> Expect.equal True (isDry "dry-pallet-pivots")
                    , \_ -> Expect.equal True (isDry "dry-roller-jewel")
                    , \_ -> Expect.equal True (isDry "dry-wheel-teeth")
                    ]
                    ()
        , test "checklist toggles, check-and-next, reset, and restore work deterministically" <|
            \_ ->
                let
                    s1 =
                        Exploded.initial
                            |> Exploded.withChecklist [ 1, 2, 3 ]

                    s2 =
                        Exploded.update Exploded.CompleteAndNext s1

                    s3 =
                        Exploded.update (Exploded.ToggleCheck 2) s2

                    s4 =
                        Exploded.update Exploded.ResetChecklist s3
                in
                Expect.all
                    [ \_ -> Expect.equal 4 s1.reassemblyStep
                    , \_ -> Expect.equal (Set.fromList [ 1, 2, 3, 4 ]) s2.checkedSteps
                    , \_ -> Expect.equal 5 s2.reassemblyStep
                    , \_ -> Expect.equal (Set.fromList [ 1, 3, 4 ]) s3.checkedSteps
                    , \_ -> Expect.equal Set.empty s4.checkedSteps
                    , \_ -> Expect.equal 1 s4.reassemblyStep
                    ]
                    ()
        , test "camera orientation auto-flips between dial side and train side across reassembly steps" <|
            \_ ->
                let
                    dialStep =
                        Exploded.update (Exploded.SelectStep 3) Exploded.initial

                    trainStep =
                        Exploded.update (Exploded.SelectStep 13) Exploded.initial

                    ( _, yDial, _ ) =
                        Exploded.orientationFor dialStep

                    ( _, yTrain, _ ) =
                        Exploded.orientationFor trainStep
                in
                Expect.all
                    [ \_ -> Expect.within (Expect.Absolute 0.001) pi yDial
                    , \_ -> Expect.lessThan 0.5 (abs yTrain)
                    ]
                    ()
        , test "disassembly steps are numbered contiguously 1..20 across all 6 phases and cover every part once" <|
            \_ ->
                let
                    assigned =
                        Disassembly.allSteps
                            |> List.concatMap .activeCadSteps
                            |> List.sort

                    expected =
                        (0 :: Catalogue.numbers) |> List.sort
                in
                Expect.all
                    [ \_ ->
                        Disassembly.allSteps
                            |> List.map .id
                            |> Expect.equal (List.range 1 Disassembly.stepCount)
                    , \_ ->
                        Disassembly.phases
                            |> List.map .index
                            |> Expect.equal [ 1, 2, 3, 4, 5, 6 ]
                    , \_ -> Expect.equal expected assigned
                    ]
                    ()
        , test "disassembly lets down mainspring BEFORE pallet removal and respects teardown order" <|
            \_ ->
                let
                    before a b =
                        case ( disassemblyIndexOf a, disassemblyIndexOf b ) of
                            ( Just i, Just j ) ->
                                i < j

                            _ ->
                                False

                    letDownStep =
                        Disassembly.allSteps
                            |> List.filter (\s -> s.action == Disassembly.LetDownSpring)
                            |> List.head
                            |> Maybe.map .id
                            |> Maybe.withDefault 99

                    palletStep =
                        disassemblyIndexOf 34 |> Maybe.withDefault 0
                in
                Expect.all
                    [ \_ -> Expect.equal True (before 1 2)
                    , \_ -> Expect.equal True (before 2 28)
                    , \_ -> Expect.equal True (letDownStep < palletStep)
                    , \_ -> Expect.equal True (before 34 36)
                    , \_ -> Expect.equal True (before 36 38)
                    , \_ -> Expect.equal True (before 38 44)
                    , \_ -> Expect.equal True (before 24 48)
                    , \_ -> Expect.equal True (before 51 52)
                    ]
                    ()
        , test "completing the final disassembly step hands off cleanly into Reassembly step 1" <|
            \_ ->
                let
                    atEnd =
                        Exploded.initial
                            |> Exploded.withDisassemblyChecklist (List.range 1 (Disassembly.stepCount - 1))
                            |> Exploded.update (Exploded.Choose Exploded.Disassembly)

                    handedOff =
                        Exploded.update Exploded.CompleteDisassemblyAndNext atEnd
                in
                Expect.all
                    [ \_ -> Expect.equal Disassembly.stepCount atEnd.disassemblyStep
                    , \_ -> Expect.equal Exploded.Reassembly handedOff.mode
                    , \_ -> Expect.equal 1 handedOff.reassemblyStep
                    , \_ -> Expect.equal Disassembly.stepCount (Disassembly.completedCount handedOff.disassemblyChecked)
                    ]
                    ()
        , test "Caliber registry exposes Seiko 6100A, 6106A, 8F56A, and Citizen A710G with unique IDs and valid lookups" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal [ "seiko-6100a", "seiko-6106a", "seiko-8f56a", "citizen-a710g" ] (List.map .id Caliber.all)
                    , \_ -> Expect.equal "seiko-6106a" (Caliber.byId "6106A").id
                    , \_ -> Expect.equal "seiko-8f56a" (Caliber.byId "8F56").id
                    , \_ -> Expect.equal "seiko-8f56a" (Caliber.byId "8F56A").id
                    , \_ -> Expect.equal "citizen-a710g" (Caliber.byId "A710G").id
                    , \_ -> Expect.equal "seiko-6100a" (Caliber.byId "unknown").id
                    , \_ -> Expect.equal True Caliber.seiko6106A.capabilities.hasAutoWinding
                    , \_ -> Expect.equal True Caliber.seiko6106A.capabilities.hasDayDate
                    , \_ -> Expect.equal True Caliber.seiko6106A.capabilities.hasHacking
                    , \_ -> Expect.equal False Caliber.seiko6100A.capabilities.hasAutoWinding
                    , \_ -> Expect.equal True Caliber.seiko8F56A.capabilities.isQuartz
                    , \_ -> Expect.equal False Caliber.seiko8F56A.capabilities.hasEscapementBench
                    , \_ -> Expect.equal True Caliber.citizenA710G.capabilities.isQuartz
                    , \_ -> Expect.equal False Caliber.citizenA710G.capabilities.hasEscapementBench
                    ]
                    ()
        , test "every registered caliber has 100% part coverage in disassembly & reassembly and valid oil spot references" <|
            \_ ->
                let
                    checkCaliber spec =
                        let
                            expected =
                                Set.fromList (0 :: Caliber.catalogueNumbers spec)

                            disAssigned =
                                spec.disassemblySteps |> List.concatMap .activeCadSteps |> Set.fromList

                            reasmAssigned =
                                spec.reassemblySteps |> List.concatMap .activeCadSteps |> Set.fromList

                            missingSpots =
                                spec.reassemblySteps
                                    |> List.concatMap .spotIds
                                    |> List.filter (\id -> Lubrication.byIdIn spec.lubricationPoints id == Nothing)

                            disIds =
                                List.map .id spec.disassemblySteps

                            reasmIds =
                                List.map .id spec.reassemblySteps
                        in
                        Expect.all
                            [ \_ -> Expect.equal (List.range 1 (List.length spec.disassemblySteps)) disIds
                            , \_ -> Expect.equal (List.range 1 (List.length spec.reassemblySteps)) reasmIds
                            , \_ -> Expect.equal expected disAssigned
                            , \_ -> Expect.equal expected reasmAssigned
                            , \_ -> Expect.equal [] missingSpots
                            ]
                            ()
                in
                Expect.all (List.map (\c -> \_ -> checkCaliber c) Caliber.all) ()
        , test "Seiko 6106A specifies Moebius 8217 slipping-bridle grease, Magic Lever oiling, and lets down mainspring before pallet removal" <|
            \_ ->
                let
                    spec =
                        Caliber.seiko6106A

                    stepOf cadStep =
                        spec.disassemblySteps
                            |> List.filter (\s -> List.member cadStep s.activeCadSteps)
                            |> List.head
                            |> Maybe.map .id
                            |> Maybe.withDefault 999

                    letDownId =
                        spec.disassemblySteps
                            |> List.filter (\s -> s.action == Disassembly.LetDownSpring)
                            |> List.head
                            |> Maybe.map .id
                            |> Maybe.withDefault 999

                    hasBraking =
                        List.any (\sp -> sp.oil == Braking8217) spec.lubricationPoints

                    hasMagicLeverOil =
                        Lubrication.byIdIn spec.lubricationPoints "magic-lever-eccentric" /= Nothing
                in
                Expect.all
                    [ \_ -> Expect.equal True hasBraking
                    , \_ -> Expect.equal True hasMagicLeverOil
                    , \_ -> Expect.equal True (letDownId < stepOf 34)
                    , \_ -> Expect.equal True (stepOf 26 < stepOf 27)
                    , \_ -> Expect.equal True (stepOf 27 < stepOf 40)
                    , \_ -> Expect.equal True (stepOf 5 < stepOf 8)
                    ]
                    ()
        , test "Seiko 8F56A enforces BR2412 disconnect first, dry ultrasonic motor, side hour-wheel lube hole, and AC/perpetual calendar reset" <|
            \_ ->
                let
                    spec =
                        Caliber.seiko8F56A

                    stepOf cadStep =
                        spec.disassemblySteps
                            |> List.filter (\s -> List.member cadStep s.activeCadSteps)
                            |> List.head
                            |> Maybe.map .id
                            |> Maybe.withDefault 999

                    disconnectId =
                        spec.disassemblySteps
                            |> List.filter (\s -> s.action == Disassembly.DisconnectCell)
                            |> List.head
                            |> Maybe.map .id
                            |> Maybe.withDefault 999

                    hasEsdBeacon =
                        spec.disassemblySteps
                            |> List.concatMap .beacons
                            |> List.any (\b -> b.risk == Disassembly.EsdHazard)

                    hasAcReset =
                        List.any (\s -> s.checkpoint == Reassembly.AcReset) spec.reassemblySteps

                    isOil id targetOil =
                        Lubrication.byIdIn spec.lubricationPoints id
                            |> Maybe.map (\sp -> sp.oil == targetOil)
                            |> Maybe.withDefault False

                    totalDis =
                        List.length spec.disassemblySteps

                    atEnd =
                        Exploded.initial
                            |> Exploded.withDisassemblyChecklistFor spec (List.range 1 (totalDis - 1))
                            |> Exploded.updateFor spec (Exploded.Choose Exploded.Disassembly)

                    handedOff =
                        Exploded.updateFor spec Exploded.CompleteDisassemblyAndNext atEnd
                in
                Expect.all
                    [ \_ -> Expect.equal 1 disconnectId
                    , \_ -> Expect.equal True (disconnectId < stepOf 8)
                    , \_ -> Expect.equal True (disconnectId < stepOf 13)
                    , \_ -> Expect.equal True (stepOf 7 < stepOf 8)
                    , \_ -> Expect.equal True (stepOf 8 < stepOf 28)
                    , \_ -> Expect.equal True (stepOf 31 < stepOf 35)
                    , \_ -> Expect.equal True hasEsdBeacon
                    , \_ -> Expect.equal True hasAcReset
                    , \_ -> Expect.equal True (isOil "8f56-dry-ultra-stator" Dry)
                    , \_ -> Expect.equal True (isOil "8f56-dry-ultra-rotor" Dry)
                    , \_ -> Expect.equal True (isOil "8f56-dry-coil" Dry)
                    , \_ -> Expect.equal True (isOil "8f56-dry-pcb" Dry)
                    , \_ -> Expect.equal True (isOil "8f56-hour-lube-hole" Grease9504)
                    , \_ -> Expect.equal Exploded.Reassembly handedOff.mode
                    , \_ -> Expect.equal 1 handedOff.reassemblyStep
                    ]
                    ()
        , test "Citizen A710G enforces MT920 disconnect first, ESD beacons, dry electronics zones, and AC All-Reset checkpoint" <|
            \_ ->
                let
                    spec =
                        Caliber.citizenA710G

                    stepOf cadStep =
                        spec.disassemblySteps
                            |> List.filter (\s -> List.member cadStep s.activeCadSteps)
                            |> List.head
                            |> Maybe.map .id
                            |> Maybe.withDefault 999

                    disconnectId =
                        spec.disassemblySteps
                            |> List.filter (\s -> s.action == Disassembly.DisconnectCell)
                            |> List.head
                            |> Maybe.map .id
                            |> Maybe.withDefault 999

                    hasEsdBeacon =
                        spec.disassemblySteps
                            |> List.concatMap .beacons
                            |> List.any (\b -> b.risk == Disassembly.EsdHazard)

                    hasAcReset =
                        List.any (\s -> s.checkpoint == Reassembly.AcReset) spec.reassemblySteps

                    isDry id =
                        Lubrication.byIdIn spec.lubricationPoints id
                            |> Maybe.map (\sp -> sp.oil == Dry)
                            |> Maybe.withDefault False

                    totalDis =
                        List.length spec.disassemblySteps

                    atEnd =
                        Exploded.initial
                            |> Exploded.withDisassemblyChecklistFor spec (List.range 1 (totalDis - 1))
                            |> Exploded.updateFor spec (Exploded.Choose Exploded.Disassembly)

                    handedOff =
                        Exploded.updateFor spec Exploded.CompleteDisassemblyAndNext atEnd
                in
                Expect.all
                    [ \_ -> Expect.equal 1 disconnectId
                    , \_ -> Expect.equal True (disconnectId < stepOf 28)
                    , \_ -> Expect.equal True (disconnectId < stepOf 31)
                    , \_ -> Expect.equal True (stepOf 27 < stepOf 28)
                    , \_ -> Expect.equal True (stepOf 38 < stepOf 35)
                    , \_ -> Expect.equal True hasEsdBeacon
                    , \_ -> Expect.equal True hasAcReset
                    , \_ -> Expect.equal True (isDry "a710-dry-coil")
                    , \_ -> Expect.equal True (isDry "a710-dry-pcb")
                    , \_ -> Expect.equal True (isDry "a710-dry-stator")
                    , \_ -> Expect.equal True (isDry "a710-dry-solar")
                    , \_ -> Expect.equal Exploded.Reassembly handedOff.mode
                    , \_ -> Expect.equal 1 handedOff.reassemblyStep
                    ]
                    ()
        , test "Exploded multi-caliber checklist handoff works for Seiko 6106A" <|
            \_ ->
                let
                    spec =
                        Caliber.seiko6106A

                    totalDis =
                        List.length spec.disassemblySteps

                    atEnd =
                        Exploded.initial
                            |> Exploded.withDisassemblyChecklistFor spec (List.range 1 (totalDis - 1))
                            |> Exploded.updateFor spec (Exploded.Choose Exploded.Disassembly)

                    handedOff =
                        Exploded.updateFor spec Exploded.CompleteDisassemblyAndNext atEnd
                in
                Expect.all
                    [ \_ -> Expect.equal totalDis atEnd.disassemblyStep
                    , \_ -> Expect.equal Exploded.Reassembly handedOff.mode
                    , \_ -> Expect.equal 1 handedOff.reassemblyStep
                    , \_ -> Expect.equal totalDis (Disassembly.completedCountIn spec.disassemblySteps handedOff.disassemblyChecked)
                    ]
                    ()
        ]
