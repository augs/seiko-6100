module ServiceTest exposing (suite)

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
        ]
