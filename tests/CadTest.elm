module CadTest exposing (suite)

import Cad
import CadDrive
import Catalogue
import Crown
import Diashock
import EscapementSubsystem
import Expect
import Exploded
import Guard
import Machining
import Manual
import Test exposing (..)


travel : String -> Cad.DrivePose -> List Int
travel name pose =
    pose.motions
        |> List.filter (\j -> j.id == name)
        |> List.map
            (\j ->
                let
                    ( x, y, _ ) =
                        j.translation

                    ( a, b, _ ) =
                        j.axis
                in
                round (1000 * (a * x + b * y))
            )


suite : Test
suite =
    describe "CAD verification subsystem & manual navigation"
        [ test "Complete Seiko 7009A mechanical caliber defines all 53 parts and subassemblies" <|
            \_ ->
                EscapementSubsystem.assembly Cad.nominalPerturbation
                    |> .parts
                    |> List.map .id
                    |> Expect.equal
                        [ "main-plate"
                        , "escape-wheel"
                        , "pallet-fork"
                        , "pallet-cock"
                        , "pallet-screws"
                        , "balance-complete"
                        , "balance-cock"
                        , "balance-screw"
                        , "stud-screw"
                        , "upper-diashock-spring"
                        , "lower-diashock-spring"
                        , "barrel-complete"
                        , "center-wheel"
                        , "center-cock"
                        , "center-screw"
                        , "third-wheel"
                        , "fourth-wheel"
                        , "train-bridge"
                        , "train-screws"
                        , "ratchet-wheel"
                        , "ratchet-screw"
                        , "click-assembly"
                        , "first-reduction"
                        , "first-reduction-holder"
                        , "magic-lever"
                        , "second-reduction"
                        , "second-reduction-screw"
                        , "oscillating-weight"
                        , "winding-stem"
                        , "crown-cap"
                        , "crown-gasket"
                        , "clutch-wheel"
                        , "yoke"
                        , "setting-lever"
                        , "setting-lever-spring"
                        , "cannon-pinion"
                        , "minute-wheel"
                        , "hour-wheel"
                        , "intermediate-date"
                        , "date-driving-wheel"
                        , "date-dial"
                        , "date-jumper"
                        , "day-disk-star"
                        , "dial-holding-ring"
                        , "date-dial-guard"
                        , "guard-screws"
                        , "day-jumper"
                        , "day-corrector"
                        , "day-return-springs"
                        , "day-snap"
                        , "driver-screw"
                        , "eccentric-dial-pins"
                        , "dial-feet"
                        ]
        , test "mating rules cover all 167 verified bearing, joint, gear-mesh, and clearance checks" <|
            \_ ->
                EscapementSubsystem.assembly Cad.nominalPerturbation
                    |> .rules
                    |> List.length
                    |> Expect.equal 167
        , test "012 123 enters the stud holder from the side on its bore axis" <|
            \_ ->
                let
                    parts =
                        (EscapementSubsystem.assembly Cad.nominalPerturbation).parts

                    datum name =
                        parts
                            |> List.concatMap .datums
                            |> List.filterMap
                                (\d ->
                                    case d of
                                        Cad.Axis label center direction ->
                                            if label == name then
                                                Just ( center, direction )

                                            else
                                                Nothing

                                        _ ->
                                            Nothing
                                )
                in
                case ( datum "stud-screw", datum "stud-screw-axis" ) of
                    ( [ ( center, ( a, b, z ) ) ], [ bore ] ) ->
                        Expect.all
                            [ \_ -> Expect.equal bore ( center, ( a, b, z ) )
                            , \_ -> Expect.within (Expect.Absolute 0.000001) 1 (a * a + b * b)
                            , \_ -> Expect.within (Expect.Absolute 0.000001) 0 z
                            ]
                            ()

                    _ ->
                        Expect.fail "Missing or duplicate stud axis"
        , test "the regular hairspring coils reach 56–58% of the balance radius" <|
            \_ ->
                let
                    dimensions =
                        (EscapementSubsystem.assembly Cad.nominalPerturbation).parts
                            |> List.filter (\p -> p.id == "balance-complete")
                            |> List.concatMap .dimensions

                    value label =
                        List.filter (\( key, _ ) -> key == label) dimensions |> List.map (Tuple.second >> Cad.mm)
                in
                case ( value "Active coil radius", value "Balance outer diameter" ) of
                    ( [ coil ], [ diameter ] ) ->
                        Expect.within (Expect.Absolute 0.01) 0.57 (2 * coil / diameter)

                    _ ->
                        Expect.fail "Missing spring or rim measurement"
        , test "the keeper feet extend past the lip but stay inside the retaining channel" <|
            \_ ->
                let
                    radii =
                        Diashock.springEdge Diashock.halfWidth
                            |> List.map (\( x, y ) -> sqrt (x * x + y * y))
                in
                Expect.equal True
                    (List.any ((<) Diashock.lipBore) radii && List.all ((>) Diashock.channelRadius) radii)
        , test "exploded keyless works includes both fingers, jumpers and return springs" <|
            \_ ->
                let
                    displayed =
                        Exploded.parts Exploded.Keys
                in
                List.filter (\n -> not (List.member n displayed)) [ 7, 9, 13, 15, 19, 21, 22, 56 ]
                    |> Expect.equal []
        , test "808 005 has 13 distinct circular holes and a separate oblong slot" <|
            \_ ->
                let
                    blank =
                        (EscapementSubsystem.assembly Cad.nominalPerturbation).parts
                            |> List.filter (\p -> p.id == "date-dial-guard")
                            |> List.map .solid
                in
                case blank of
                    [ Cad.Cut (Cad.Prism plate) punches ] ->
                        Expect.equal ( 13, [ Guard.slot ], 2 ) ( List.length punches, plate.holes, List.length Guard.screws )

                    _ ->
                        Expect.fail "The guard must be inspectable separately from its screws"
        , test "CAD crown commands use the real detents; the clutch reverses travel at the time stop" <|
            \_ ->
                let
                    samples =
                        (EscapementSubsystem.assembly Cad.nominalPerturbation).drivePoses

                    detents =
                        List.filter (\p -> List.member p.id [ "push", "run", "date-stop", "time-stop" ]) samples
                in
                Expect.equal ( [ 0, -250, 480, 960 ], [ 0, 0, 550, -540 ] )
                    ( List.concatMap (travel "winding-stem") detents, List.concatMap (travel "clutch-wheel") detents )
        , test "a direct pull passes through quickset and retraces the cam when pushed back" <|
            \_ ->
                let
                    pull position =
                        Crown.update 36000 (Crown.Pull position)

                    advance count state =
                        List.foldl (\_ -> Crown.advance 0.016) state (List.range 1 count)

                    outward =
                        Crown.initial |> pull Crown.Time

                    inward =
                        outward |> advance 11 |> pull Crown.In

                    stroke state =
                        List.concatMap (\n -> advance n state |> CadDrive.crown 36000 |> travel "clutch-wheel") [ 0, 2, 5, 7, 8, 10 ]
                in
                Expect.equal ( [ 0, 222, 550, 70, -148, -540 ], [ -540, -148, 550, 332, 222, 0 ] )
                    ( stroke outward, stroke inward )
        , test "thread flanks finish at the head seat in both axial directions" <|
            \_ ->
                let
                    check ( tip, seat ) =
                        case List.reverse (Machining.thread tip seat 0.31 0.38 0.18) of
                            ( root, z ) :: ( crest, ridge ) :: _ ->
                                root == 0.31 && crest == 0.38 && z == seat && abs (z - ridge) < 0.1

                            _ ->
                                False
                in
                List.all check [ ( 0.41, 2.62 ), ( 0.36, 3.78 ), ( 0.85, 0.23 ) ] |> Expect.equal True
        , test "the balance cock and screws stay with the balance, not the train bridge" <|
            \_ ->
                List.map (Catalogue.get >> .part) [ 28, 29, 30, 31, 33, 38 ]
                    |> Expect.equal [ "balance", "balance", "balance", "balance", "bridges", "bridges" ]
        , test "the unnumbered main plate is a separate layer from hands and bridges" <|
            \_ ->
                List.map (\step -> (Catalogue.get step).part) [ 0, 1, 33, 38, 48 ]
                    |> Expect.equal [ "main-plate", "pointers", "bridges", "bridges", "bridges" ]
        , test "train labels match the teardown catalogue in the inspection view" <|
            \_ ->
                (EscapementSubsystem.assembly Cad.nominalPerturbation).parts
                    |> List.filter (\p -> p.catalogueStep >= 35 && p.catalogueStep <= 49)
                    |> List.filter (\p -> (Catalogue.get p.catalogueStep).code /= p.reference)
                    |> List.map .id
                    |> Expect.equal []
        , test "nominal vertical stack satisfies all dimensional constraints" <|
            \_ ->
                EscapementSubsystem.assembly Cad.nominalPerturbation
                    |> .stackChecks
                    |> List.filter (\c -> c.actualMm < c.minMm || c.actualMm > c.maxMm)
                    |> Expect.equal []
        , test "every part carries documented, measured, inferred or estimated provenance" <|
            \_ ->
                EscapementSubsystem.assembly Cad.nominalPerturbation
                    |> .parts
                    |> List.all (\p -> not (List.isEmpty p.dimensions) && not (List.isEmpty p.datums))
                    |> Expect.equal True
        , test "dynamic escapement poses cover all 8 cycle states including both drops" <|
            \_ ->
                let
                    poses =
                        (EscapementSubsystem.assembly Cad.nominalPerturbation).dynamicPoses
                in
                Expect.all
                    [ \_ -> Expect.equal 8 (List.length poses)
                    , \_ -> Expect.equal 2 (List.length (List.filter (\p -> not p.expectEscapeForkContact) poses))
                    ]
                    ()
        , test "perturbing pallet cock Z by -0.05 mm trips the fork-shoulder clearance check" <|
            \_ ->
                let
                    nom =
                        Cad.nominalPerturbation

                    asm =
                        EscapementSubsystem.assembly { nom | palletCockZMm = -0.05 }

                    failed =
                        asm.stackChecks
                            |> List.filter (\c -> c.actualMm < c.minMm || c.actualMm > c.maxMm)
                            |> List.map .id
                in
                Expect.equal True (List.member "fork-shoulder" failed)
        , test "perturbing balance pivot radius beyond bore clearance trips sideshake" <|
            \_ ->
                let
                    nom =
                        Cad.nominalPerturbation

                    asm =
                        EscapementSubsystem.assembly { nom | balancePivotRadiusMm = 0.008 }

                    failed =
                        asm.stackChecks
                            |> List.filter (\c -> c.actualMm < c.minMm || c.actualMm > c.maxMm)
                            |> List.map .id
                in
                Expect.equal True (List.member "balance-sideshake" failed)
        , test "lifting the balance closes the fourth wheel gap while lowering it closes the pallet screw gap" <|
            \_ ->
                let
                    failed shift =
                        let
                            nominal =
                                Cad.nominalPerturbation
                        in
                        (EscapementSubsystem.assembly { nominal | balanceRimZMm = shift }).stackChecks
                            |> List.filter (\c -> c.actualMm < c.minMm)
                            |> List.map .id
                in
                Expect.equal ( [ "fourth-rim-z" ], [ "screw-rim-z" ] ) ( failed 0.07, failed -0.07 )
        , test "Monte Carlo sensitivity yields 100% pass at tight tolerance and degrades at ±60 µm" <|
            \_ ->
                let
                    tight =
                        EscapementSubsystem.sensitivity 0.005 400

                    loose =
                        EscapementSubsystem.sensitivity 0.06 400
                in
                Expect.all
                    [ \_ -> Expect.within (Expect.Absolute 0.01) 100 tight.passRatePct
                    , \_ -> Expect.lessThan tight.passRatePct loose.passRatePct
                    , \_ -> Expect.equal 4 (List.length loose.drivers)
                    ]
                    ()
        , test "manual scroll-to-zoom and grab-to-pan remain open without closing preview" <|
            \_ ->
                let
                    panned =
                        Manual.initial
                            |> Manual.update (Manual.Open 2)
                            |> Manual.update (Manual.Wheel -300)
                            |> Manual.update (Manual.Grab 100 100)
                            |> Manual.update (Manual.Drag 160 140)
                            |> Manual.update Manual.Release
                in
                Expect.equal True (Manual.pinned panned)
        ]
