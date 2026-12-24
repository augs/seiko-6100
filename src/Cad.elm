module Cad exposing
    ( Assembly
    , CrownState(..)
    , Datum(..)
    , Dimension(..)
    , DrivePose
    , DynamicPose
    , InterfaceKind(..)
    , JointMotion
    , LevelStatus(..)
    , Material(..)
    , MatingRule
    , Measure(..)
    , MeasuredCheck
    , Part
    , Perturbation
    , SensitivityReport
    , Solid(..)
    , Source(..)
    , StackCheck
    , VerificationReport
    , decodeReport
    , encodeAssembly
    , encodeDrivePose
    , materialName
    , mm
    , nominalPerturbation
    , provenanceKind
    , provenanceSource
    )

import Json.Decode as D
import Json.Encode as E


type Source
    = ServiceManual Int String
    | TeardownPhoto String
    | PublishedSpec String


type Dimension
    = Documented Float Source
    | Measured Float Float Source
    | Inferred Float String
    | Estimated Float String


mm : Dimension -> Float
mm dim =
    case dim of
        Documented v _ ->
            v

        Measured v _ _ ->
            v

        Inferred v _ ->
            v

        Estimated v _ ->
            v


provenanceKind : Dimension -> String
provenanceKind dim =
    case dim of
        Documented _ _ ->
            "Documented"

        Measured _ _ _ ->
            "Measured"

        Inferred _ _ ->
            "Inferred"

        Estimated _ _ ->
            "Estimated"


sourceText : Source -> String
sourceText src =
    case src of
        ServiceManual page note ->
            "Seiko 61A / 6100A technical guide p. " ++ String.fromInt page ++ " · " ++ note

        TeardownPhoto note ->
            "Teardown photo · " ++ note

        PublishedSpec note ->
            "Published spec · " ++ note


provenanceSource : Dimension -> String
provenanceSource dim =
    case dim of
        Documented _ src ->
            sourceText src

        Measured _ tol src ->
            "±" ++ String.fromFloat tol ++ " mm · " ++ sourceText src

        Inferred _ constraint ->
            constraint

        Estimated _ note ->
            note


type Material
    = HardenedSteel
    | NickelSilver
    | GlucydurBrass
    | SyntheticRuby
    | NivaroxAlloy
    | Brass
    | Rubber


materialName : Material -> String
materialName mat =
    case mat of
        HardenedSteel ->
            "Hardened steel"

        NickelSilver ->
            "Nickel silver"

        GlucydurBrass ->
            "Glucydur"

        SyntheticRuby ->
            "Synthetic ruby"

        NivaroxAlloy ->
            "Nivarox alloy"

        Brass ->
            "Horological brass"

        Rubber ->
            "Black rubber"


densityGcm3 : Material -> Float
densityGcm3 mat =
    case mat of
        HardenedSteel ->
            7.85

        NickelSilver ->
            8.7

        GlucydurBrass ->
            8.25

        SyntheticRuby ->
            3.98

        NivaroxAlloy ->
            8.1

        Brass ->
            8.5

        Rubber ->
            1.2


type Datum
    = Axis String ( Float, Float, Float ) ( Float, Float, Float )
    | Plane String Float
    | PointDatum String ( Float, Float, Float )


type InterfaceKind
    = RunningClearance { minMm : Float, maxMm : Float }
    | SlidingContact
    | IntermittentContact
    | FixedJoint
    | MustNotTouch { minClearanceMm : Float }


type alias MatingRule =
    { partA : String
    , partB : String
    , kind : InterfaceKind
    , description : String
    }


type alias StackCheck =
    { id : String
    , name : String
    , actualMm : Float
    , minMm : Float
    , maxMm : Float
    , provenance : String
    , note : String
    }


{-| A dimension Open CASCADE measures on the built solids, so it cannot drift
from the geometry it describes.
-}
type Measure
    = Gap String String
    | Floor String
    | CasingHeight


type alias MeasuredCheck =
    { id : String
    , name : String
    , measure : Measure
    , minMm : Float
    , maxMm : Float
    , provenance : String
    , note : String
    }


type alias DynamicPose =
    { id : String
    , name : String
    , phase : String
    , balanceRad : Float
    , forkRad : Float
    , escapeRad : Float
    , expectEscapeForkContact : Bool
    , expectForkBalanceContact : Bool
    }


type Solid
    = Prism
        { outline : List ( Float, Float )
        , holes : List (List ( Float, Float ))
        , zMin : Float
        , height : Float
        }
    | Cylinder
        { x : Float
        , y : Float
        , zMin : Float
        , radius : Float
        , height : Float
        , bore : Float
        }
    | Revolve
        { profile : List ( Float, Float )
        , x : Float
        , y : Float
        , z : Float
        }
    | Ribbon { outer : List ( Float, Float ), inner : List ( Float, Float ), zMin : Float, height : Float }
    | AlongX Float Solid
    | TurnedX { profile : List ( Float, Float ), z : Float }
    | Fuse (List Solid)
    | Cut Solid (List Solid)
    | Transform
        { x : Float
        , y : Float
        , z : Float
        , rz : Float
        , solid : Solid
        }
    | Paint Int Solid
    | Member Int String Solid


type alias Part =
    { id : String
    , reference : String
    , name : String
    , catalogueStep : Int
    , material : Material
    , solid : Solid
    , datums : List Datum
    , dimensions : List ( String, Dimension )
    , color : Int
    , pivotX : Float
    , pivotY : Float
    }


type CrownState
    = PushDay
    | RunPos
    | QuickDate
    | SetTime


type alias Perturbation =
    { palletCockZMm : Float
    , escapeWheelZMm : Float
    , balancePivotRadiusMm : Float
    , balanceRimZMm : Float
    }


nominalPerturbation : Perturbation
nominalPerturbation =
    { palletCockZMm = 0
    , escapeWheelZMm = 0
    , balancePivotRadiusMm = 0
    , balanceRimZMm = 0
    }


type alias JointMotion =
    { id : String
    , axis : ( Float, Float, Float )
    , axisZ : Float
    , translation : ( Float, Float, Float )
    , radians : Float
    }


type alias DrivePose =
    { id : String, motions : List JointMotion }


type alias Assembly =
    { name : String
    , maxHeightMm : Float
    , parts : List Part
    , rules : List MatingRule
    , stackChecks : List StackCheck
    , measuredChecks : List MeasuredCheck
    , dynamicPoses : List DynamicPose
    , drivePoses : List DrivePose
    , behaviorChecks : List ( String, Bool )
    , oscillatorSustained : Bool
    , steadyAmplitudeDeg : Float
    }



-- ENCODING


encodePoint2 : ( Float, Float ) -> E.Value
encodePoint2 ( x, y ) =
    E.list E.float [ x, y ]


encodePoint3 : ( Float, Float, Float ) -> E.Value
encodePoint3 ( x, y, z ) =
    E.list E.float [ x, y, z ]


encodeSolid : Solid -> E.Value
encodeSolid solid =
    case solid of
        Prism p ->
            E.object
                [ ( "op", E.string "prism" )
                , ( "outline", E.list encodePoint2 p.outline )
                , ( "holes", E.list (E.list encodePoint2) p.holes )
                , ( "zMin", E.float p.zMin )
                , ( "height", E.float p.height )
                ]

        Cylinder c ->
            E.object
                [ ( "op", E.string "cylinder" )
                , ( "x", E.float c.x )
                , ( "y", E.float c.y )
                , ( "zMin", E.float c.zMin )
                , ( "radius", E.float c.radius )
                , ( "height", E.float c.height )
                , ( "bore", E.float c.bore )
                ]

        Revolve r ->
            E.object
                [ ( "op", E.string "revolve" )
                , ( "profile", E.list encodePoint2 r.profile )
                , ( "x", E.float r.x )
                , ( "y", E.float r.y )
                , ( "z", E.float r.z )
                ]

        Ribbon r ->
            E.object [ ( "op", E.string "ribbon" ), ( "outer", E.list encodePoint2 r.outer ), ( "inner", E.list encodePoint2 r.inner ), ( "zMin", E.float r.zMin ), ( "height", E.float r.height ) ]

        AlongX z section ->
            E.object [ ( "op", E.string "along-x" ), ( "z", E.float z ), ( "solid", encodeSolid section ) ]

        TurnedX r ->
            E.object
                [ ( "op", E.string "revolve" )
                , ( "axis", E.string "x" )
                , ( "profile", E.list encodePoint2 r.profile )
                , ( "x", E.float 0 )
                , ( "y", E.float 0 )
                , ( "z", E.float r.z )
                ]

        Fuse items ->
            E.object
                [ ( "op", E.string "fuse" )
                , ( "items", E.list encodeSolid items )
                ]

        Cut base tools ->
            E.object
                [ ( "op", E.string "cut" )
                , ( "base", encodeSolid base )
                , ( "tools", E.list encodeSolid tools )
                ]

        Transform t ->
            E.object
                [ ( "op", E.string "transform" )
                , ( "x", E.float t.x )
                , ( "y", E.float t.y )
                , ( "z", E.float t.z )
                , ( "rz", E.float t.rz )
                , ( "solid", encodeSolid t.solid )
                ]

        Member step role inner ->
            E.object [ ( "op", E.string "member" ), ( "step", E.int step ), ( "role", E.string role ), ( "solid", encodeSolid inner ) ]

        Paint color inner ->
            E.object
                [ ( "op", E.string "paint" )
                , ( "color", E.int color )
                , ( "solid", encodeSolid inner )
                ]


encodeInterfaceKind : InterfaceKind -> E.Value
encodeInterfaceKind kind =
    case kind of
        RunningClearance r ->
            E.object [ ( "type", E.string "running-clearance" ), ( "minMm", E.float r.minMm ), ( "maxMm", E.float r.maxMm ) ]

        SlidingContact ->
            E.object [ ( "type", E.string "sliding-contact" ) ]

        IntermittentContact ->
            E.object [ ( "type", E.string "intermittent-contact" ) ]

        FixedJoint ->
            E.object [ ( "type", E.string "fixed-joint" ) ]

        MustNotTouch c ->
            E.object [ ( "type", E.string "must-not-touch" ), ( "minClearanceMm", E.float c.minClearanceMm ) ]


encodeDatum : Datum -> E.Value
encodeDatum d =
    case d of
        Axis name origin dir ->
            E.object [ ( "kind", E.string "axis" ), ( "name", E.string name ), ( "origin", encodePoint3 origin ), ( "direction", encodePoint3 dir ) ]

        Plane name z ->
            E.object [ ( "kind", E.string "plane" ), ( "name", E.string name ), ( "z", E.float z ) ]

        PointDatum name pos ->
            E.object [ ( "kind", E.string "point" ), ( "name", E.string name ), ( "position", encodePoint3 pos ) ]


encodePart : Part -> E.Value
encodePart p =
    E.object
        [ ( "id", E.string p.id )
        , ( "reference", E.string p.reference )
        , ( "name", E.string p.name )
        , ( "catalogueStep", E.int p.catalogueStep )
        , ( "material", E.string (materialName p.material) )
        , ( "densityGcm3", E.float (densityGcm3 p.material) )
        , ( "color", E.int p.color )
        , ( "pivotX", E.float p.pivotX )
        , ( "pivotY", E.float p.pivotY )
        , ( "solid", encodeSolid p.solid )
        , ( "datums", E.list encodeDatum p.datums )
        , ( "dimensions"
          , E.list
                (\( label, dim ) ->
                    E.object
                        [ ( "name", E.string label )
                        , ( "mm", E.float (mm dim) )
                        , ( "kind", E.string (provenanceKind dim) )
                        , ( "source", E.string (provenanceSource dim) )
                        ]
                )
                p.dimensions
          )
        ]


encodeRule : MatingRule -> E.Value
encodeRule r =
    E.object
        [ ( "partA", E.string r.partA )
        , ( "partB", E.string r.partB )
        , ( "kind", encodeInterfaceKind r.kind )
        , ( "description", E.string r.description )
        ]


encodeStackCheck : StackCheck -> E.Value
encodeStackCheck c =
    E.object
        [ ( "id", E.string c.id )
        , ( "name", E.string c.name )
        , ( "actualMm", E.float c.actualMm )
        , ( "minMm", E.float c.minMm )
        , ( "maxMm", E.float c.maxMm )
        , ( "provenance", E.string c.provenance )
        , ( "note", E.string c.note )
        ]


encodeMeasuredCheck : MeasuredCheck -> E.Value
encodeMeasuredCheck c =
    let
        measure =
            case c.measure of
                Gap a b ->
                    E.object [ ( "gap", E.list E.string [ a, b ] ) ]

                Floor part ->
                    E.object [ ( "floor", E.string part ) ]

                CasingHeight ->
                    E.object [ ( "casingHeight", E.bool True ) ]
    in
    E.object
        [ ( "id", E.string c.id )
        , ( "name", E.string c.name )
        , ( "measure", measure )
        , ( "minMm", E.float c.minMm )
        , ( "maxMm", E.float c.maxMm )
        , ( "provenance", E.string c.provenance )
        , ( "note", E.string c.note )
        ]


encodePose : DynamicPose -> E.Value
encodePose p =
    E.object
        [ ( "id", E.string p.id )
        , ( "name", E.string p.name )
        , ( "phase", E.string p.phase )
        , ( "balanceRad", E.float p.balanceRad )
        , ( "forkRad", E.float p.forkRad )
        , ( "escapeRad", E.float p.escapeRad )
        , ( "expectEscapeForkContact", E.bool p.expectEscapeForkContact )
        , ( "expectForkBalanceContact", E.bool p.expectForkBalanceContact )
        ]


encodeDrivePose : DrivePose -> E.Value
encodeDrivePose pose =
    let
        joint j =
            ( j.id
            , E.object
                [ ( "axis", encodePoint3 j.axis )
                , ( "axisZ", E.float j.axisZ )
                , ( "translation", encodePoint3 j.translation )
                , ( "radians", E.float j.radians )
                ]
            )
    in
    E.object [ ( "id", E.string pose.id ), ( "motions", E.object (List.map joint pose.motions) ) ]


encodeAssembly : Assembly -> E.Value
encodeAssembly a =
    E.object
        [ ( "name", E.string a.name )
        , ( "maxHeightMm", E.float a.maxHeightMm )
        , ( "parts", E.list encodePart a.parts )
        , ( "rules", E.list encodeRule a.rules )
        , ( "stackChecks", E.list encodeStackCheck a.stackChecks )
        , ( "measuredChecks", E.list encodeMeasuredCheck a.measuredChecks )
        , ( "dynamicPoses", E.list encodePose a.dynamicPoses )
        , ( "drivePoses", E.list encodeDrivePose a.drivePoses )
        , ( "behaviorChecks", E.object (List.map (Tuple.mapSecond E.bool) a.behaviorChecks) )
        , ( "oscillatorSustained", E.bool a.oscillatorSustained )
        , ( "steadyAmplitudeDeg", E.float a.steadyAmplitudeDeg )
        ]



-- VERIFICATION REPORT TYPES & DECODERS


type LevelStatus
    = Pass
    | Fail
    | Unknown


type alias LevelSummary =
    { level : Int
    , name : String
    , status : LevelStatus
    , detail : String
    }


type alias PartReport =
    { id : String
    , valid : Bool
    , volumeMm3 : Float
    , massMg : Float
    , zMinMm : Float
    , zMaxMm : Float
    , faceCount : Int
    }


type alias PairReport =
    { partA : String
    , partB : String
    , refA : String
    , refB : String
    , ruleType : String
    , description : String
    , status : LevelStatus
    , minDistanceMm : Float
    , overlapVolumeMm3 : Float
    , overlapDepthMm : Float
    }


type alias StackReport =
    { name : String
    , actualMm : Float
    , minMm : Float
    , maxMm : Float
    , status : LevelStatus
    , provenance : String
    , note : String
    }


type alias PoseReport =
    { name : String
    , phase : String
    , status : LevelStatus
    , note : String
    }


type alias VerificationReport =
    { levels : List LevelSummary
    , parts : List PartReport
    , pairs : List PairReport
    , stack : List StackReport
    , poses : List PoseReport
    }


type alias SensitivityDriver =
    { parameter : String
    , failureSharePct : Float
    }


type alias SensitivityReport =
    { trials : Int
    , passRatePct : Float
    , minSideshakeMm : Float
    , minBridgeClearanceMm : Float
    , drivers : List SensitivityDriver
    }


decodeStatus : D.Decoder LevelStatus
decodeStatus =
    D.string
        |> D.map
            (\s ->
                case s of
                    "pass" ->
                        Pass

                    "fail" ->
                        Fail

                    _ ->
                        Unknown
            )


decodeLevel : D.Decoder LevelSummary
decodeLevel =
    D.map4 LevelSummary
        (D.field "level" D.int)
        (D.field "name" D.string)
        (D.field "status" decodeStatus)
        (D.field "detail" D.string)


decodePartReport : D.Decoder PartReport
decodePartReport =
    D.succeed PartReport
        |> andMap (D.field "id" D.string)
        |> andMap (D.field "valid" D.bool)
        |> andMap (D.field "volumeMm3" D.float)
        |> andMap (D.field "massMg" D.float)
        |> andMap (D.field "zMinMm" D.float)
        |> andMap (D.field "zMaxMm" D.float)
        |> andMap (D.field "faceCount" D.int)


decodePairReport : D.Decoder PairReport
decodePairReport =
    D.succeed PairReport
        |> andMap (D.field "partA" D.string)
        |> andMap (D.field "partB" D.string)
        |> andMap (D.field "refA" D.string)
        |> andMap (D.field "refB" D.string)
        |> andMap (D.field "ruleType" D.string)
        |> andMap (D.field "description" D.string)
        |> andMap (D.field "status" decodeStatus)
        |> andMap (D.field "minDistanceMm" D.float)
        |> andMap (D.field "overlapVolumeMm3" D.float)
        |> andMap (D.field "overlapDepthMm" D.float)


decodeStackReport : D.Decoder StackReport
decodeStackReport =
    D.succeed StackReport
        |> andMap (D.field "name" D.string)
        |> andMap (D.field "actualMm" D.float)
        |> andMap (D.field "minMm" D.float)
        |> andMap (D.field "maxMm" D.float)
        |> andMap (D.field "status" decodeStatus)
        |> andMap (D.field "provenance" D.string)
        |> andMap (D.field "note" D.string)


decodePoseReport : D.Decoder PoseReport
decodePoseReport =
    D.succeed PoseReport
        |> andMap (D.field "name" D.string)
        |> andMap (D.field "phase" D.string)
        |> andMap (D.field "status" decodeStatus)
        |> andMap (D.field "note" D.string)


andMap : D.Decoder a -> D.Decoder (a -> b) -> D.Decoder b
andMap =
    D.map2 (|>)


decodeReport : D.Decoder VerificationReport
decodeReport =
    D.succeed VerificationReport
        |> andMap (D.field "levels" (D.list decodeLevel))
        |> andMap (D.field "parts" (D.list decodePartReport))
        |> andMap (D.field "pairs" (D.list decodePairReport))
        |> andMap (D.field "stack" (D.list decodeStackReport))
        |> andMap (D.field "poses" (D.list decodePoseReport))
