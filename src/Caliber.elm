module Caliber exposing
    ( Capabilities
    , DriveKind(..)
    , PartGroup
    , Spec
    , WindingKind(..)
    , all
    , byId
    , catalogueGet
    , catalogueNumbers
    , citizenA710G
    , default
    , driveSummary
    , nextStep
    , prevStep
    , seiko6100A
    , seiko6106A
    , seiko8F56A
    )

{-| Reusable multi-caliber movement registry.

Designed to accommodate mechanical (manual-wind and automatic) as well as
quartz/solar-quartz calibers (such as Seiko 8F56A HAQ Perpetual Calendar GMT
and Citizen Eco-Drive A710G) under one unified 3D viewer, Open CASCADE CAD
bundle loader, and interactive Disassembly / Lubrication / Reassembly studio.

-}

import Cad
import CadScene
import Caliber6106A
import CaliberCitizenA710
import CaliberSeiko8F56
import Catalogue
import Disassembly
import Geometry exposing (Node)
import Json.Encode as E
import Lubrication
import Profile exposing (Profile)
import Reassembly


type WindingKind
    = ManualWind
    | AutomaticMagicLever
    | AutomaticReversing


type DriveKind
    = Mechanical
        { winding : WindingKind
        , shock : String
        , hacking : Bool
        }
    | Quartz
        { freqHz : Int
        , powerSource : String
        , stepIntervalSec : Float
        }


type alias Capabilities =
    { hasEscapementBench : Bool
    , hasGearMeshing : Bool
    , hasCadVerify : Bool
    , hasAutoWinding : Bool
    , hasDayDate : Bool
    , hasHacking : Bool
    , isQuartz : Bool
    }


type alias PartGroup =
    { id : String
    , icon : String
    , name : String
    , page : Int
    , detail : String
    }


type alias Spec =
    { id : String
    , brand : String
    , code : String
    , subtitle : String
    , badge : String
    , drive : DriveKind
    , profile : Profile
    , capabilities : Capabilities
    , bundleBase : String
    , parts : List PartGroup
    , dialOrder : List String
    , backOrder : List String
    , catalogue : List Catalogue.Entry
    , disassemblyPhases : List Disassembly.Phase
    , disassemblySteps : List Disassembly.Step
    , reassemblyPhases : List Reassembly.Phase
    , reassemblySteps : List Reassembly.Step
    , lubricationPoints : List Lubrication.Spot
    , cadLayers : List ( Int, Float, List Node )
    , cadAssembly : Cad.Assembly
    , cadAssemblyJson : E.Value
    , pigment : Int -> Int
    }


pigment6100A : Int -> Int
pigment6100A n =
    if List.member n [ 1, 6, 8, 10, 18, 20, 26, 28, 30, 32, 35, 37, 47, 50 ] then
        0x00797D84

    else if List.member n [ 31, 5, 9, 17, 51 ] then
        0x00C788CE

    else if List.member n [ 46, 24, 13, 41, 52 ] then
        0x0056C1B4

    else if List.member n [ 34, 40, 23, 16, 53 ] then
        0x00529EE3

    else if List.member n [ 44, 42, 15, 21 ] then
        0x00DC6058

    else if List.member n [ 49, 36, 14, 56, 27 ] then
        0x00E6BB4F

    else if List.member n [ 45, 43, 7, 22 ] then
        0x0097BD54

    else
        0x00CACACB


seiko6100A : Spec
seiko6100A =
    let
        p =
            Profile.reference
    in
    { id = "seiko-6100a"
    , brand = "SEIKO"
    , code = "6100A"
    , subtitle = "Basic Calibre 61A · Manual-Wind Time-Only · Skyliner"
    , badge = "Manual · 21J"
    , drive =
        Mechanical
            { winding = ManualWind
            , shock = "Diashock + 4× Diafix"
            , hacking = False
            }
    , profile = p
    , capabilities =
        { hasEscapementBench = True
        , hasGearMeshing = True
        , hasCadVerify = True
        , hasAutoWinding = False
        , hasDayDate = False
        , hasHacking = False
        , isQuartz = False
        }
    , bundleBase = "./cad-nominal"
    , parts =
        [ PartGroup "all" "Boxes" "Full movement" 1 ""
        , PartGroup "pointers" "Watch" "Hands" 2 "Faceted baton hour and minute hands with cream lume, plus sweep seconds hand pressed directly onto the fourth wheel arbor."
        , PartGroup "dial" "CircleDot" "Dial" 2 "Skyliner 6100-8000 time-only dial with raised Seiko wordmark, applied baton indices at all 12 hours, Suwa Seikosha mark, and brazed dial feet."
        , PartGroup "stem" "SlidersHorizontal" "Keyless & motion works" 2 "Two-position manual-wind keyless works and motion works: crown in winds the barrel via the 34T crown wheel and 52T ratchet; click 1 sets the hands while sweep seconds keeps running."
        , PartGroup "main-plate" "CircleDot" "Main plate" 3 "The foundation of the movement, with machined recesses, locating pins and lower jewel bearings."
        , PartGroup "bridges" "Layers" "Bridges" 3 "The barrel/train bridge (111 614), center wheel bridge (122 612), and pallet cock (161 805) support the upper pivots."
        , PartGroup "escape" "GitFork" "Escapement" 3 "The jewelled pallet fork (301 611) alternately locks and impulses the 15-tooth club escape wheel (251 613) six times per second."
        , PartGroup "balance" "Aperture" "Balance complete" 3 ("The wheel, hairspring, regulator and balance cock (171 524) lift together. The spiral hairspring returns the balance toward center, giving " ++ String.fromFloat (toFloat p.rate / 7200) ++ " oscillations per second.")
        , PartGroup "train" "Cog" "Gear train" 3 "Center wheel (224 613, 1 rev/h), third wheel (231 617), and sweep fourth wheel (241 613, 1 rev/min) transmit barrel torque to the escapement."
        , PartGroup "barrel" "Disc3" "Mainspring barrel" 3 "Complete barrel (205 617) housing the manual-wind fixed-end mainspring, 52T ratchet wheel (285 613), and click spring (382 612)."
        ]
    , dialOrder = [ "all", "pointers", "dial", "stem", "main-plate" ]
    , backOrder = [ "all", "bridges", "balance", "barrel", "train", "escape", "main-plate" ]
    , catalogue = Catalogue.entries
    , disassemblyPhases = Disassembly.phases
    , disassemblySteps = Disassembly.allSteps
    , reassemblyPhases = Reassembly.phases
    , reassemblySteps = Reassembly.allSteps
    , lubricationPoints = Lubrication.spots
    , cadLayers = CadScene.layers
    , cadAssembly = CadScene.nominal
    , cadAssemblyJson = CadScene.assembly
    , pigment = pigment6100A
    }


seiko6106A : Spec
seiko6106A =
    let
        p =
            Profile "Seiko 6106A" 27.0 5.15 21600 25
    in
    { id = "seiko-6106a"
    , brand = "SEIKO"
    , code = "6106A"
    , subtitle = "Seiko Five Deluxe · Automatic Magic Lever · Day/Date · Hacking"
    , badge = "Auto · 25J · Day/Date"
    , drive =
        Mechanical
            { winding = AutomaticMagicLever
            , shock = "Diashock"
            , hacking = True
            }
    , profile = p
    , capabilities =
        { hasEscapementBench = True
        , hasGearMeshing = True
        , hasCadVerify = True
        , hasAutoWinding = True
        , hasDayDate = True
        , hasHacking = True
        , isQuartz = False
        }
    , bundleBase = "./calibers/seiko-6106a/cad-nominal"
    , parts =
        [ PartGroup "all" "Boxes" "Full movement" 1 ""
        , PartGroup "pointers" "Watch" "Hands" 2 "Hour, minute, and sweep second hands with balance hacking at crown click 2."
        , PartGroup "dial" "CircleDot" "Dial" 2 "Seiko Five Deluxe dial with day/date aperture and holding ring (884 611)."
        , PartGroup "calendar" "CalendarDays" "Day & date calendar" 2 "Push-crown instant date corrector (880 610), date driving wheel & day finger (802 610 / 868 610), numbered date dial (801 610), guard (808 610), and English day star disk (870 610)."
        , PartGroup "stem" "SlidersHorizontal" "Keyless & motion works" 2 "Push-crown date quickset, minute wheel bridge (387 611), setting wheel (281 611), and hacking actuation."
        , PartGroup "main-plate" "CircleDot" "Main plate" 3 "Shared 27.00 mm Cal. 61xx main plate with recessed outer date-dial channel and 25-jewel bearings."
        , PartGroup "automatic" "Orbit" "Automatic & Magic Lever" 3 "Oscillating weight (500 613), staked ball-bearing framework (193 612), Magic Lever pawl lever (831 611), transmission wheel (505 611), and holder (839 610)."
        , PartGroup "bridges" "Layers" "Bridges" 3 "Barrel & train-wheel bridge (112 611), center wheel bridge (122 611), and pallet cock (161 805)."
        , PartGroup "escape" "GitFork" "Escapement & hacking" 3 "Jewelled pallet fork (301 611), 15-tooth escape wheel (251 611), and second-setting hacking lever (391 610)."
        , PartGroup "balance" "Aperture" "Balance complete" 3 "Diashock-protected 21,600 vph balance complete (310 611) and balance cock (171 611), halted by 391 610 when setting time."
        , PartGroup "train" "Cog" "Gear train" 3 "Center wheel (224 611), third wheel (231 610), and sweep fourth wheel (241 611)."
        , PartGroup "barrel" "Disc3" "Automatic barrel" 3 "Complete barrel (205 613) with slipping-bridle mainspring (401 615, requires Moebius 8217 barrel wall braking grease), ratchet (285 611), and click (381 611)."
        ]
    , dialOrder = [ "all", "pointers", "dial", "calendar", "stem", "main-plate" ]
    , backOrder = [ "all", "automatic", "bridges", "balance", "barrel", "train", "escape", "main-plate" ]
    , catalogue = Caliber6106A.catalogue
    , disassemblyPhases = Caliber6106A.disassemblyPhases
    , disassemblySteps = Caliber6106A.disassemblySteps
    , reassemblyPhases = Caliber6106A.reassemblyPhases
    , reassemblySteps = Caliber6106A.reassemblySteps
    , lubricationPoints = Caliber6106A.lubricationPoints
    , cadLayers = Caliber6106A.layers
    , cadAssembly = Caliber6106A.assembly
    , cadAssemblyJson = Cad.encodeAssembly Caliber6106A.assembly
    , pigment = Caliber6106A.pigment
    }


citizenA710G : Spec
citizenA710G =
    let
        p =
            Profile "Citizen A710G" 25.6 4.1 3600 9
    in
    { id = "citizen-a710g"
    , brand = "CITIZEN"
    , code = "A710G"
    , subtitle = "Eco-Drive Solar Quartz · 9 Jewels · Dual-Time Jumping Hour · Date"
    , badge = "Eco-Drive · 9J"
    , drive =
        Quartz
            { freqHz = 32768
            , powerSource = "Eco-Drive Solar · MT920 (295-40/56)"
            , stepIntervalSec = 1.0
            }
    , profile = p
    , capabilities =
        { hasEscapementBench = False
        , hasGearMeshing = False
        , hasCadVerify = True
        , hasAutoWinding = False
        , hasDayDate = False
        , hasHacking = True
        , isQuartz = True
        }
    , bundleBase = "./calibers/citizen-a710g/cad-nominal"
    , parts =
        [ PartGroup "all" "Boxes" "Full movement" 1 ""
        , PartGroup "pointers" "Watch" "Hands" 2 "Hour, minute, and 1 Hz stepping sweep second hands; second hand halts at crown click 2."
        , PartGroup "dial" "CircleDot" "Translucent dial" 2 "Light-transmitting Eco-Drive dial with date window feeding solar energy to the 310 photovoltaic cell beneath."
        , PartGroup "solar" "Aperture" "Solar cell (Eco-Drive)" 2 "Photovoltaic solar cell (310), stud pin (107-961), and twin spring contacts (902-248) feeding the MT920 secondary cell."
        , PartGroup "calendar" "CalendarDays" "Date & dual-time jumping hour" 2 "Date dial guard (293-107), date dial (108), jumper (109-63), hour wheel (075-468), and dual-time jumping-hour wheels (087-172/178/179) for click-1 local-hour jumping."
        , PartGroup "stem" "SlidersHorizontal" "Keyless & motion works" 2 "3-position setting stem (065-491, 0.7Ø): run, click 1 independent jumping hour, click 2 time set with electronic hacking; cannon pinion (028-276) and minute train."
        , PartGroup "main-plate" "CircleDot" "Main plate (750-C48)" 3 "25.60 mm Eco-Drive chassis with 9 jewel bearings, MT920 cell pocket, and permalloy stator cavity."
        , PartGroup "power" "Disc3" "MT920 secondary battery" 3 "Rechargeable titanium-lithium secondary cell 295-40 / 295-56 (MT920) over 233-479 insulator — always disconnect first with plastic tweezers."
        , PartGroup "electronics" "Layers" "Circuit block & shield" 3 "720-390 engraved metal shield plate (5× 929-56 screws), 279-B14 electronic circuit unit (32,768 Hz crystal, IC, AC reset pad), and 226-437 perimeter insulating ring."
        , PartGroup "motor" "Orbit" "Lavet stepping motor" 3 "246-173 fine-wire copper coil unit, 190-163 permalloy stator yoke, and 285-188 2-pole magnetic stepping rotor advancing 180° once per second."
        , PartGroup "train" "Cog" "Step-down gear train" 3 "701-C30 nine-jewel train bridge with 4th wheel strap (903-183), minus lead (903-184), and ultra-low-torque fifth (084-72), fourth (023-317), and third (017-153) wheels."
        ]
    , dialOrder = [ "all", "pointers", "dial", "solar", "calendar", "stem", "main-plate" ]
    , backOrder = [ "all", "power", "electronics", "motor", "train", "stem", "main-plate" ]
    , catalogue = CaliberCitizenA710.catalogue
    , disassemblyPhases = CaliberCitizenA710.disassemblyPhases
    , disassemblySteps = CaliberCitizenA710.disassemblySteps
    , reassemblyPhases = CaliberCitizenA710.reassemblyPhases
    , reassemblySteps = CaliberCitizenA710.reassemblySteps
    , lubricationPoints = CaliberCitizenA710.lubricationPoints
    , cadLayers = CaliberCitizenA710.layers
    , cadAssembly = CaliberCitizenA710.assembly
    , cadAssemblyJson = Cad.encodeAssembly CaliberCitizenA710.assembly
    , pigment = CaliberCitizenA710.pigment
    }


seiko8F56A : Spec
seiko8F56A =
    let
        p =
            Profile "Seiko 8F56A" 26.4 4.8 3600 4
    in
    { id = "seiko-8f56a"
    , brand = "SEIKO"
    , code = "8F56A"
    , subtitle = "Perpetual Calendar to 2100 · True GMT · 196,608 Hz HAQ (±20 s/yr)"
    , badge = "HAQ · GMT · Perp"
    , drive =
        Quartz
            { freqHz = 196608
            , powerSource = "BR2412 / CR2412 3V Lithium (~10 yr) · Ultrasonic Cal"
            , stepIntervalSec = 1.0
            }
    , profile = p
    , capabilities =
        { hasEscapementBench = False
        , hasGearMeshing = False
        , hasCadVerify = True
        , hasAutoWinding = False
        , hasDayDate = False
        , hasHacking = True
        , isQuartz = True
        }
    , bundleBase = "./calibers/seiko-8f56a/cad-nominal"
    , parts =
        [ PartGroup "all" "Boxes" "Full movement" 1 ""
        , PartGroup "pointers" "Watch" "Hands (4-hand GMT)" 2 "24-hour GMT, independent jumping local hour, minute, and 1 Hz sweep second hands (second hand pulses in 5 s intervals for leap-year readout)."
        , PartGroup "dial" "CircleDot" "GMT dial & holding ring" 2 "3 o'clock calendar window GMT dial and 0884 166 perimeter holding ring."
        , PartGroup "calendar" "CalendarDays" "Perpetual calendar (to 2100)" 2 "Screwless bayonet date dial guard (0808 127), 0878 356 date dial, 0810 116 date jumper, and 0195 014 calendar plate."
        , PartGroup "gmt" "Clock3" "24-hour GMT & jumping hour" 2 "24-hour clutch (0273 113), hour wheel with side lube hole (0273 114), 1019 114 24H wheel, 0802 116 date driver, and 0168 011/013/014 Click-1 jumping-hour correctors."
        , PartGroup "ultrasonic" "Aperture" "Ultrasonic piezo motor" 3 "Dry piezoelectric ultrasonic stator unit (4234 115) and 4062 117 ultrasonic rotor with plastic pinion driving the perpetual calendar."
        , PartGroup "power" "Disc3" "BR2412 / CR2412 3V battery" 3 "Full-width Ø24.5 × 1.2 mm 3.0 V lithium cell (~10-year life) with white crown-arrow insulator — pull crown to Click 1 and remove first."
        , PartGroup "electronics" "Layers" "196,608 Hz HAQ circuit & cover" 3 "4461 026 cover (4 hooks), 4003 091 196 kHz circuit block (AC / Ø / Y / M / D pads, ±20 s/yr), and 4281 115 / 119 contact springs."
        , PartGroup "motor" "Orbit" "Step motor (1 Hz time)" 3 "4002 115 coil block (3.6–4.0 kΩ), 4239 115 permalloy stator, and 4146 116 2-pole magnetic rotor."
        , PartGroup "train" "Cog" "Step-down gear train" 3 "0125 254 four-jewel train bridge, fifth (0701 116), fourth (0241 167), third (0231 116), and center (0221 122) wheels."
        , PartGroup "stem" "SlidersHorizontal" "Keyless & hacking lever" 3 "0351 196 stem, 0282 117 clutch, 0383 116 setting lever, 0384 116 yoke, 0388 116 guard, and 0391 115 train wheel setting lever."
        , PartGroup "main-plate" "CircleDot" "Main plate (0100 138)" 3 "Ø26.4 × 25.6 mm (24.8 mm casing) 4-jewel chassis — service on S-680 holder to protect gold screw pins."
        ]
    , dialOrder = [ "all", "pointers", "dial", "calendar", "gmt", "ultrasonic", "main-plate" ]
    , backOrder = [ "all", "power", "electronics", "motor", "train", "stem", "ultrasonic", "main-plate" ]
    , catalogue = CaliberSeiko8F56.catalogue
    , disassemblyPhases = CaliberSeiko8F56.disassemblyPhases
    , disassemblySteps = CaliberSeiko8F56.disassemblySteps
    , reassemblyPhases = CaliberSeiko8F56.reassemblyPhases
    , reassemblySteps = CaliberSeiko8F56.reassemblySteps
    , lubricationPoints = CaliberSeiko8F56.lubricationPoints
    , cadLayers = CaliberSeiko8F56.layers
    , cadAssembly = CaliberSeiko8F56.assembly
    , cadAssemblyJson = Cad.encodeAssembly CaliberSeiko8F56.assembly
    , pigment = CaliberSeiko8F56.pigment
    }


all : List Spec
all =
    [ seiko6100A
    , seiko6106A
    , seiko8F56A
    , citizenA710G
    ]


default : Spec
default =
    seiko6100A


byId : String -> Spec
byId target =
    let
        normalized =
            String.toLower (String.trim target)

        matches c =
            let
                codeLower =
                    String.toLower c.code
            in
            c.id == normalized || codeLower == normalized || String.dropRight 1 codeLower == normalized
    in
    all
        |> List.filter matches
        |> List.head
        |> Maybe.withDefault default


catalogueGet : Spec -> Int -> Catalogue.Entry
catalogueGet spec n =
    let
        plate =
            Catalogue.Entry 0 0 0 "main-plate" "" "Main plate"
    in
    if n == 0 then
        plate

    else
        spec.catalogue
            |> List.filter (\item -> item.number == n)
            |> List.head
            |> Maybe.withDefault plate


catalogueNumbers : Spec -> List Int
catalogueNumbers spec =
    List.map .number spec.catalogue


nextStep : Spec -> Int -> Int
nextStep spec n =
    catalogueNumbers spec |> List.filter ((<) n) |> List.head |> Maybe.withDefault n


prevStep : Spec -> Int -> Int
prevStep spec n =
    catalogueNumbers spec |> List.filter ((>) n) |> List.reverse |> List.head |> Maybe.withDefault n


driveSummary : Spec -> String
driveSummary spec =
    case spec.drive of
        Mechanical info ->
            let
                windLabel =
                    case info.winding of
                        ManualWind ->
                            "Manual wind"

                        AutomaticMagicLever ->
                            "Automatic · Magic Lever"

                        AutomaticReversing ->
                            "Automatic · Reversing wheels"

                hackLabel =
                    if info.hacking then
                        " · Hacking"

                    else
                        ""
            in
            windLabel ++ hackLabel ++ " · " ++ info.shock

        Quartz info ->
            let
                freqStr =
                    if info.freqHz >= 1000 then
                        String.fromInt (info.freqHz // 1000)
                            ++ ","
                            ++ String.padLeft 3 '0' (String.fromInt (modBy 1000 info.freqHz))

                    else
                        String.fromInt info.freqHz
            in
            freqStr ++ " Hz Quartz · " ++ info.powerSource
