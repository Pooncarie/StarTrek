module CoreTests

open Expecto
open System
open Domain

type private FixedRandom(value: double) =
    inherit Random()
    override _.NextDouble() = value

[<Tests>]
let deviceReaderTests =
    testList "Enterprise.getDevice" [
        test "reads each device field by its BASIC device number" {
            let enterprise =
                { Enterprise.createEnterprise (0, 0) with
                    WarpEngines = 1.0
                    ShortRangeSensors = 2.0
                    LongRangeSensors = 3.0
                    PhaserControl = 4.0
                    PhotonTubes = 5.0
                    DamageControl = 6.0
                    ShieldControl = 7.0
                    LibraryComputer = 8.0 }

            for deviceNo in 1..8 do
                Expect.equal
                    (Enterprise.getDevice enterprise deviceNo)
                    (double deviceNo)
                    $"device {deviceNo} should read its corresponding field"
        }

        test "returns zero for an unknown device number" {
            let enterprise = Enterprise.createEnterprise (0, 0)

            Expect.equal (Enterprise.getDevice enterprise 0) 0.0 "device 0 is not a known device"
            Expect.equal (Enterprise.getDevice enterprise 9) 0.0 "device 9 is not a known device"
        }
    ]

[<Tests>]
let deviceWriterTests =
    testList "Enterprise.setDevice" [
        test "adds damage to the field matching its BASIC device number without changing other devices" {
            let enterprise =
                { Enterprise.createEnterprise (0, 0) with
                    WarpEngines = 1.0
                    ShortRangeSensors = 2.0
                    LongRangeSensors = 3.0
                    PhaserControl = 4.0
                    PhotonTubes = 5.0
                    DamageControl = 6.0
                    ShieldControl = 7.0
                    LibraryComputer = 8.0 }

            for deviceNo in 1..8 do
                let updated = Enterprise.setDevice enterprise deviceNo -5.0

                for otherDeviceNo in 1..8 do
                    let expected =
                        Enterprise.getDevice enterprise otherDeviceNo
                        - if otherDeviceNo = deviceNo then 5.0 else 0.0

                    Expect.equal
                        (Enterprise.getDevice updated otherDeviceNo)
                        expected
                        $"after damaging device {deviceNo}, device {otherDeviceNo} has the wrong value"
        }

        test "leaves an unknown device number unchanged" {
            let enterprise = Enterprise.createEnterprise (0, 0)

            Expect.equal (Enterprise.setDevice enterprise 0 -5.0) enterprise "device 0 is not a known device"
            Expect.equal (Enterprise.setDevice enterprise 9 5.0) enterprise "device 9 is not a known device"
        }
    ]

[<Tests>]
let directionTests =
    testList "State direction table" [
        test "matches the BASIC C(1..9) course vectors" {
            let directions = State.createState.DirectionArray

            let expected =
                [| [| 0; 1 |]
                   [| -1; 1 |]
                   [| -1; 0 |]
                   [| -1; -1 |]
                   [| 0; -1 |]
                   [| 1; -1 |]
                   [| 1; 0 |]
                   [| 1; 1 |]
                   [| 0; 1 |] |]

            for course in 0..8 do
                for axis in 0..1 do
                    Expect.equal
                        directions.[course, axis]
                        expected.[course].[axis]
                        $"course row {course}, axis {axis}"
        }
    ]

[<Tests>]
let distanceTests =
    testList "Computer.getDistance" [
        test "computes Euclidean distance on both axes" {
            Expect.equal (Computer.getDistance 3.0 4.0) 5.0 "3-4-5 triangle"
            Expect.equal (Computer.getDistance -3.0 -4.0) 5.0 "negative coordinates square to the same distance"
            Expect.equal (Computer.getDistance 0.0 0.0) 0.0 "the same point has zero distance"
        }
    ]

[<Tests>]
let fnrTests =
    testList "Domain.fnr" [
        test "maps random fractions to devices 1 through 8" {
            Expect.equal (Domain.fnr (FixedRandom 0.0)) 1 "lowest fraction maps to device 1"
            Expect.equal (Domain.fnr (FixedRandom 0.5)) 5 "middle fraction maps to device 5"
            Expect.equal (Domain.fnr (FixedRandom 0.999999)) 8 "highest fraction maps to device 8"
        }

        test "advances the supplied generator across repeated calls" {
            let random = Random(20261220)
            let values = [ for _ in 1..1000 -> Domain.fnr random ]

            for value in values do
                Expect.isTrue (value >= 1 && value <= 8) $"fnr returned out-of-range device {value}"

            Expect.equal
                (values |> Set.ofList)
                (Set.ofList [ 1..8 ])
                "repeated calls should reach every device instead of returning one fixed value"
        }
    ]

[<Tests>]
let klingonShieldTests =
    testList "Klingon shield strength" [
        test "rolls a strength within the BASIC range" {
            Expect.equal
                (Klingon.createKlingon (FixedRandom 0.0) (0, 0)).ShieldStrength
                100
                "lowest fraction maps to 100 shields"

            Expect.equal
                (Klingon.createKlingon (FixedRandom 0.5) (0, 0)).ShieldStrength
                200
                "middle fraction maps to 200 shields"

            Expect.equal
                (Klingon.createKlingon (FixedRandom 0.999999) (0, 0)).ShieldStrength
                299
                "highest fraction maps to 299 shields after integer truncation"
        }

        test "rolls a fresh shield strength for each Klingon" {
            let random = Random(20261220)
            let strengths = [ for i in 1..100 -> (Klingon.createKlingon random (i, i)).ShieldStrength ]

            for strength in strengths do
                Expect.isTrue (strength >= 100 && strength <= 299) $"shield strength {strength} is out of range"

            Expect.isTrue
                ((strengths |> Set.ofList |> Set.count) > 1)
                "repeated Klingon creation should not reuse one shield strength"
        }
    ]

[<Tests>]
let quadrantNameTests =
    testList "QuadrantNames.quadrantName" [
        test "uses the BASIC quadrant region and Roman numeral" {
            Expect.equal (QuadrantNames.quadrantName (0, 0)) "ANTARES I" "first region"
            Expect.equal (QuadrantNames.quadrantName (0, 4)) "SIRIUS I" "second row of regions"
            Expect.equal (QuadrantNames.quadrantName (6, 2)) "SAGITTARIUS III" "long region name"
            Expect.equal (QuadrantNames.quadrantName (7, 7)) "SPICA IV" "last quadrant"
        }
    ]
