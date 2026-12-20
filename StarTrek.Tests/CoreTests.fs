module CoreTests

open Expecto
open Domain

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
let quadrantNameTests =
    testList "QuadrantNames.quadrantName" [
        test "uses the BASIC quadrant region and Roman numeral" {
            Expect.equal (QuadrantNames.quadrantName (0, 0)) "ANTARES I" "first region"
            Expect.equal (QuadrantNames.quadrantName (0, 4)) "SIRIUS I" "second row of regions"
            Expect.equal (QuadrantNames.quadrantName (6, 2)) "SAGITTARIUS III" "long region name"
            Expect.equal (QuadrantNames.quadrantName (7, 7)) "SPICA IV" "last quadrant"
        }
    ]
