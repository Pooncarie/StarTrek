module CoreTests

open Expecto
open System
open System.IO
open Domain

type private FixedRandom(value: double) =
    inherit Random()
    override _.NextDouble() = value

let private runNavigate state input =
    let originalInput = Console.In

    try
        Console.SetIn(new StringReader(input))
        Program.navigate state
    finally
        Console.SetIn(originalInput)

let private stateForWarp startQuadrant startSector energy shields =
    let state = State.createState
    let quadrant = state.Galaxy.Quadrants[fst startQuadrant, snd startQuadrant]
    Quadrant.clearSectors quadrant
    quadrant.Sectors[fst startSector, snd startSector] <- Sector.createEnterprise startSector

    state.Galaxy.Quadrants[fst startQuadrant, snd startQuadrant] <-
        { quadrant with Klingons = 0; Starbases = 0; Stars = 0 }

    { state with
        CurrentQuadrant = startQuadrant
        CurrentSector = startSector
        Enterprise =
            { state.Enterprise with
                SectorId = startSector
                Energy = energy
                ShieldEnergy = shields } }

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
let quadrantPlacementTests =
    testList "Program.changeQuadrant placement" [
        test "places every declared object in its own cell with matching sector ID" {
            let state = State.createState
            let quadrantId = (0, 0)
            let quadrant = state.Galaxy.Quadrants[fst quadrantId, snd quadrantId]

            state.Galaxy.Quadrants[fst quadrantId, snd quadrantId] <-
                { quadrant with Klingons = 3; Starbases = 1; Stars = 8 }

            let result = Program.changeQuadrant (Random(20261220)) state quadrantId
            let populated = result.Galaxy.Quadrants[fst quadrantId, snd quadrantId]
            let mutable klingons = 0
            let mutable starbases = 0
            let mutable stars = 0
            let mutable enterprises = 0

            populated.Sectors
            |> Array2D.iteri (fun i j sector ->
                let expectedSectorId = (i, j)

                match sector with
                | Sector.Klingon k ->
                    klingons <- klingons + 1
                    Expect.equal k.SectorId expectedSectorId "Klingon SectorId must match its cell"
                | Sector.Starbase starbase ->
                    starbases <- starbases + 1
                    Expect.equal starbase.SectorId expectedSectorId "starbase SectorId must match its cell"
                | Sector.Star star ->
                    stars <- stars + 1
                    Expect.equal star.SectorId expectedSectorId "star SectorId must match its cell"
                | Sector.Enterprise enterprise ->
                    enterprises <- enterprises + 1
                    Expect.equal enterprise.SectorId expectedSectorId "Enterprise SectorId must match its cell"
                | Sector.EmptySpace _ -> ())

            Expect.equal klingons populated.Klingons "every declared Klingon must occupy a distinct cell"
            Expect.equal starbases populated.Starbases "every declared starbase must occupy a distinct cell"
            Expect.equal stars populated.Stars "every declared star must occupy a distinct cell"
            Expect.equal enterprises 1 "the Enterprise must occupy exactly one cell"
            Expect.equal result.CurrentSector result.Enterprise.SectorId "current sector must be the Enterprise cell"
        }
    ]

[<Tests>]
let klingonMovementTests =
    testList "Program.moveKlingons" [
        test "moves each Klingon into a distinct empty cell with matching sector ID" {
            let sectors =
                Array2D.init maxSectors maxSectors (fun i j -> Sector.createEmptySpace (i, j))

            sectors[0, 0] <- Sector.createEnterprise (0, 0)
            sectors[0, 1] <- Sector.createStarbase (0, 1)
            sectors[0, 2] <- Sector.createStar (0, 2)

            let quadrant: Quadrant.Quadrant =
                { Starbases = 1
                  Stars = 1
                  Klingons = 3
                  QuadrantId = (0, 0)
                  Sectors = sectors }

            Program.moveKlingons (Random(20261220)) quadrant

            let mutable klingons = 0
            let mutable starbases = 0
            let mutable stars = 0
            let mutable enterprises = 0

            quadrant.Sectors
            |> Array2D.iteri (fun i j sector ->
                let expectedSectorId = (i, j)

                match sector with
                | Sector.Klingon k ->
                    klingons <- klingons + 1
                    Expect.equal k.SectorId expectedSectorId "moved Klingon SectorId must match its cell"
                | Sector.Starbase starbase ->
                    starbases <- starbases + 1
                    Expect.equal starbase.SectorId expectedSectorId "starbase must stay in its cell"
                | Sector.Star star ->
                    stars <- stars + 1
                    Expect.equal star.SectorId expectedSectorId "star must stay in its cell"
                | Sector.Enterprise enterprise ->
                    enterprises <- enterprises + 1
                    Expect.equal enterprise.SectorId expectedSectorId "Enterprise must stay in its cell"
                | Sector.EmptySpace _ -> ())

            Expect.equal klingons quadrant.Klingons "every Klingon must occupy a distinct empty cell"
            Expect.equal starbases 1 "movement must not overwrite a starbase"
            Expect.equal stars 1 "movement must not overwrite a star"
            Expect.equal enterprises 1 "movement must not overwrite the Enterprise"
        }
    ]

[<Tests>]
let warpEnergyAccountingTests =
    testSequenced
    <| testList "Warp energy accounting" [
        test "deducts the maneuver cost from energy when enough is available" {
            let state = State.createState

            let state =
                { state with
                    Enterprise =
                        { state.Enterprise with
                            Energy = 100
                            ShieldEnergy = 50 } }

            let result = Program.useShieldEnergy state 8

            Expect.equal result.Enterprise.Energy 82 "warp speed 8 costs 8 + 10 energy"
            Expect.equal result.Enterprise.ShieldEnergy 50 "shields should not be used when energy is sufficient"
        }

        test "draws only the energy shortage from shields" {
            let state = State.createState

            let state =
                { state with
                    Enterprise =
                        { state.Enterprise with
                            Energy = 12
                            ShieldEnergy = 100 } }

            let result = Program.useShieldEnergy state 8

            Expect.equal result.Enterprise.Energy 0 "energy should be reduced to zero"
            Expect.equal result.Enterprise.ShieldEnergy 94 "shields should supply only the remaining 6 units"
        }

        test "clamps shields at zero when total energy is insufficient" {
            let state = State.createState

            let state =
                { state with
                    Enterprise =
                        { state.Enterprise with
                            Energy = 5
                            ShieldEnergy = 2 } }

            let result = Program.useShieldEnergy state 8

            Expect.equal result.Enterprise.Energy 0 "energy should be reduced to zero"
            Expect.equal result.Enterprise.ShieldEnergy 0 "shields should not become negative"
        }

        test "successful warp deducts N + 10 once" {
            let state = stateForWarp (0, 0) (0, 0) 3000 0
            let result = runNavigate state "1\n0.5\n"

            Expect.equal result.CurrentSector (0, 4) "warp 0.5 should move four sectors north"
            Expect.equal result.Enterprise.Energy 2986 "warp 0.5 should cost N=4 plus 10 energy"
            Expect.equal result.Enterprise.ShieldEnergy 0 "shields should remain unchanged"
        }

        test "blocked perimeter warp does not transfer all energy to shields" {
            let state = stateForWarp (7, 0) (7, 0) 3000 0
            let result = runNavigate state "7\n0.5\n"

            Expect.equal result.CurrentQuadrant (7, 0) "the ship should remain in the same quadrant"
            Expect.equal result.CurrentSector (7, 0) "the ship should be stopped at the perimeter"
            Expect.equal result.Enterprise.Energy 2986 "the failed crossing should cost only N=4 plus 10 energy"
            Expect.equal result.Enterprise.ShieldEnergy 0 "shields should remain unchanged"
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
