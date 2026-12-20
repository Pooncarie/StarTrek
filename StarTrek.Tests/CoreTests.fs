module CoreTests

open Expecto
open System
open System.IO
open Domain

type private FixedRandom(value: double) =
    inherit Random()
    override _.NextDouble() = value

type private FirstCallsRandom(firstCalls: int) =
    inherit Random(20261220)
    let mutable remaining = firstCalls

    override _.Next(minValue: int, maxValue: int) =
        if remaining > 0 then
            remaining <- remaining - 1
            maxValue - 1
        else
            base.Next(minValue, maxValue)

    override _.NextDouble() = 0.5

let private withInput input action =
    let originalInput = Console.In

    try
        Console.SetIn(new StringReader(input))
        action ()
    finally
        Console.SetIn(originalInput)

let private captureOutput action =
    let originalOutput = Console.Out
    let writer = new StringWriter()

    try
        Console.SetOut(writer)
        let result = action ()
        result, writer.ToString()
    finally
        Console.SetOut(originalOutput)

let private freshState () = State.createState (Random(20261220))

let private runNavigate state input =
    withInput input (fun () -> Program.navigate (Random(20261220)) state)

let private stateForWarp startQuadrant startSector energy shields =
    let state = freshState ()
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

let private addKlingonAt position (state: State.State) =
    let quadrantId = state.CurrentQuadrant
    let quadrant = state.Galaxy.Quadrants[fst quadrantId, snd quadrantId]
    let klingon = Klingon.createKlingon (FixedRandom 0.5) position
    quadrant.Sectors[fst position, snd position] <- Sector.Klingon klingon
    state.Galaxy.Quadrants[fst quadrantId, snd quadrantId] <- { quadrant with Klingons = 1 }
    { state with TotalKlingons = 1 }

let private addStarbaseAt position (state: State.State) =
    let quadrantId = state.CurrentQuadrant
    let quadrant = state.Galaxy.Quadrants[fst quadrantId, snd quadrantId]
    quadrant.Sectors[fst position, snd position] <- Sector.createStarbase position
    state.Galaxy.Quadrants[fst quadrantId, snd quadrantId] <- { quadrant with Starbases = 1 }
    { state with TotalStarbases = 1 }

let private stateWithTwoKlingons shields =
    let state = stateForWarp (2, 2) (3, 3) 1000 shields
    let quadrant = State.currentQuadrant state
    quadrant.Sectors[3, 4] <- Sector.Klingon (Klingon.createKlingon (FixedRandom 0.5) (3, 4))
    quadrant.Sectors[4, 3] <- Sector.Klingon (Klingon.createKlingon (FixedRandom 0.5) (4, 3))
    state.Galaxy.Quadrants[2, 2] <- { quadrant with Klingons = 2 }
    { state with TotalKlingons = 2 }

let private emptyGalaxyState () =
    let random = Random(20261220)

    let quadrants =
        Array2D.init maxQuadrants maxQuadrants (fun i j ->
            { Quadrant.createQuadrant random i j with
                Klingons = 0
                Starbases = 0
                Stars = 0 })

    let baseState = freshState ()

    let galaxy: State.Galaxy = { Quadrants = quadrants }

    { baseState with
        Galaxy = galaxy
        TotalKlingons = 0
        InitialKlingons = 0
        TotalStarbases = 0
        TotalStars = 0 }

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
            let directions = (freshState ()).DirectionArray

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
            let state = freshState ()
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
            let state = freshState ()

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
            let state = freshState ()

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
            let state = freshState ()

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
let courseParsingTests =
    testList "Course parsing" [
        test "normalises valid courses without wrapping fractional courses" {
            Expect.equal (Program.normaliseCourse 1.0) (Some 0.0) "course 1 maps to direction index 0"
            Expect.equal (Program.normaliseCourse 4.5) (Some 3.5) "fractional course is preserved"
            Expect.equal (Program.normaliseCourse 8.5) (Some 7.5) "course 8.5 must not wrap to course 1"
            match Program.normaliseCourse 8.999 with
            | Some course -> Expect.floatClose Accuracy.high course 7.999 "courses below 9 remain fractional"
            | None -> failtest "course 8.999 should be accepted as a fractional course"
            Expect.equal (Program.normaliseCourse 9.0) (Some 0.0) "course 9 wraps to course 1"
        }

        test "rejects courses outside the BASIC range" {
            Expect.equal (Program.normaliseCourse 0.999) None "course below 1 is invalid"
            Expect.equal (Program.normaliseCourse 9.001) None "course above 9 is invalid"
        }

        test "getCourse accepts course 8.5 instead of wrapping it" {
            let result = withInput "8.5\n" Program.getCourse
            Expect.equal result (Some 7.5) "course 8.5 should remain a fractional course"
        }
    ]

[<Tests>]
let courseVectorTests =
    testList "Course vector calculation" [
        test "interpolates between the lower adjacent direction vectors" {
            let directions = (freshState ()).DirectionArray
            Expect.equal (Program.getCourseVector directions 0.0) (0.0, 1.0) "course 1 points north"
            Expect.equal (Program.getCourseVector directions 1.5) (-1.0, 0.5) "course 2.5 is half-way north-west"
            Expect.equal (Program.getCourseVector directions 3.5) (-0.5, -1.0) "course 4.5 is half-way west-south-west"
            Expect.equal (Program.getCourseVector directions 7.5) (0.5, 1.0) "course 8.5 is half-way north-north-east"
        }
    ]

[<Tests>]
let fractionalMovementTests =
    testList "Fractional navigation" [
        test "accumulates the fractional vector over the whole warp" {
            let state = stateForWarp (2, 2) (4, 4) 3000 0
            let result = Program.navigateSector (Random(20261220)) state 3.5 4

            Expect.equal result.CurrentSector (2, 0) "course 4.5 at warp 0.5 ends at zero-based sector (2,0)"
            Expect.equal result.Enterprise.SectorId (2, 0) "Enterprise SectorId should match the destination"

            match (State.currentQuadrant result).Sectors[2, 0] with
            | Sector.Enterprise enterprise -> Expect.equal enterprise.SectorId (2, 0) "destination cell should hold Enterprise"
            | _ -> failtest "destination cell does not contain Enterprise"

            match (State.currentQuadrant result).Sectors[4, 4] with
            | Sector.EmptySpace _ -> ()
            | _ -> failtest "the starting cell should be empty after movement"
        }

        test "uses both fractional components when they are not integers" {
            let state = stateForWarp (2, 2) (4, 4) 3000 0
            let result = Program.navigateSector (Random(20261220)) state 1.5 4

            Expect.equal result.CurrentSector (0, 6) "course 2.5 at warp 0.5 ends at zero-based sector (0,6)"
            Expect.equal result.Enterprise.SectorId (0, 6) "Enterprise SectorId should match the destination"
        }
    ]

[<Tests>]
let photonTorpedoTests =
    testList "Photon torpedoes" [
        test "invalid course leaves resources and state unchanged" {
            let state = stateForWarp (2, 2) (3, 3) 3000 1000 |> addKlingonAt (5, 5)
            let result = withInput "0\n" (fun () -> Program.photonTorpedoes (FixedRandom 0.5) state)
            Expect.equal result state "invalid course must not change state or trigger retaliation"
        }

        test "zero torpedoes leaves resources and state unchanged" {
            let state =
                stateForWarp (2, 2) (3, 3) 3000 1000
                |> addKlingonAt (5, 5)
                |> fun current ->
                    { current with
                        Enterprise = { current.Enterprise with Torpedoes = 0 } }

            let result = Program.photonTorpedoes (FixedRandom 0.5) state
            Expect.equal result state "an empty tube must not change state or trigger retaliation"
        }

        test "damaged photon tubes leave resources and state unchanged" {
            let state =
                stateForWarp (2, 2) (3, 3) 3000 1000
                |> addKlingonAt (5, 5)
                |> fun current ->
                    { current with
                        Enterprise = { current.Enterprise with PhotonTubes = -1.0 } }

            let result = Program.photonTorpedoes (FixedRandom 0.5) state
            Expect.equal result state "damaged tubes must not change state or trigger retaliation"
        }

        test "valid fractional shot follows the interpolated vector and consumes one torpedo" {
            let state = stateForWarp (2, 2) (3, 3) 3000 1000 |> addKlingonAt (3, 2)
            let result = withInput "4.5\n" (fun () -> Program.photonTorpedoes (FixedRandom 0.5) state)

            Expect.equal result.Enterprise.Energy 2998 "a fired torpedo costs two energy"
            Expect.equal result.Enterprise.Torpedoes 9 "a fired torpedo consumes one torpedo"
            Expect.equal result.TotalKlingons 0 "the fractional torpedo path should hit the Klingon"

            let quadrant = State.currentQuadrant result
            Expect.equal quadrant.Klingons 0 "the quadrant should contain no remaining Klingons"

            match quadrant.Sectors[3, 2] with
            | Sector.EmptySpace _ -> ()
            | _ -> failtest "the destroyed Klingon cell should be empty"
        }

        test "a star-absorbed shot triggers exactly one retained Klingon volley" {
            let state = stateForWarp (2, 2) (3, 3) 3000 1000 |> addKlingonAt (6, 6)
            (State.currentQuadrant state).Sectors[3, 4] <- Sector.createStar (3, 4)

            let result, output =
                captureOutput (fun () -> withInput "1\n" (fun () -> Program.photonTorpedoes (FixedRandom 0.5) state))

            let hitCount =
                output.Split("UNIT HIT ON ENTERPRISE", StringSplitOptions.None).Length - 1

            Expect.equal hitCount 1 "Klingons should fire one volley after a star absorbs the torpedo"
            Expect.isTrue (result.Enterprise.ShieldEnergy < state.Enterprise.ShieldEnergy) "the volley damage should be retained"
            Expect.equal result.Enterprise.Energy 2998 "a fired torpedo still costs two energy"
            Expect.equal result.Enterprise.Torpedoes 9 "a fired torpedo still consumes one torpedo"
        }
    ]

[<Tests>]
let dockingTests =
    testList "Starbase docking" [
        test "adjacent starbase resupplies Enterprise without changing the starbase cell" {
            let state =
                stateForWarp (2, 2) (3, 3) 500 250
                |> addStarbaseAt (4, 3)
                |> fun current ->
                    { current with
                        Enterprise = { current.Enterprise with Torpedoes = 2 } }

            let result, _ = captureOutput (fun () -> Program.updateDocking state)

            Expect.equal result.Enterprise.Energy 3000 "docking should restore energy"
            Expect.equal result.Enterprise.ShieldEnergy 0 "docking should drop shields"
            Expect.equal result.Enterprise.Torpedoes 10 "docking should restore torpedoes"
            Expect.equal result.Enterprise.Condition Condition.Docked "condition should be Docked"
            Expect.isTrue result.Enterprise.IsDocked "IsDocked should be true"
            Expect.equal (State.getStarbases result |> List.length) 1 "the starbase must remain on the board"

            match (State.currentQuadrant result).Sectors[4, 3] with
            | Sector.Starbase _ -> ()
            | _ -> failtest "the starbase cell should still contain the starbase"
        }

        test "moving toward an adjacent starbase stops before it and docking preserves the base" {
            let state = stateForWarp (2, 2) (3, 3) 500 250 |> addStarbaseAt (4, 3)
            let moved = Program.navigateSector (Random(20261220)) state 6.0 1

            Expect.equal moved.CurrentSector (3, 3) "the Enterprise should stop before entering the starbase cell"

            match (State.currentQuadrant moved).Sectors[4, 3] with
            | Sector.Starbase _ -> ()
            | _ -> failtest "movement must not overwrite the starbase"

            let result, _ = captureOutput (fun () -> Program.shortRangeScan moved)
            Expect.isTrue result.Enterprise.IsDocked "short-range scan should detect the adjacent starbase and dock"
            Expect.equal result.Enterprise.Energy 3000 "docked Enterprise should be resupplied"
            Expect.equal (State.getStarbases result |> List.length) 1 "the starbase must remain available after docking"
        }

        test "moving to another adjacent sector remains docked after the scan" {
            let state = stateForWarp (2, 2) (3, 3) 500 250 |> addStarbaseAt (4, 3)
            let docked, _ = captureOutput (fun () -> Program.updateDocking state)
            let moved = Program.navigateSector (Random(20261220)) docked 0.0 1
            let result, _ = captureOutput (fun () -> Program.shortRangeScan moved)

            Expect.equal result.CurrentSector (3, 4) "the Enterprise should move to the adjacent sector"
            Expect.isTrue result.Enterprise.IsDocked "an adjacent starbase should keep the Enterprise docked"
            Expect.equal result.Enterprise.Energy 3000 "the docked Enterprise should remain resupplied"
            Expect.equal (State.getStarbases result |> List.length) 1 "the starbase must still exist"
        }

        test "moving away from the starbase clears the docked state" {
            let state = stateForWarp (2, 2) (3, 3) 500 250 |> addStarbaseAt (4, 3)
            let docked, _ = captureOutput (fun () -> Program.updateDocking state)
            let moved = Program.navigateSector (Random(20261220)) docked 2.0 1
            let result, _ = captureOutput (fun () -> Program.shortRangeScan moved)

            Expect.equal result.CurrentSector (2, 3) "the Enterprise should move away from the starbase"
            Expect.isFalse result.Enterprise.IsDocked "a non-adjacent starbase should not keep the Enterprise docked"
            Expect.notEqual result.Enterprise.Condition Condition.Docked "condition should no longer be Docked"
        }
    ]

[<Tests>]
let klingonVolleyTests =
    testList "Klingon volley damage" [
        test "multiple hits accumulate on the running Enterprise state" {
            let state = stateForWarp (2, 2) (3, 3) 3000 700
            let quadrant = State.currentQuadrant state
            quadrant.Sectors[3, 4] <- Sector.Klingon (Klingon.createKlingon (FixedRandom 0.5) (3, 4))
            quadrant.Sectors[4, 3] <- Sector.Klingon (Klingon.createKlingon (FixedRandom 0.0) (4, 3))
            state.Galaxy.Quadrants[2, 2] <- { quadrant with Klingons = 2 }

            let initial =
                { state with
                    TotalKlingons = 2
                    Enterprise = { state.Enterprise with WarpEngines = 0.0 } }

            let result, _ =
                captureOutput (fun () -> Program.klingonsShooting (FixedRandom 0.0) initial)

            Expect.equal result.Enterprise.ShieldEnergy 100 "both shield hits should be applied"
            Expect.equal result.Enterprise.WarpEngines -3.0 "device damage from both hits should accumulate"
        }
    ]

[<Tests>]
let phaserTests =
    testList "Phaser energy" [
        test "damaged shield control applies random accuracy once rather than per Klingon" {
            let state = stateWithTwoKlingons 5000

            let state =
                { state with
                    Enterprise = { state.Enterprise with ShieldControl = -1.0 } }

            let result, _ =
                captureOutput (fun () -> withInput "100\n" (fun () -> Program.firePhasers (FixedRandom 0.5) state))

            Expect.equal result.Enterprise.Energy 950 "100 requested units * 0.5 accuracy should cost 50 energy once"
        }

        test "operational shield control spends the full requested phaser energy" {
            let state = stateWithTwoKlingons 5000

            let result, _ =
                captureOutput (fun () -> withInput "100\n" (fun () -> Program.firePhasers (FixedRandom 0.5) state))

            Expect.equal result.Enterprise.Energy 900 "operational shield control should not apply the random penalty"
        }

        test "phaser damage reducing a Klingon to exactly zero shields destroys it" {
            let state = stateForWarp (2, 2) (3, 3) 1000 5000 |> addKlingonAt (4, 3)

            let result, _ =
                captureOutput (fun () -> withInput "100\n" (fun () -> Program.firePhasers (FixedRandom 0.0) state))

            Expect.equal result.TotalKlingons 0 "a Klingon at exactly zero shields should be destroyed"
            Expect.equal (State.currentQuadrant result).Klingons 0 "the quadrant count should be updated"

            match (State.currentQuadrant result).Sectors[4, 3] with
            | Sector.EmptySpace _ -> ()
            | _ -> failtest "the destroyed Klingon cell should be empty"
        }

        test "inoperable phaser control rejects the command without prompting for energy" {
            let state = stateWithTwoKlingons 5000

            let state =
                { state with
                    Enterprise = { state.Enterprise with PhaserControl = -1.0 } }

            let result, output =
                captureOutput (fun () -> withInput "" (fun () -> Program.firePhasers (FixedRandom 0.5) state))

            Expect.isTrue (output.Contains("PHASER CONTROL IS INOPERABLE")) "inoperable notice should be printed"
            Expect.isFalse (output.Contains("NUMBER OF UNITS TO FIRE")) "energy prompt must not be shown"
            Expect.isFalse (output.Contains("ENERGY AVAILABLE")) "energy availability must not be printed"
            Expect.equal result state "state should be unchanged"
        }

        test "no enemy ships rejects the command without prompting for energy" {
            let state = stateForWarp (2, 2) (3, 3) 1000 5000

            let result, output =
                captureOutput (fun () -> withInput "" (fun () -> Program.firePhasers (FixedRandom 0.5) state))

            Expect.isTrue (output.Contains("SENSORS SHOW NO ENEMY SHIPS")) "no-enemy report should be printed"
            Expect.isFalse (output.Contains("NUMBER OF UNITS TO FIRE")) "energy prompt must not be shown"
            Expect.isFalse (output.Contains("ENERGY AVAILABLE")) "energy availability must not be printed"
            Expect.equal result state "state should be unchanged"
        }
    ]

[<Tests>]
let fatalEnergyTests =
    testList "Fatal stranding check" [
        test "total energy at or below ten is always fatal" {
            for energy, shields in [ (10, 0); (9, 1); (5, 5); (0, 10) ] do
                let state = stateForWarp (2, 2) (3, 3) energy shields

                let state =
                    { state with
                        Enterprise = { state.Enterprise with ShieldControl = 1.0 } }

                Expect.isTrue
                    (Program.hasFatalEnergyState state)
                    $"energy {energy} plus shields {shields} must be fatal"
        }

        test "engine energy above ten is safe even with damaged shield control" {
            let state = stateForWarp (2, 2) (3, 3) 11 0

            let state =
                { state with
                    Enterprise = { state.Enterprise with ShieldControl = -5.0 } }

            Expect.isFalse (Program.hasFatalEnergyState state) "engine energy above ten can power the ship directly"
        }

        test "low engine energy is safe only when shield control is operational" {
            let baseState = stateForWarp (2, 2) (3, 3) 10 1

            let withShieldControl value =
                { baseState with
                    Enterprise = { baseState.Enterprise with ShieldControl = value } }

            Expect.isFalse (Program.hasFatalEnergyState (withShieldControl 0.0)) "nominal shield control can transfer shield energy"
            Expect.isFalse (Program.hasFatalEnergyState (withShieldControl 1.0)) "improved shield control can transfer shield energy"
            Expect.isTrue (Program.hasFatalEnergyState (withShieldControl -1.0)) "damaged shield control cannot transfer shield energy"
        }
    ]

[<Tests>]
let deviceRepairTests =
    testList "Sublight device repairs" [
        test "sublight warp repairs damaged devices by the fractional warp factor" {
            let damaged =
                Enterprise.createEnterprise (0, 0)
                |> fun enterprise -> Enterprise.setDevice enterprise 1 -1.0
                |> fun enterprise -> Enterprise.setDevice enterprise 2 -1.0

            let repaired = Program.repairDamagedDevices 0.2 damaged

            Expect.floatClose Accuracy.high repaired.WarpEngines -0.8 "warp 0.2 should add 0.2 to Warp Engines"
            Expect.floatClose Accuracy.high repaired.ShortRangeSensors -0.8 "every damaged device should receive the fractional repair"
            Expect.equal repaired.PhaserControl 0.0 "undamaged devices should not be increased"
        }

        test "repairs snap values between negative 0.1 and zero to negative 0.1" {
            let damaged =
                Enterprise.createEnterprise (0, 0)
                |> fun enterprise -> Enterprise.setDevice enterprise 1 -0.05

            let repaired, output =
                captureOutput (fun () -> Program.repairDamagedDevices 0.02 damaged)

            Expect.floatClose Accuracy.high repaired.WarpEngines -0.1 "near-zero repair progress should be clamped to -0.1"
            Expect.isFalse (output.Contains("WARP ENGINES REPAIR COMPLETED")) "a device still below zero must not be reported complete"
        }

        test "reaching zero through sublight repair reports completion" {
            let damaged =
                Enterprise.createEnterprise (0, 0)
                |> fun enterprise -> Enterprise.setDevice enterprise 1 -0.5

            let repaired, output =
                captureOutput (fun () -> Program.repairDamagedDevices 0.5 damaged)

            Expect.floatClose Accuracy.high repaired.WarpEngines 0.0 "fractional repair should bring the device to zero"
            Expect.isTrue (output.Contains("WARP ENGINES REPAIR COMPLETED")) "zero is repaired and should report completion"
        }
    ]

[<Tests>]
let starbaseFallbackTests =
    testList "No-starbase galaxy fallback" [
        test "adds one starbase without an extra Klingon when the quadrant already has two" {
            let state = emptyGalaxyState ()
            let quadrantId = (3, 4)
            let quadrant = state.Galaxy.Quadrants[fst quadrantId, snd quadrantId]
            state.Galaxy.Quadrants[fst quadrantId, snd quadrantId] <- { quadrant with Klingons = 2 }
            let state = { state with TotalKlingons = 2; InitialKlingons = 2 }

            let result = State.ensureAtLeastOneStarbase state quadrantId
            let updated = result.Galaxy.Quadrants[fst quadrantId, snd quadrantId]

            Expect.equal updated.Starbases 1 "fallback should add a starbase"
            Expect.equal updated.Klingons 2 "two existing Klingons should not receive an extra ship"
            Expect.equal result.TotalStarbases 1 "total starbase count should be updated"
            Expect.equal result.TotalKlingons 2 "total Klingon count should be unchanged"
            Expect.equal result.InitialKlingons 2 "initial Klingon count should be unchanged"
        }

        test "adds one Klingon as well when the starting quadrant has fewer than two" {
            let state = emptyGalaxyState ()
            let quadrantId = (3, 4)
            let quadrant = state.Galaxy.Quadrants[fst quadrantId, snd quadrantId]
            state.Galaxy.Quadrants[fst quadrantId, snd quadrantId] <- { quadrant with Klingons = 1 }
            let state = { state with TotalKlingons = 1; InitialKlingons = 1 }

            let result = State.ensureAtLeastOneStarbase state quadrantId
            let updated = result.Galaxy.Quadrants[fst quadrantId, snd quadrantId]

            Expect.equal updated.Starbases 1 "fallback should add a starbase"
            Expect.equal updated.Klingons 2 "fallback should add one Klingon to a weak starting quadrant"
            Expect.equal result.TotalStarbases 1 "total starbase count should be updated"
            Expect.equal result.TotalKlingons 2 "total Klingon count should include the extra Klingon"
            Expect.equal result.InitialKlingons 2 "initial Klingon count should include the extra Klingon"
        }

        test "does not add a fallback starbase when the galaxy already has one" {
            let state = emptyGalaxyState ()
            let existingBaseQuadrant = (0, 0)
            let targetQuadrant = (3, 4)
            let quadrant = state.Galaxy.Quadrants[fst existingBaseQuadrant, snd existingBaseQuadrant]

            state.Galaxy.Quadrants[fst existingBaseQuadrant, snd existingBaseQuadrant] <-
                { quadrant with Starbases = 1 }

            let state = { state with TotalStarbases = 1 }
            let result = State.ensureAtLeastOneStarbase state targetQuadrant

            Expect.equal (result.Galaxy.Quadrants[fst targetQuadrant, snd targetQuadrant]).Starbases 0 "no second starbase should be added"
            Expect.equal result.TotalStarbases 1 "existing total starbase count should be preserved"
        }

        test "startGame prepares a starbase and conditional extra Klingon in the chosen quadrant" {
            let state = emptyGalaxyState ()
            let result, _ = captureOutput (fun () -> Program.startGame (Random(20261220)) state)
            let chosenQuadrant = State.currentQuadrant result

            Expect.equal chosenQuadrant.Starbases 1 "the starting quadrant should contain the fallback starbase"
            Expect.equal chosenQuadrant.Klingons 1 "an empty starting quadrant should gain the fallback Klingon"
            Expect.equal result.TotalStarbases 1 "galaxy starbase total should be one"
            Expect.equal result.TotalKlingons 1 "galaxy Klingon total should include the extra ship"
            Expect.equal result.InitialKlingons 1 "K7 should include the fallback Klingon"
        }
    ]

[<Tests>]
let inputTests =
    testList "Console input" [
        test "readLine trims and uppercases a normal line" {
            let result = withInput "  srs  \n" (fun () -> Input.readLine ())
            Expect.equal result "SRS" "normal input should be trimmed and uppercased"
        }

        test "readLine reports end-of-input with EndOfStreamException" {
            let mutable failure: exn option = None

            try
                withInput "" (fun () -> Input.readLine () |> ignore)
            with ex ->
                failure <- Some ex

            match failure with
            | Some (:? EndOfStreamException) -> ()
            | Some ex -> failtest $"expected EndOfStreamException, got {ex.GetType().Name}"
            | None -> failtest "reading past end-of-input should raise EndOfStreamException"
        }

        test "input helpers propagate end-of-input instead of throwing NullReferenceException" {
            let mutable failure: exn option = None

            try
                withInput "" (fun () -> Input.inputInteger "NUMBER: " |> ignore)
            with ex ->
                failure <- Some ex

            match failure with
            | Some (:? EndOfStreamException) -> ()
            | Some ex -> failtest $"expected EndOfStreamException, got {ex.GetType().Name}"
            | None -> failtest "inputInteger should stop when input ends"
        }

        test "inputInteger retries after invalid text until a valid integer is entered" {
            let result, output =
                captureOutput (fun () -> withInput "abc\n42\n" (fun () -> Input.inputInteger "NUMBER: "))

            Expect.equal result 42 "valid integer should be returned"
            Expect.equal (output.Split("!NUMBER EXPECTED - RETRY INPUT LINE").Length - 1) 1 "invalid input should print one retry notice"
        }

        test "inputDouble retries after invalid text until a valid number is entered" {
            let result, output =
                captureOutput (fun () -> withInput "nope\n3.5\n" (fun () -> Input.inputDouble "NUMBER: "))

            Expect.equal result 3.5 "valid double should be returned"
            Expect.equal (output.Split("!NUMBER EXPECTED - RETRY INPUT LINE").Length - 1) 1 "invalid input should print one retry notice"
        }

        test "inputDoubleInRange retries until a number inside the range is entered" {
            let result, output =
                captureOutput (fun () ->
                    withInput "1.5\n1\n" (fun () -> Input.inputDoubleInRange "NUMBER: " [ 0.0; 1.0; 2.0 ]))

            Expect.equal result 1.0 "allowed value should be returned"
            Expect.equal (output.Split("EXPECTED - RETRY INPUT LINE").Length - 1) 1 "out-of-range input should print one retry notice"
        }

        test "inputCoordinate parses two numbers and validates the sector range" {
            let valid = withInput "3,4\n" (fun () -> Input.inputCoordinate "COORD: ")
            let outOfRange = withInput "0,4\n" (fun () -> Input.inputCoordinate "COORD: ")
            let malformed = withInput "bad\n" (fun () -> Input.inputCoordinate "COORD: ")

            Expect.equal valid (Some(3.0, 4.0)) "two valid coordinates should be returned"
            Expect.equal outOfRange None "out-of-range coordinates should be rejected"
            Expect.equal malformed None "malformed coordinates should be rejected"
        }
    ]

[<Tests>]
let menuTests =
    let commands: Menu.Menu list =
        [ { Command = "AAA"; Text = "First command"; Function = id; Exit = false }
          { Command = "BBB"; Text = "Second command"; Function = id; Exit = true } ]

    testList "Main menu input" [
        test "returns the matching command on valid input" {
            let result, output =
                captureOutput (fun () -> withInput "  aaa  \n" (fun () -> Menu.inputValidMenuOption "CHOOSE: " commands))

            Expect.equal result.Command "AAA" "matched command should be returned"
            Expect.isTrue (output.Contains("CHOOSE: ")) "prompt should be printed"
            Expect.isFalse (output.Contains("ENTER ONE OF THE FOLLOWING")) "valid input should not print help"
        }

        test "prints options after invalid input and retries until valid" {
            let result, output =
                captureOutput (fun () -> withInput "bad\nBBB\n" (fun () -> Menu.inputValidMenuOption "CHOOSE: " commands))

            Expect.equal result.Command "BBB" "second attempt should select the requested command"
            Expect.equal (output.Split("CHOOSE: ").Length - 1) 2 "prompt should be printed once per attempt"
            Expect.equal (output.Split("ENTER ONE OF THE FOLLOWING").Length - 1) 1 "invalid input should print help once"
            Expect.isTrue (output.Contains("AAA - First command")) "all commands should be listed"
            Expect.isTrue (output.Contains("BBB - Second command")) "all commands should be listed"
        }
    ]

[<Tests>]
let menu2Tests =
    let commands: Menu2.Menu2 list =
        [ { Key = "1"; Text = "First command"; Function = (fun _ -> [ "first" ]); Exit = false }
          { Key = "2"; Text = "Second command"; Function = (fun _ -> [ "second" ]); Exit = true } ]

    testList "Computer menu input" [
        test "returns the matching command on valid input" {
            let result, output =
                captureOutput (fun () -> withInput "  1  \n" (fun () -> Menu2.inputValidMenuOption2 "CHOOSE: " commands))

            Expect.equal result.Key "1" "matched command should be returned"
            Expect.isTrue (output.Contains("CHOOSE: ")) "prompt should be printed"
            Expect.isFalse (output.Contains("ENTER ONE OF THE FOLLOWING")) "valid input should not print help"
        }

        test "prints options after invalid input and retries until valid" {
            let result, output =
                captureOutput (fun () -> withInput "bad\n2\n" (fun () -> Menu2.inputValidMenuOption2 "CHOOSE: " commands))

            Expect.equal result.Key "2" "second attempt should select the requested command"
            Expect.equal (output.Split("CHOOSE: ").Length - 1) 2 "prompt should be printed once per attempt"
            Expect.equal (output.Split("ENTER ONE OF THE FOLLOWING").Length - 1) 1 "invalid input should print help once"
            Expect.isTrue (output.Contains("1 - First command")) "all commands should be listed"
            Expect.isTrue (output.Contains("2 - Second command")) "all commands should be listed"
        }
    ]

[<Tests>]
let randomBoundsTests =
    testList "Random board bounds" [
        test "changeQuadrant can place objects in the eighth row or column" {
            let state = freshState ()
            let quadrantId = (4, 4)
            let quadrant = state.Galaxy.Quadrants[fst quadrantId, snd quadrantId]

            state.Galaxy.Quadrants[fst quadrantId, snd quadrantId] <-
                { quadrant with Klingons = 3; Starbases = 1; Stars = 8 }

            let random = Random(20261220)
            let sawIndexSeven = ref false

            let _, _ =
                captureOutput (fun () ->
                    for _ in 1..25 do
                        let result = Program.changeQuadrant random state quadrantId
                        let resultQuadrant = result.Galaxy.Quadrants[fst quadrantId, snd quadrantId]

                        resultQuadrant.Sectors
                        |> Array2D.iteri (fun i j sector ->
                            match sector with
                            | Sector.EmptySpace _ -> ()
                            | _ when i = maxSectors - 1 || j = maxSectors - 1 -> sawIndexSeven.Value <- true
                            | _ -> ())

                        if fst result.CurrentSector = maxSectors - 1 || snd result.CurrentSector = maxSectors - 1 then
                            sawIndexSeven.Value <- true)

            Expect.isTrue sawIndexSeven.Value "placement should be able to use row or column index 7"
        }

        test "moveKlingons can place a Klingon in the eighth row or column" {
            let sectors =
                Array2D.init maxSectors maxSectors (fun i j -> Sector.createEmptySpace (i, j))

            let quadrant: Quadrant.Quadrant =
                { Starbases = 0
                  Stars = 0
                  Klingons = 20
                  QuadrantId = (0, 0)
                  Sectors = sectors }

            let random = Random(20261220)
            let sawIndexSeven = ref false

            for _ in 1..20 do
                Program.moveKlingons random quadrant

                quadrant.Sectors
                |> Array2D.iteri (fun i j sector ->
                    match sector with
                    | Sector.Klingon _ when i = maxSectors - 1 || j = maxSectors - 1 -> sawIndexSeven.Value <- true
                    | _ -> ())

            Expect.isTrue sawIndexSeven.Value "Klingon movement should be able to use row or column index 7"
        }

        test "startGame can select a starting quadrant in the eighth row and column" {
            let state = freshState ()
            let result, _ = captureOutput (fun () -> Program.startGame (FirstCallsRandom 2) state)
            Expect.equal result.CurrentQuadrant (7, 7) "starting quadrant indices should include 7"
        }
    ]

[<Tests>]
let conditionTests =
    testList "Ship condition" [
        test "reports Red when Klingons are present even if energy is low" {
            let state = stateForWarp (2, 2) (3, 3) 100 0 |> addKlingonAt (5, 5)
            Expect.equal (Program.getCondition state) Condition.Red "Klingons take priority over low energy"
        }

        test "reports Yellow when energy is low and no Klingons are present" {
            let state = stateForWarp (2, 2) (3, 3) 100 0
            Expect.equal (Program.getCondition state) Condition.Yellow "low energy without enemies is Yellow"
        }

        test "uses IsDocked for the Docked condition even when the stored condition is stale" {
            let state = stateForWarp (2, 2) (3, 3) 3000 0

            let state =
                { state with
                    Enterprise =
                        { state.Enterprise with
                            IsDocked = true
                            Condition = Condition.Green } }

            Expect.equal (Program.getCondition state) Condition.Docked "IsDocked is the source of truth"
        }

        test "useShieldEnergy refreshes the stored condition after spending energy" {
            let state = stateForWarp (2, 2) (3, 3) 310 0
            let result = Program.useShieldEnergy state 10

            Expect.equal result.Enterprise.Energy 290 "warp speed 10 should cost 20 energy"
            Expect.equal result.Enterprise.Condition Condition.Yellow "stored condition should reflect low energy"
        }

        test "shieldControl refreshes the stored condition after transferring energy to shields" {
            let state = stateForWarp (2, 2) (3, 3) 310 0
            let result = withInput "300\n" (fun () -> Program.shieldControl state)

            Expect.equal result.Enterprise.Energy 10 "energy should be reduced by the shield transfer"
            Expect.equal result.Enterprise.ShieldEnergy 300 "shields should hold the transferred energy"
            Expect.equal result.Enterprise.Condition Condition.Yellow "stored condition should reflect low energy"
        }

        test "shortRangeScan refreshes a stale stored condition" {
            let state = stateForWarp (2, 2) (3, 3) 100 0
            Expect.equal state.Enterprise.Condition Condition.Green "fixture starts with stale Green"
            let result, _ = captureOutput (fun () -> Program.shortRangeScan state)
            Expect.equal result.Enterprise.Condition Condition.Yellow "scan should refresh the stored condition"
        }
    ]

[<Tests>]
let sensorTests =
    testList "Short-range sensors" [
        test "damaged short-range sensors suppress scan output" {
            let state =
                stateForWarp (2, 2) (3, 3) 3000 0
                |> fun current ->
                    { current with
                        Enterprise = { current.Enterprise with ShortRangeSensors = -1.0 } }

            let result, output = captureOutput (fun () -> Program.shortRangeScan state)

            Expect.isTrue (output.Contains("*** SHORT RANGE SENSORS ARE OUT ***")) "sensors-out message should be printed"
            Expect.isFalse (output.Contains("SHORT RANGE SCAN FOR QUADRANT")) "the scan grid must not be printed"
            Expect.equal result state "state should remain intact when no docking state applies"
        }

        test "docking and resupply still happen while short-range sensors are damaged" {
            let state =
                stateForWarp (2, 2) (3, 3) 500 250
                |> addStarbaseAt (4, 3)
                |> fun current ->
                    { current with
                        Enterprise =
                            { current.Enterprise with
                                ShortRangeSensors = -1.0
                                Torpedoes = 2 } }

            let result, output = captureOutput (fun () -> Program.shortRangeScan state)

            Expect.isTrue (output.Contains("*** SHORT RANGE SENSORS ARE OUT ***")) "sensors-out message should be printed"
            Expect.isFalse (output.Contains("SHORT RANGE SCAN FOR QUADRANT")) "the scan grid must not be printed"
            Expect.isTrue result.Enterprise.IsDocked "docking should be updated before the sensor check"
            Expect.equal result.Enterprise.Energy 3000 "docked Enterprise should still be resupplied"
            Expect.equal (State.getStarbases result |> List.length) 1 "the starbase must remain on the board"
        }

        test "working short-range sensors still render the scan" {
            let state = stateForWarp (2, 2) (3, 3) 3000 0
            let _, output = captureOutput (fun () -> Program.shortRangeScan state)
            Expect.isTrue (output.Contains("SHORT RANGE SCAN FOR QUADRANT")) "working sensors should print the scan"
        }
    ]

[<Tests>]
let computerTests =
    testList "Library computer" [
        test "damaged library computer cannot be activated" {
            let state =
                stateForWarp (2, 2) (3, 3) 3000 0
                |> fun current ->
                    { current with
                        Enterprise = { current.Enterprise with LibraryComputer = -1.0 } }

            let result, output = captureOutput (fun () -> Computer.computer state)

            Expect.isTrue (output.Contains("COMPUTER DISABLED")) "disabled message should be printed"
            Expect.isFalse (output.Contains("COMPUTER ACTIVE AND AWAITING COMMAND")) "computer must not prompt for commands"
            Expect.equal result state "state should remain intact when the computer is disabled"
        }

        test "working library computer still accepts an exit command" {
            let state = stateForWarp (2, 2) (3, 3) 3000 0

            let result, output =
                captureOutput (fun () -> withInput "7\n" (fun () -> Computer.computer state))

            Expect.isTrue (output.Contains("COMPUTER ACTIVE AND AWAITING COMMAND")) "working computer should prompt"
            Expect.equal result state "exiting the computer should preserve state"
        }
    ]

[<Tests>]
let damageControlTests =
    testList "Damage control technicians" [
        test "operational damage control prints the report without offering repairs" {
            let state = stateForWarp (2, 2) (3, 3) 3000 0
            let result, output = captureOutput (fun () -> Program.damageControl state)

            Expect.isTrue (output.Contains("DEVICE STATE OF REPAIR")) "damage report should be printed"
            Expect.isFalse (output.Contains("TECHNICIANS STANDING BY")) "no technicians should be offered while undamaged"
            Expect.equal result state "state should be unchanged"
        }

        test "damaged damage control cannot offer repairs while undocked" {
            let state = stateForWarp (2, 2) (3, 3) 3000 0

            let state =
                { state with
                    Enterprise = Enterprise.setDevice state.Enterprise 6 -1.0 }

            let result, output = captureOutput (fun () -> Program.damageControl state)

            Expect.isTrue (output.Contains("DAMAGE CONTROL REPORT NOT AVAILABLE")) "unavailable notice should be printed"
            Expect.isFalse (output.Contains("TECHNICIANS STANDING BY")) "undocked ship must not receive repair offer"
            Expect.equal result state "state should be unchanged"
        }

        test "declining the docked repair offer leaves devices and stardate unchanged" {
            let baseState = stateForWarp (2, 2) (3, 3) 3000 0
            let damaged = Enterprise.setDevice baseState.Enterprise 1 -2.0

            let state =
                { baseState with
                    DamageRepairDelay = 0.25
                    Enterprise = { damaged with IsDocked = true } }

            let result, output =
                captureOutput (fun () -> withInput "N\n" (fun () -> Program.damageControl state))

            Expect.isTrue (output.Contains("TECHNICIANS STANDING BY")) "docked damaged ship should be offered repairs"
            Expect.isTrue (output.Contains("ESTIMATED TIME TO REPAIR: 0.35 STARDATES")) "estimated time should include damaged device and delay"
            Expect.equal result state "declining repairs must not change state"
        }

        test "authorizing docked repairs restores damaged devices and advances stardate" {
            let baseState = stateForWarp (2, 2) (3, 3) 3000 0
            let damaged = Enterprise.setDevice baseState.Enterprise 1 -2.0
            let damaged = Enterprise.setDevice damaged 6 -1.0

            let state =
                { baseState with
                    DamageRepairDelay = 0.25
                    Enterprise = { damaged with IsDocked = true } }

            let result, output =
                captureOutput (fun () -> withInput "Y\n" (fun () -> Program.damageControl state))

            Expect.isTrue (output.Contains("DAMAGE CONTROL REPORT NOT AVAILABLE")) "damaged Damage Control should report unavailable"
            Expect.isTrue (output.Contains("TECHNICIANS STANDING BY")) "repair offer should be printed"
            Expect.equal (Enterprise.getDevice result.Enterprise 1) 0.0 "Warp Engines should be repaired"
            Expect.equal (Enterprise.getDevice result.Enterprise 6) 0.0 "Damage Control should be repaired"
            Expect.floatClose Accuracy.high result.StarDate (state.StarDate + 0.55) "repair should advance stardate by repair time plus 0.1"
            Expect.isTrue result.Enterprise.IsDocked "repairs should not undock the ship"
        }

        test "repair time is capped at 0.9 stardates" {
            let baseState = stateForWarp (2, 2) (3, 3) 3000 0

            let damaged =
                [ 1..8 ]
                |> List.fold (fun enterprise deviceNo -> Enterprise.setDevice enterprise deviceNo -1.0) baseState.Enterprise

            let state =
                { baseState with
                    DamageRepairDelay = 0.5
                    Enterprise = { damaged with IsDocked = true } }

            let result, _ =
                captureOutput (fun () -> withInput "Y\n" (fun () -> Program.damageControl state))

            Expect.floatClose Accuracy.high result.StarDate (state.StarDate + 1.0) "capped repair time 0.9 plus 0.1 should advance one stardate"
            Expect.equal (Enterprise.getDevice result.Enterprise 8) 0.0 "all eight damaged devices should be repaired"
        }
    ]

[<Tests>]
let endGameTests =
    testList "End-of-game summary" [
        test "every ending reports the actual stardate rather than the deadline" {
            let baseState = stateForWarp (2, 2) (3, 3) 3000 0

            let state =
                { baseState with
                    StarDate = 2123.5
                    StartedOnStardate = 2000.0
                    NumberOfStarDays = 30
                    InitialKlingons = 20 }

            let endings = [ Destroyed; Won; Quit; TooLong; NoEnergy; FatalError ]

            for ending in endings do
                let text =
                    Program.getEndOfGameText { state with EndOfGameReason = Some ending }
                    |> String.concat "\n"

                Expect.isTrue
                    (text.Contains($"IT IS STARDATE {state.StarDate}."))
                    $"{ending} should report the actual ending stardate"

                Expect.isFalse
                    (text.Contains($"IT IS STARDATE {state.StarDate + double state.NumberOfStarDays}."))
                    $"{ending} must not report the mission deadline as the ending stardate"
        }

        test "Destroyed reports its stardate once" {
            let state = stateForWarp (2, 2) (3, 3) 3000 0

            let text =
                Program.getEndOfGameText
                    { state with
                        StarDate = 2123.5
                        EndOfGameReason = Some Destroyed }
                |> String.concat "\n"

            let occurrences = text.Split("IT IS STARDATE", StringSplitOptions.None).Length - 1
            Expect.equal occurrences 1 "Destroyed should contain a single stardate line"
        }

        test "Won efficiency rating follows the BASIC formula" {
            let baseState = stateForWarp (2, 2) (3, 3) 3000 0

            let state =
                { baseState with
                    StarDate = 2020.0
                    StartedOnStardate = 2000.0
                    NumberOfStarDays = 30
                    InitialKlingons = 10
                    TotalKlingons = 0
                    EndOfGameReason = Some Won }

            Expect.floatClose
                Accuracy.high
                (Program.getEfficiencyRating state)
                250.0
                "1000 * (10 initial Klingons / 20 elapsed stardates)^2 = 250"

            let text = Program.getEndOfGameText state |> String.concat "\n"
            Expect.isTrue (text.Contains("YOUR EFFICIENCY RATING IS 250.")) "summary should print the calculated rating"
        }

        test "createState records the initial Klingon count" {
            let state = freshState ()
            Expect.equal state.InitialKlingons state.TotalKlingons "K7 should start equal to K9"
        }
    ]

[<Tests>]
let endingFlowTests =
    testList "Game-ending flow" [
        test "endOfGame prints the summary and returns the state without exiting" {
            let baseState = stateForWarp (2, 2) (3, 3) 3000 0

            let state =
                { baseState with
                    StarDate = 2050.0
                    EndOfGameReason = Some Won }

            let result, output = captureOutput (fun () -> Program.endOfGame state)

            Expect.equal result state "ending state should be returned to the caller"
            Expect.isTrue (output.Contains("CONGRATULATIONS, CAPTAIN")) "ending summary should be printed"
            Expect.isTrue (output.Contains("IT IS STARDATE")) "ending summary should include the stardate"
        }

        test "checkForFatalErrors marks a fatal state instead of exiting" {
            let state = stateForWarp (2, 2) (3, 3) 5 0
            let result = Program.checkForFatalErrors state
            Expect.equal result.EndOfGameReason (Some Endings.FatalError) "low energy state should be marked FatalError"
        }

        test "checkForFatalErrors leaves a safe state unchanged" {
            let state = stateForWarp (2, 2) (3, 3) 3000 0
            let result = Program.checkForFatalErrors state
            Expect.equal result.EndOfGameReason None "safe state should not receive an ending reason"
        }

        test "Klingon fire that depletes shields returns NoEnergy" {
            let state = stateForWarp (2, 2) (3, 3) 3000 50 |> addKlingonAt (4, 3)
            let result, _ = captureOutput (fun () -> Program.klingonsShooting (FixedRandom 0.0) state)
            Expect.equal result.EndOfGameReason (Some Endings.NoEnergy) "destroyed Enterprise should be marked NoEnergy"
        }

        test "exceeding the mission deadline returns TooLong without exiting" {
            let baseState = stateForWarp (2, 2) (3, 3) 3000 0

            let state =
                { baseState with
                    StartedOnStardate = 2000.0
                    NumberOfStarDays = 25
                    StarDate = 2024.8 }

            let result = runNavigate state "1\n0.5\n"
            Expect.equal result.EndOfGameReason (Some Endings.TooLong) "passing the deadline should mark the state TooLong"
        }

        test "mainLoop returns the final state after resignation" {
            let result, output =
                captureOutput (fun () -> withInput "XXX\n" (fun () -> Program.mainLoop (Random(20261220))))

            Expect.equal result.EndOfGameReason (Some Endings.Quit) "resignation should return a Quit ending state"
            Expect.isTrue (output.Contains("THERE WERE")) "ending summary should be printed before returning"
        }
    ]

[<Tests>]
let stateCreationTests =
    testList "State.createState" [
        test "produces the same state from two generators with the same seed" {
            let first = State.createState (Random(42))
            let second = State.createState (Random(42))

            Expect.equal first.StarDate second.StarDate "stardate should come from the supplied generator"
            Expect.equal first.StartedOnStardate second.StartedOnStardate "start date should match"
            Expect.equal first.NumberOfStarDays second.NumberOfStarDays "mission length should match"
            Expect.equal first.DamageRepairDelay second.DamageRepairDelay "repair delay should match"
            Expect.equal first.InitialKlingons second.InitialKlingons "galaxy Klingon count should match"
            Expect.equal first.TotalStarbases second.TotalStarbases "galaxy starbase count should match"
        }

        test "creates an independent galaxy for every call" {
            let first = State.createState (Random(42))
            let second = State.createState (Random(42))

            Expect.isFalse
                (obj.ReferenceEquals(first.Galaxy.Quadrants, second.Galaxy.Quadrants))
                "each state should own a separate quadrant array"

            first.Galaxy.Quadrants[0, 0].Sectors[0, 0] <- Sector.createStar (0, 0)

            match second.Galaxy.Quadrants[0, 0].Sectors[0, 0] with
            | Sector.EmptySpace _ -> ()
            | _ -> failtest "mutating one state's galaxy must not change another state"
        }
    ]

[<Tests>]
let randomInjectionTests =
    testList "Injected Random control" [
        test "navigation uses the supplied generator for repairs and random damage" {
            let baseState = stateForWarp (2, 2) (3, 3) 3000 0

            let state =
                { baseState with
                    Enterprise = { baseState.Enterprise with WarpEngines = -0.2 } }

            let result =
                withInput "1\n0.2\n" (fun () -> Program.navigate (FixedRandom 0.0) state)

            Expect.floatClose
                Accuracy.high
                result.Enterprise.WarpEngines
                -1.0
                "warp 0.2 repairs to zero, then the supplied generator's 0.0 roll triggers one point of damage"
        }

        test "photon torpedo retaliation uses the supplied generator" {
            let makeState () =
                let state = stateForWarp (2, 2) (3, 3) 3000 1000 |> addKlingonAt (6, 6)
                (State.currentQuadrant state).Sectors[3, 4] <- Sector.createStar (3, 4)
                state

            let lowRoll, _ =
                captureOutput (fun () ->
                    withInput "1\n" (fun () -> Program.photonTorpedoes (FixedRandom 0.0) (makeState ())))

            let highRoll, _ =
                captureOutput (fun () ->
                    withInput "1\n" (fun () -> Program.photonTorpedoes (FixedRandom 0.9) (makeState ())))

            Expect.equal lowRoll.Enterprise.ShieldEnergy 906 "0.0 roll should produce 94 shield damage"
            Expect.equal highRoll.Enterprise.ShieldEnergy 864 "0.9 roll should produce 136 shield damage"
        }

        test "mainLoop with the same seed produces the same full game result" {
            let play () =
                let result, _ =
                    captureOutput (fun () ->
                        withInput "XXX\n" (fun () -> Program.mainLoop (Random(20261220))))
                result

            let first = play ()
            let second = play ()
            Expect.equal first second "same seed should reproduce galaxy, stardate, and ending state"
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
