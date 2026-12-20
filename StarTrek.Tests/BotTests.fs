module BotTests

open Expecto
open System
open System.IO
open Domain
open Enterprise
open State

type private FixedRandom(value: double) =
    inherit Random()
    override _.NextDouble() = value

let private captureOutput action =
    let originalOutput = Console.Out
    let writer = new StringWriter()

    try
        Console.SetOut(writer)
        let result = action ()
        result, writer.ToString()
    finally
        Console.SetOut(originalOutput)

let private botState energy shields =
    let state = State.createState (Random(20261220))
    let quadrant = State.currentQuadrant state
    Quadrant.clearSectors quadrant

    let enterprise =
        { state.Enterprise with
            SectorId = (3, 3)
            Energy = energy
            ShieldEnergy = shields
            WarpEngines = 0.0
            ShortRangeSensors = 0.0
            LongRangeSensors = 0.0
            PhaserControl = 0.0
            PhotonTubes = 0.0
            ShieldControl = 0.0
            Torpedoes = 10 }

    quadrant.Sectors[3, 3] <- Sector.copyEnterprise enterprise

    state.Galaxy.Quadrants[fst state.CurrentQuadrant, snd state.CurrentQuadrant] <-
        { quadrant with
            Klingons = 0
            Starbases = 0
            Stars = 0 }

    { state with
        CurrentSector = (3, 3)
        Enterprise = enterprise }

let private addKlingonAt position (state: State.State) =
    let quadrantId = state.CurrentQuadrant
    let quadrant = state.Galaxy.Quadrants[fst quadrantId, snd quadrantId]
    quadrant.Sectors[fst position, snd position] <- Sector.Klingon (Klingon.createKlingon (FixedRandom 0.5) position)
    state.Galaxy.Quadrants[fst quadrantId, snd quadrantId] <- { quadrant with Klingons = quadrant.Klingons + 1 }
    { state with TotalKlingons = state.TotalKlingons + 1 }

let private playBot seed maxTurns =
    let result, output =
        captureOutput (fun () ->
            let random = Random(seed)
            let initial = State.createState random |> Program.startGame random |> Program.shortRangeScan
            BotRunner.run random maxTurns false false initial)

    result, output

[<Tests>]
let observationTests =
    testList "Bot observation" [
        test "reports visible contacts when short-range sensors operate" {
            let state = botState 3000 0 |> addKlingonAt (5, 3)
            let observation = Bot.observe state

            Expect.equal observation.KlingonsHere [ (5, 3) ] "visible Klingon position should be exposed"
            Expect.isTrue observation.ShortRangeSensorsOk "sensor status should be operational"
        }

        test "hides current-quadrant contacts when short-range sensors are damaged" {
            let state = botState 3000 0 |> addKlingonAt (5, 3)

            let state =
                { state with
                    Enterprise = { state.Enterprise with ShortRangeSensors = -1.0 } }

            let observation = Bot.observe state

            Expect.isEmpty observation.KlingonsHere "contacts must be hidden when sensors are out"
            Expect.isFalse observation.ShortRangeSensorsOk "sensor status should report damage"
        }
    ]

[<Tests>]
let policyTests =
    testList "Bot policy" [
        test "raises shields before attacking an adjacent Klingon" {
            let state = botState 3000 0 |> addKlingonAt (4, 3)
            let action, _ = Bot.chooseAction (Bot.observe state) Bot.emptyMemory
            Expect.equal action (Bot.SetShields 1500) "combat should first establish a shield reserve"
        }

        test "fires a photon torpedo at an aligned Klingon with a clear path" {
            let state = botState 1000 2000 |> addKlingonAt (5, 3)
            let action, _ = Bot.chooseAction (Bot.observe state) Bot.emptyMemory
            Expect.equal action (Bot.FireTorpedoes 7) "aligned eastern Klingon should be targeted on course 7"
        }

        test "requests repairs when docked with damaged devices" {
            let state = botState 3000 0

            let state =
                { state with
                    Enterprise =
                        { state.Enterprise with
                            IsDocked = true
                            WarpEngines = -0.5 } }

            let action, _ = Bot.chooseAction (Bot.observe state) Bot.emptyMemory
            Expect.equal action Bot.RequestRepair "docked bot should authorize repairs"
        }
    ]

[<Tests>]
let botCliTests =
    testList "Bot command line" [
        test "no arguments selects interactive mode" {
            Expect.equal (App.parseArguments [||]) App.RunInteractive "default mode should be interactive"
        }

        test "parses bot seed, turn limit, and trace options" {
            let parsed = App.parseArguments [| "--ai"; "--seed"; "42"; "--max-turns"; "75"; "--trace"; "--step" |]
            Expect.equal parsed (App.RunBot(Some 42, 75, true, true)) "all AI options should parse"
        }

        test "help and invalid arguments are handled explicitly" {
            Expect.equal (App.parseArguments [| "--help" |]) App.ShowHelp "help should be reported"
            Expect.equal (App.parseArguments [| "--unknown" |]) (App.InvalidArguments "Unknown argument '--unknown'.") "unknown option should fail"
            Expect.equal (App.parseArguments [| "--ai"; "--max-turns"; "0" |]) (App.InvalidArguments "Invalid max-turns value '0'.") "non-positive limit should fail"
        }
    ]

[<Tests>]
let botIntegrationTests =
    testList "Bot integration" [
        test "seeded bot plays a complete deterministic game" {
            let first, firstOutput = playBot 1 200
            let second, _ = playBot 1 200

            Expect.equal first second "same seed should reproduce the entire bot-played game"
            Expect.equal first.EndOfGameReason (Some Endings.TooLong) "seed 1 run should end at the mission deadline"
            Expect.isTrue (firstOutput.Contains("[AI] Turn 1:")) "bot decisions should be visible in the transcript"
        }

        test "turn limit stops an unfinished game" {
            let result, output = playBot 1 5
            Expect.equal result.EndOfGameReason None "short run should stop before an ending"
            Expect.isTrue (output.Contains("Turn limit reached after 5 turns")) "limit diagnostic should be printed"
        }

        test "step mode waits for SPACE or ENTER before each turn" {
            let keys = [ ConsoleKey.X; ConsoleKey.Spacebar; ConsoleKey.Enter; ConsoleKey.Spacebar ]
            let mutable reads = 0

            let readKey () =
                let key = keys[reads]
                reads <- reads + 1
                key

            let result, output =
                captureOutput (fun () ->
                    let random = Random(1)
                    let initial = State.createState random |> Program.startGame random |> Program.shortRangeScan
                    BotRunner.runWithKeyReader readKey random 3 false true initial)

            Expect.equal result.EndOfGameReason None "three stepped turns should stop at the turn limit"
            Expect.equal reads 4 "ignored key should wait, and each accepted key should execute one turn"
            Expect.equal (output.Split("[AI] Press SPACE or ENTER for the next turn...").Length - 1) 3 "one prompt should precede each turn"
            let turns =
                output.Split('\n')
                |> Array.filter (fun line -> line.StartsWith("[AI] Turn ") && not (line.StartsWith("[AI] Turn limit")))

            Expect.equal turns.Length 3 "exactly three turns should execute"
            Expect.isTrue (output.Contains("Turn limit reached after 3 turns")) "limit should be reported after the final stepped turn"
        }
    ]
