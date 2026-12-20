module BotRunner

open System
open System.Globalization
open System.IO
open Domain
open State
open Bot

let private formatNumber (value: double) = value.ToString("R", CultureInfo.InvariantCulture)

let private withSuppliedInput (input: string) action =
    let originalInput = Console.In

    try
        Console.SetIn(new StringReader(input))
        action ()
    finally
        Console.SetIn(originalInput)

let private describeAction action =
    match action with
    | ShortRangeScan -> "short-range scan"
    | Navigate(course, warpFactor) -> $"navigate course {course} at warp {formatNumber warpFactor}"
    | FirePhasers units -> $"fire phasers with {units} units"
    | FireTorpedoes course -> $"fire a photon torpedo on course {course}"
    | SetShields units -> $"set shields to {units} units"
    | RequestRepair -> "authorize technician repairs"

let private executeAction (random: Random) state action =
    match action with
    | ShortRangeScan -> Program.shortRangeScan state
    | Navigate(course, warpFactor) ->
        let input = $"{course}\n{formatNumber warpFactor}\n"
        withSuppliedInput input (fun () -> Program.navigate random state)
    | FirePhasers units ->
        withSuppliedInput $"{units}\n" (fun () -> Program.firePhasers random state)
    | FireTorpedoes course ->
        withSuppliedInput $"{course}\n" (fun () -> Program.photonTorpedoes random state)
    | SetShields units ->
        withSuppliedInput $"{units}\n" (fun () -> Program.shieldControl state)
    | RequestRepair ->
        withSuppliedInput "Y\n" (fun () -> Program.damageControl state)

let runWithKeyReader (readKey: unit -> ConsoleKey) (random: Random) (maxTurns: int) (trace: bool) (step: bool) (initialState: State) =
    let rec waitForStep () =
        match readKey () with
        | ConsoleKey.Spacebar
        | ConsoleKey.Enter -> ()
        | _ -> waitForStep ()

    let rec loop state memory turns =
        match state.EndOfGameReason with
        | Some _ -> Program.endOfGame state
        | None when turns >= maxTurns ->
            printfn $"[AI] Turn limit reached after {turns} turns without an ending."
            state
        | None ->
            if step then
                printf "[AI] Press SPACE or ENTER for the next turn..."
                waitForStep ()
                printfn ""

            let observation = Bot.observe state
            let action, nextMemory = Bot.chooseAction observation memory
            printfn $"[AI] Turn {turns + 1}: {describeAction action}"

            if trace then
                let enterprise = observation.Enterprise

                printfn
                    $"[AI]   quadrant {fst observation.Quadrant + 1},{snd observation.Quadrant + 1}; sector {fst observation.Sector + 1},{snd observation.Sector + 1}; energy {enterprise.Energy}; shields {enterprise.ShieldEnergy}; torpedoes {enterprise.Torpedoes}; docked {enterprise.IsDocked}; contacts {observation.KlingonsHere.Length}"

            let nextState =
                executeAction random state action |> Program.resolveTurnEnd

            loop nextState nextMemory (turns + 1)

    loop initialState Bot.emptyMemory 0

let run (random: Random) (maxTurns: int) (trace: bool) (step: bool) (initialState: State) =
    runWithKeyReader (fun () -> Console.ReadKey(true).Key) random maxTurns trace step initialState
