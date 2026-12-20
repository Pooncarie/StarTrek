module App

open System
open System.Globalization
open Domain
open Enterprise
open State

type CliParseResult =
    | RunInteractive
    | RunBot of seed: int option * maxTurns: int * trace: bool * step: bool
    | ShowHelp
    | InvalidArguments of string

let defaultMaxTurns = 1000

let usage =
    [ "StarTrek - F# port of the 1978 Super Star Trek console game"
      ""
      "Usage:"
      "  StarTrek                     Play interactively"
      "  StarTrek --ai [options]      Watch the rule-based bot play"
      ""
      "Options:"
      "  --seed N                     Seed the game's random generator"
      "  --max-turns N                Stop the bot after N turns (default 1000)"
      "  --trace                      Print extra bot decision details"
      "  --step                       Wait for SPACE or ENTER before each bot turn"
      "  --help                       Show this help" ]

let parseArguments (argv: string array) =
    let rec parseAi seed maxTurns trace step remaining =
        match remaining with
        | [] -> RunBot(seed, maxTurns, trace, step)
        | "--trace" :: rest -> parseAi seed maxTurns true step rest
        | "--step" :: rest -> parseAi seed maxTurns trace true rest
        | "--seed" :: value :: rest ->
            match Int32.TryParse(value, NumberStyles.Integer, CultureInfo.InvariantCulture) with
            | true, parsed -> parseAi (Some parsed) maxTurns trace step rest
            | false, _ -> InvalidArguments $"Invalid seed '{value}'."
        | "--max-turns" :: value :: rest ->
            match Int32.TryParse(value, NumberStyles.Integer, CultureInfo.InvariantCulture) with
            | true, parsed when parsed > 0 -> parseAi seed parsed trace step rest
            | _ -> InvalidArguments $"Invalid max-turns value '{value}'."
        | "--seed" :: [] -> InvalidArguments "--seed requires a value."
        | "--max-turns" :: [] -> InvalidArguments "--max-turns requires a value."
        | unknown :: _ -> InvalidArguments $"Unknown or misplaced argument '{unknown}'."

    if argv.Length = 0 then
        RunInteractive
    elif argv |> Array.exists (fun argument -> argument = "--help" || argument = "-h") then
        ShowHelp
    elif argv.[0] = "--ai" then
        parseAi None defaultMaxTurns false false (List.ofArray argv.[1..])
    else
        InvalidArguments $"Unknown argument '{argv.[0]}'."

let private exitCodeFor state =
    match state.EndOfGameReason with
    | Some Endings.Won
    | Some Endings.Quit -> 0
    | Some _ -> 1
    | None -> 1

let private runHuman () =
    let random = Random()
    Program.printList (drawEnterprise ())

    try
        let finalState = Program.mainLoop random
        exitCodeFor finalState
    with :? System.IO.EndOfStreamException ->
        0

let private runBot seed maxTurns trace step =
    if step && Console.IsInputRedirected then
        eprintfn "Error: --step requires an interactive console."
        2
    else
        let random =
            match seed with
            | Some value -> Random(value)
            | None -> Random()

        Program.printList (drawEnterprise ())

        let initialState =
            State.createState random
            |> Program.startGame random
            |> Program.shortRangeScan

        let finalState = BotRunner.run random maxTurns trace step initialState
        exitCodeFor finalState

[<EntryPoint>]
let main argv =
    match parseArguments argv with
    | ShowHelp ->
        Program.printList usage
        0
    | InvalidArguments message ->
        eprintfn $"Error: {message}"
        Program.printList usage
        2
    | RunInteractive -> runHuman ()
    | RunBot(seed, maxTurns, trace, step) -> runBot seed maxTurns trace step
