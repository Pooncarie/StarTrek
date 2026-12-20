module App

type CliParseResult =
    | RunInteractive
    | RunBot of seed: int option * maxTurns: int * trace: bool * step: bool
    | ShowHelp
    | InvalidArguments of string

val defaultMaxTurns: int

val usage: string list

val parseArguments: argv: string array -> CliParseResult

val main: argv: string array -> int
