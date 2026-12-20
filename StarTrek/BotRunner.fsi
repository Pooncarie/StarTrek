module BotRunner

open System
open State

val run: random: Random -> maxTurns: int -> trace: bool -> initialState: State -> State
