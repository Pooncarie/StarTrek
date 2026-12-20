module BotRunner

open System
open State

val runWithKeyReader:
    readKey: (unit -> ConsoleKey) ->
    random: Random ->
    maxTurns: int ->
    trace: bool ->
    step: bool ->
    initialState: State ->
    State

val run: random: Random -> maxTurns: int -> trace: bool -> step: bool -> initialState: State -> State
