# StarTrek

An F# port of the 1978 Super Star Trek console game, originally written in BASIC and published in *BASIC Computer Games* by David H. Ahl.

This started as a personal project for learning functional programming and F#. It is still a work in progress; bugs and differences from the original may remain. Suggestions and improvements are welcome.

## Requirements

- .NET 11 SDK

The game project targets `net11.0` and the test project uses Expecto.

## Build

From the repository root:

```powershell
dotnet build StarTrek.sln
```

## Run

```powershell
dotnet run --project StarTrek\StarTrek.fsproj
```

The game is played interactively in the console. Enter commands at the `COMMAND?` prompt.

### Watch the bot

A small deterministic rule-based bot can play the game for you. Each decision is printed before the normal game output, so you can watch the turns unfold:

```powershell
dotnet run --project StarTrek\StarTrek.fsproj -- --ai
```

Bot options:

| Option | Effect |
| --- | --- |
| `--seed N` | Seed the game's random generator for a repeatable game |
| `--max-turns N` | Stop after `N` bot decisions (default `1000`) |
| `--trace` | Print extra state details for each bot decision |
| `--step` | Wait for SPACE or ENTER before each bot decision |
| `--help` | Show command-line help |

For example, to watch a seeded game with extra decision details:

```powershell
dotnet run --project StarTrek\StarTrek.fsproj -- --ai --seed 42 --trace
```

To control the pace, add `--step`. After each turn the bot waits; press SPACE or ENTER to play the next turn. Other keys are ignored, and Ctrl+C stops the game.

```powershell
dotnet run --project StarTrek\StarTrek.fsproj -- --ai --step
```

## Test

Run the Expecto suite with:

```powershell
dotnet run --project StarTrek.Tests\StarTrek.Tests.fsproj
```

The tests use Expecto's console runner; `dotnet test` does not discover them.

## Commands

| Command | Action |
| --- | --- |
| `NAV` | Set course and warp factor |
| `SRS` | Short-range sensor scan |
| `LRS` | Long-range sensor scan |
| `PHA` | Fire phasers |
| `TOR` | Fire photon torpedoes |
| `SHE` | Raise or lower shields |
| `DAM` | View damage control reports and, when docked, request repairs |
| `COM` | Use the library computer |
| `XXX` | Resign your command |

Entered commands are trimmed and case-insensitive. The library computer provides status, targeting, navigation, direction/distance, galaxy-map, and navigation-direction information.

## Project layout

- `StarTrek/StarTrek.fsproj` — the F# console game executable.
- `StarTrek/Program.fs` — game loop, commands, navigation, combat, docking, and scoring rules.
- `StarTrek/Bot.fs` — pure rule-based bot observation, memory, and decision policy.
- `StarTrek/BotRunner.fs` — executes bot actions through the game rules and prints the visible transcript.
- `StarTrek/App.fs` — command-line parsing, interactive/bot mode selection, and process exit codes.
- `StarTrek/State.fs`, `Quadrant.fs`, `Sector.fs`, `Enterprise.fs`, `Klingon.fs`, `Star.fs`, `Starbase.fs`, `EmptySpace.fs` — game state and domain types.
- `StarTrek/Computer.fs` — library-computer commands.
- `StarTrek/Input.fs`, `Menu.fs`, `Menu2.fs` — console input and menu handling.
- `StarTrek.Tests/StarTrek.Tests.fsproj` — Expecto regression tests for game rules, bot policy, and command-line parsing.
- `StarTrek/st.bas` — the original BASIC source, kept as a behavioural reference and not compiled.
- `AGENTS.md` and `FSHARP.md` — development guidelines and verified project facts for contributors.

## Original game

The original BASIC source is part of this repository at [StarTrek/st.bas](StarTrek/st.bas) and is also available at [Pooncarie/StarTrek on GitHub](https://github.com/Pooncarie/StarTrek/blob/master/StarTrek/st.bas).

The BASIC version can be run with [Vintage BASIC](http://www.vintage-basic.net/games.html).
