# F# Development Guidelines

Operating instructions for an agent working in this solution.

**Read `FSHARP.md` at the repository root before writing code. It is binding.**

This file records the project facts those rules defer to. It does not repeat the
rule set — the general rules live only in `FSHARP.md`, so there is one source of
truth. The one deliberate exception is the verification contract below, because
it is the binding every change must meet. If your tooling can load only one file,
generate this file by concatenating it with `FSHARP.md` rather than maintaining a
second copy of the rules.

`⟨Like this⟩` marks an open question for the project owner. An agent must not
resolve one silently — raise it and say what you would do.

---

## Project facts

Verified from this repository and this machine, not assumed. Re-verify when the
build or tooling changes; an out-of-date fact here is a defect, because an agent
will act on it confidently.

- **Runtime:** .NET SDK `11.0.101` is installed; `StarTrek/StarTrek.fsproj` targets
  `net11.0` (.NET runtime 11.0.1 is installed). There is no `global.json`, so the
  SDK floats to whatever is installed `⟨decide: pin the SDK⟩`.
- **Solution:** `StarTrek.sln` contains `StarTrek` — an SDK-style F# console
  executable in `StarTrek\StarTrek.fsproj` — and `StarTrek.Tests`, its Expecto
  test project.
- **Build:** `dotnet build StarTrek.sln`. Confirmed 0 warnings, 0 errors
  (verified with `-p:NuGetAudit=false`; the vulnerability-audit feed was
  unreachable on the build machine, producing an environmental `NU1900`).
  Building `StarTrek\StarTrek.fsproj` directly also works.
- **Tests:** `StarTrek.Tests\StarTrek.Tests.fsproj` is an Expecto console-runner
  project targeting `net11.0` and referencing the game project. Run
  `dotnet run --project StarTrek.Tests\StarTrek.Tests.fsproj`. `dotnet test` does
  not discover these tests and is not verification here. `CoreTests.fs` covers
  game rules and `BotTests.fs` covers policy, CLI parsing, and seeded self-play.
- **Entry point:** `StarTrek/App.fs` (`main`) chooses interactive or bot mode.
  `StarTrek/Program.fs` (`mainLoop`) is the interactive console game loop. Input
  comes from standard input and output goes to the console. Game endings are
  returned as `State.EndOfGameReason`; `App` chooses the process exit code (`0`
  for Won/Quit or end-of-input, `1` for other endings, `2` for bad arguments).
- **Bot:** `StarTrek/App.fs --ai` starts the rule-based player. `Bot.fs` is the
  pure observation/decision module, `BotRunner.fs` executes decisions through
  the existing Program rules, and `--seed`, `--max-turns`, `--trace`, and
  `--step` are supported. AI mode prints each decision before normal game output.
  Step mode waits for SPACE or ENTER before every turn and requires an
  interactive console; `BotRunner.runWithKeyReader` is its testable entry point.
- **Source layout:** 18 `.fs` modules, each with a matching `.fsi` signature file.
  Compile order in `StarTrek/StarTrek.fsproj` is significant: `Domain`,
  `Enterprise`, `Klingon`, `Star`, `EmptySpace`, `Starbase`, `Sector`, `Quadrant`,
  `State`, `QuadrantNames`, `Input`, `Menu`, `Menu2`, `Computer`, `Bot`,
  `Program`, `BotRunner`, `App`. `Program.fs` holds the main game rules and human
  loop, `Computer.fs` the library-computer commands, and the final three own the
  bot policy, execution/CLI, and entry point.
- **F# structure:** update a module's `.fsi` whenever its public surface changes.
  A new file needs both entries in the project file, in dependency order.
- **Dependencies:** the game project has no `PackageReference`s and uses only the
  .NET/F# standard libraries. The test project references `Expecto` `11.1.1`
  (approved by the owner). There is no central package management. Adding another
  package needs approval; prefer the standard library and existing packages.
- **Formatting:** no `.editorconfig`, Fantomas configuration or tool manifest.
  Match the surrounding code `⟨decide: adopt a formatter⟩`.
- **Game state and effects:** `State` and `Galaxy` are passed explicitly and are
  mostly immutable records, but `Quadrant.Sectors` is a mutable `array2d` updated
  in place during play. Randomness is injected explicitly: `State.createState`,
  `Quadrant.createQuadrant`, navigation, combat, and `mainLoop` take a `Random`.
  There is no global random generator; `main` creates one per session. Pass a
  seeded `Random` in tests and account for shared array references when changing
  game logic.
- **Reference implementation:** `StarTrek/st.bas` is the original 1978 BASIC game.
  It is a behavioural reference only and is not compiled. This F# port is not
  guaranteed to match it; the README notes that bugs are known.
- **Branches:** `master` is the only long-lived branch and tracks `origin/master`.
  Do development on short-lived branches created from `master`, then merge them
  into `master` and delete them when complete. `origin` is
  `https://github.com/Pooncarie/StarTrek`.
- **Working directory:** the game does not read configuration or data files at
  runtime; its state is in memory. Human console input is read through
  `Input.readLine`. Bot mode supplies follow-up answers through temporary
  in-memory console input and restores the original input afterwards.

---

## Required verification

A code change is not complete until:

1. `dotnet build StarTrek.sln` succeeds with 0 errors, and any new warnings have
   been investigated.
2. `dotnet run --project StarTrek.Tests\StarTrek.Tests.fsproj` passes with
   0 failed and 0 errored tests. Add or update deterministic regression tests
   for the affected behaviour first where practical, including a failure path
   where one exists.
3. For behaviour not covered by tests, exercise it through the console game or a
   focused script/self-check.

Report the exact commands and observed results, including the number of tests
passed. A build alone is not proof that gameplay changed correctly. If any check
cannot run, say so and mark the change unverified. Never describe output you did
not see.

---

## Known hazards

- **Shared mutable state and explicit randomness.** The sector arrays are
  mutated in place. Game paths take a `Random` explicitly; reuse of a generator
  advances its sequence, so seeded checks should use fresh states and controlled
  generators for repeatable results.
- **The port has known correctness defects.** Do not assume an existing rule is
  right merely because it exists; compare changed game logic with the original
  BASIC and the relevant state transitions.

---

## Working with the owner

`⟨decide⟩` items are the owner's to resolve. Surface them with a recommendation
rather than deciding them silently.
