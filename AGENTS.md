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
  not discover these tests and is not verification here.
- **Entry point:** `StarTrek/Program.fs` (`main`) is an interactive console game
  loop. Input comes from standard input and output goes to the console. Game
  endings are returned as `State.EndOfGameReason`; `main` chooses the process
  exit code (`0` for Won/Quit or end-of-input, `1` for other endings).
- **Source layout:** 15 `.fs` modules, each with a matching `.fsi` signature file.
  Compile order in `StarTrek/StarTrek.fsproj` is significant: `Domain`,
  `Enterprise`, `Klingon`, `Star`, `EmptySpace`, `Starbase`, `Sector`, `Quadrant`,
  `State`, `QuadrantNames`, `Input`, `Menu`, `Menu2`, `Computer`, `Program`.
  `Program.fs` holds the main game rules and loop; `Computer.fs` holds the
  library-computer commands.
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
  in place during play. `State.createState` takes an explicit `Random` and builds
  a fresh independent galaxy; `Quadrant.createQuadrant` also requires that
  generator. `Domain.rnd` remains a process-wide generator passed into Program
  rules. Prefer seeded `Random` instances in tests and account for shared array
  references when changing game logic.
- **Reference implementation:** `StarTrek/st.bas` is the original 1978 BASIC game.
  It is a behavioural reference only and is not compiled. This F# port is not
  guaranteed to match it; the README notes that bugs are known.
- **Branches:** `devel` is the current development branch, created from `master`
  at `e117226`; `master` tracks `origin/master`. `origin` is
  `https://github.com/Pooncarie/StarTrek`.
- **Working directory:** the game does not read configuration or data files at
  runtime; its state is in memory. Console input is read through `Input.readLine`.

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

- **Shared mutable state and global randomness.** The sector arrays are mutated
  in place and `Domain.rnd` is still process-wide for Program rules. State
  creation and several helpers accept a `Random`; seeded or repeatable checks
  should use fresh states and controlled generators explicitly.
- **The port has known correctness defects.** Do not assume an existing rule is
  right merely because it exists; compare changed game logic with the original
  BASIC and the relevant state transitions.

---

## Working with the owner

`⟨decide⟩` items are the owner's to resolve. Surface them with a recommendation
rather than deciding them silently.
