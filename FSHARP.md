# F# Coding Rules

These are general F# coding rules, intended to be used as standing instructions when writing or reviewing F# code.

---

## Application and assumptions

- These rules assume a .NET F# codebase built with the normal SDK tooling. They do not assume a particular web framework, database, test framework or project layout.
- Project-specific facts override these rules. Compiler version, target framework, enabled language features, lint and formatting configuration, and the project's own conventions all take precedence.
- F# scripts, notebooks and throwaway analysis may relax the rules on module boundaries, signature files and testing; they do not relax the rules on correctness, resource disposal or untrusted input.
- Where the codebase already establishes a convention that conflicts with a rule here, follow the codebase and note the conflict rather than rewriting it silently.
- Do not assume a function, library, language feature or framework capability exists. Confirm it against the project's actual target and dependencies before relying on it.

---

## Operating rules

- **O1. Verify before claiming.** Build the code and run the relevant tests. Report the exact commands and the observed outcome.
- **O2. Unverified is a stated outcome.** If verification could not run, say so and mark the change unverified. Never describe output you did not see.
- **O3. Do not expand tooling silently.** Ask before adding packages, installing tools, adding build steps or changing configuration.
- **O4. State assumptions and open questions.** Identify assumptions explicitly rather than inventing requirements or making unstated design decisions.
- **O5. Deviate transparently.** When a rule is infeasible or conflicts with project conventions, say which rule, why, and prefer the smallest safe change.
- **O6. Preserve scope.** Do not introduce unrelated refactoring, renaming or formatting while implementing a specific request. Raise improvements separately.
- **O7. Distinguish facts from assumptions.** Do not claim that an API, language feature or runtime behaviour is available without establishing it.
- **O8. Do not infer architecture**. Do not assume a repository layer, mediator pattern, dependency injection container, ORM, logging framework or other architectural component exists unless it is present in the project.
- **O9. Close with what you skipped.** End a change with one or two lines: what you deliberately did not build, what you did not verify, and any risk the reader must know. This is the per-change form of O2.

---

## Design

- **D1. Separate the core from the edges.** Keep domain logic independent of I/O, configuration, current time and frameworks. Pass dependencies in rather than reading ambient state.
- **D2. Keep module interfaces deliberate.** A module has a clear public surface. Keep helpers `private`; do not widen an interface for a single caller. Use signature files (`.fsi`) where the project already does, or where the public surface deserves pinning down.
- **D3. Make illegal states unrepresentable.** Prefer records and discriminated unions that cannot express an invalid combination over loosely related primitives and boolean flags.
- **D4. Prefer pure functions.** A function whose result depends only on its arguments is easier to test and reason about. Push effects to the boundary rather than through the middle of a computation.
- **D5. Start simple.** Prefer clear code and a suitable data structure over premature optimisation. Optimise against measurement.
- **D6. Avoid unnecessary abstraction.** Add wrappers, interfaces or extra layers only for a concrete benefit in clarity, reuse or testability. Do not generalise for a hypothetical second caller.
- **D7. Understand the call chain before changing shared code.** Find the callers of a function, type or module before altering its contract, and update every affected site.
- **D8. Do not encode behaviour in strings.** Use a typed field or explicit parameter. Conventions embedded in a string are invisible at the call site and leak the moment one code path forgets them.
- **D9. Match the surrounding style.** Follow the idiom of the module being edited rather than importing a different one. Consistency beats personal preference.
- **D10. Keep functions small and named for intent.** A function should do one describable thing. Prefer several small functions over one long match with nested branches.
- **D11. Measure collection and pipeline performance.** Do not assume that a sequence pipeline, list transformation or array operation is faster based on appearance. For performance-sensitive code, measure representative workloads and consider allocations as well as execution time.
- **D12. Prefer explicit dependencies.** Pass collaborators explicitly through parameters, records or constructors. Avoid reaching into global containers, service locators or ambient context from domain logic.
- **D13. Treat allocations as a measurable cost.** In performance-sensitive paths consider allocation behaviour as well as execution time. Avoid unnecessary intermediate collections, string allocations and closure creation where measurement shows they matter.
- **D14. Take the smallest complete change.** Work the ladder in order and stop at the first rung that fully works: (1) does this need to exist at all; (2) is it already in this codebase — a helper, type or pattern; (3) does the standard library or a platform feature do it; (4) is it already an installed dependency; (5) can it be one line a reader understands at a glance; (6) otherwise the minimum that works. Run the ladder after reading the code the change touches, never instead of reading it. "Complete" means callers, signature files and tests are included; it does not mean extra features.
- **D15. Say what you declined.** When you skip a feature, option or flexibility the request did not need, name it in one line and say what would justify adding it. A silent omission and a considered omission look identical in a diff.
- **D16. Mark deliberate shortcuts with a ceiling.** A shortcut with a known limit carries a one-line comment: `shortcut: <the limit>, <when to upgrade>`. Keep the marker consistent so deferrals can be listed in one pass and do not quietly become permanent.

---

## Types and domain modelling

- **T1. Use records for data and discriminated unions for alternatives.** Prefer pattern matching over flags, sentinel values and magic numbers.
- **T2. Wrap domain identifiers where it adds value.** Use single-case unions with controlled construction when they prevent accidental mixing of identifiers, enforce validation or make the domain clearer. Do not introduce wrapper types mechanically.
- **T3. Validate in the smart constructor.** `tryCreate` returns `Result`. `create` should only be used when validity is already established or when failure is a programmer error.
- **T4. Apply `[<RequireQualifiedAccess>]`** where unqualified case names would be ambiguous at call sites, and to namespaces of related helpers where it aids discovery. Do not apply it mechanically where it adds no clarity.
- **T5. Avoid `null`.** Use `Option`. Convert at interop boundaries with `Option.ofObj`; prefer `String.IsNullOrWhiteSpace` and `isNull` only where the platform demands it.
- **T6. Keep matches exhaustive.** Do not add a wildcard case merely to silence a warning. Handle every case deliberately; let the compiler tell you when a new case appears.
- **T7. Confine `mutable`.** Prefer immutable values for ordinary domain modelling. Use mutation deliberately where it improves performance or simplifies an algorithm, builder or integration boundary. Keep mutable state local and its ownership clear.
- **T8. Name for the domain.** PascalCase for types, union cases and members; camelCase for functions and values. Use full words except for established domain abbreviations.
- **T9. Annotate public boundaries.** Give explicit parameter and return types on public functions and module members; let inference work inside implementations. Avoid annotations that unnecessarily restrict useful generic inference.
- **T10. Avoid partial functions in general code.** Prefer `tryFind`, `tryHead` and explicit `Result` handling over `List.head`, `Option.get` and indexing that can fail. Where a partial function is justified by a proven precondition, make that precondition clear.
- **T11. Choose collections deliberately.** Use lists, arrays, sequences or other collection types according to their access patterns, mutation requirements and performance characteristics. Do not use `seq` automatically as a general-purpose collection.
- **T12. Be aware of lazy evaluation.** A sequence may not execute until enumerated, and repeated enumeration may repeat work or side effects. Materialise a sequence when a stable, reusable result is required.
- **T13. Make numeric conversions deliberate.** Do not assume conversions are lossless. Consider overflow, truncation and precision, particularly when converting between integers, floating-point values and `decimal`. Use the numeric type appropriate to the problem.
- **T14. Use units of measure where they prevent meaningful errors.** Consider units of measure for domain values where confusing quantities would cause incorrect results. Do not introduce them for every numeric value when they add little practical benefit.
- **T15. Contain .NET interop complexity.** Handle nullability, exceptions and mutable framework objects at integration boundaries. Convert external representations into the application's domain types before passing them through core logic.
- **T16. Convert primitives into domain types early.** Strings, integers and GUIDs arriving from external boundaries should become domain types as soon as practical.
- **T17. Prefer total functions.** A function should produce a valid result for every value permitted by its parameter types. If some inputs are invalid, represent that in the types or return Result rather than relying on runtime failures.

---

## Errors and validation

- **E1. Use `Result` for expected failure.** Validation, parsing and user-input errors are values, not exceptions. Compose with the project's existing helper library if it has one.
- **E2. Reserve exceptions for genuine faults** — broken invariants, unreachable states, missing configuration, I/O failure the caller cannot reasonably handle.
- **E3. Fail fast at start-up for configuration.** Missing or invalid configuration is a deployment fault; surface it immediately and clearly rather than defaulting silently.
- **E4. Validate at the boundary.** Treat external input as untrusted. Validate once at the edge — request input, file contents, command-line arguments, deserialised data — rather than repeatedly in trusted internals.
- **E5. Never swallow a failure silently.** Propagate failures with enough information for the caller to handle them. Log at the layer that owns the decision to handle, report or terminate the operation. Avoid logging the same failure repeatedly as it travels through the call chain.
- **E6. Preserve error detail.** Retain the original error information when propagating or translating an error. Do not replace useful diagnostic information with a generic message. Do not expose sensitive implementation details to external callers.
- **E7. Do not use exceptions for control flow** in hot paths or expected branches.
- **E8. Do not expose implementation exceptions across a module boundary.** Translate to the module's documented error type, preserving the original exception as an inner exception or equivalent diagnostic information where appropriate.
- **E9. Avoid `failwith` in domain logic.** Prefer `Result`, `invalidArg` for programmer errors, and explicit validation for user errors. Document every exception a public function may raise.
- **E10. Minimalism stops at safety.** Never reduce, for brevity: validation at a trust boundary, error handling that prevents data loss, security controls, accessibility, or anything the user explicitly asked for. These are the floor, not a trade-off.

---

## Resources and effects

- **R1. Dispose every `IDisposable` with `use` or `use!`.** Do not rely on the garbage collector for connections, readers, streams, handles or timers.
- **R2. Keep resource lifetimes as short as practical.** Acquire resources only when needed and release them promptly. Do not keep a resource open across unrelated work or lengthy operations. Where its lifetime must span an asynchronous operation, make that lifetime explicit.
- **R3. Respect resource-specific access and locking rules.** Understand whether a resource permits simultaneous reads and writes, and whether open handles or transactions impose locks. Close or release resources when required by the underlying system before performing conflicting operations.
- **R4. Centralise resource creation.** Open connections, clients and other shared resources through one place that applies the required configuration, rather than constructing them ad hoc.
- **R5. Return pooled resources promptly.** Dispose pooled connections and other pooled resources promptly so they can be reused. Do not assume that delayed disposal always holds a lock; understand the behaviour of the particular resource and provider.
- **R6. Keep effects at the edge.** Reading the clock, filesystem, environment or network belongs in the outer layer, not in domain computation. Inject what the core needs.
- **R7. Do not let cleanup obscure the primary failure.** Use `use` or `use!` to ensure disposal is attempted. Do not assume disposal cannot throw. Where disposal can fail, handle that possibility deliberately so that a cleanup failure does not hide the original operation failure.

---

## Concurrency and asynchronous code

- **A1. Prefer one asynchronous model within a call path.** Use `task { }` or `async { }` consistently where practical. Convert explicitly at boundaries when interoperability is required. Avoid unnecessary mixing because it makes cancellation, exception propagation and execution behaviour harder to follow.
- **A2. Never block on asynchronous work from a request or UI path.** `.Result`, `.Wait()` and `Async.RunSynchronously` risk deadlock and thread starvation. Await instead.
- **A3. Await every task you start.** Do not leave fire-and-forget work whose failure disappears; if it must be detached, record why and how failures are observed.
- **A4. Propagate cancellation** wherever the API accepts a token, and check it between long-running operations.
- **A5. Protect shared mutable state explicitly.** Prefer immutable data and message passing. Where state must be shared, use the platform's synchronisation primitives and document the ownership and lifetime of the state.
- **A6. Keep critical sections short.** Do not perform I/O, allocation or long computation while holding a lock.
- **A7. Parallelism is a design choice.** Do not introduce parallel execution merely because work is asynchronous. Consider ordering requirements, shared resources, rate limits and workload size.

---

## Data and persistence

- **P1. Parameterise every statement.** Never interpolate values into SQL or any other query language; pass them as parameters.
- **P2. Centralise connection configuration.** Timeouts, pragmas, pooling and credentials belong in one implementation, not scattered across call sites.
- **P3. Make transactions explicit.** Use a transaction when a group of writes must succeed or fail as a unit, so a failure cannot leave a partial update.
- **P4. Distinguish source-of-truth data from derived caches.** Caches may be dropped and regenerated; never let a cache decide correctness.
- **P5. Keep schema and code in step.** A schema change requires the appropriate migration or schema script and corresponding mapping-code changes. State clearly whether a migration was merely created, applied to a development database, or applied to a deployed database. Never apply changes to a live database without explicit authorisation.
- **P6. Resolve data-file paths explicitly.** A relative path resolves against the current working directory, which differs between an IDE, a test runner and a deployed host. Prefer an absolute or explicitly configured path.
- **P7. Never point tests or tooling at a store shared with real data.** Use a dedicated test store or an in-memory one.

---

## Boundaries and configuration

- **B1. Configuration comes from the project's documented sources.** Do not read configuration through an ad-hoc mechanism or hardcode values that vary by environment.
- **B2. Read configuration once, at start-up,** validate it, and pass a typed options value rather than re-reading keys throughout the code.
- **B3. Secrets never belong in source control.** Use the project's secret store or environment variables.
- **B4. Give each deployable component its own identity** where the application has multiple components or shared infrastructure — cookie, key or storage prefix — so components on related hosts or paths cannot collide.
- **B5. Give each component its own telemetry or logging identity** where separate components need to be distinguished operationally.
- **B6. Do not assume the working directory** for content, templates, static assets or deployment files; resolve relative paths against an explicit root.
- **B7. Fail with a clear message when a required setting is absent,** naming the setting.

---

## Testing and verification

- **X1. Test caller-visible behaviour.** Cover meaningful branches, boundary values and failure paths; do not mechanically test private helpers.
- **X2. Make tests deterministic.** No dependence on wall clock, locale, timezone, network, random seed or a shared store.
- **X3. Keep tests independent of the working directory** and of execution order.
- **X4. Confirm the test command actually runs tests.** A runner that discovers nothing reports success with no tests executed; verify the count.
- **X5. Do not change production behaviour solely to make a test compile.** Add the smallest seam that justifies itself.
- **X6. Report the exact command and outcome** for build and tests, including the number of tests run.
- **X7. Investigate new compiler warnings in touched code.** Resolve warnings where practical. Do not suppress warnings merely to make output quiet; if a warning is intentional, explain why.
- **X8. Consider property-based tests for domain invariants.** Where behaviour is naturally described as a property rather than examples, prefer property-based testing in addition to example-based tests.
- **X9. Scale the check to the risk.** New non-trivial logic — a branch with consequences, a loop, a parser, money or security handling, a new component — leaves at least one small test or an assert-based self-check. Trivial changes need none. "No test" and "a test per line" are both failures of proportion.

---

## Working in an existing codebase

- **W1. Read first.** Match the surrounding style, naming, error and module conventions before writing.
- **W2. Make the smallest complete change** that satisfies the request.
- **W3. Reuse before writing.** Look for an existing helper, type or module that already solves the problem.
- **W4. Update signature files and project files together with the implementation.** In F#, compile order in the project file is significant; a new file must be listed in dependency order.
- **W5. Report conflicts rather than silently rewriting** established patterns.
- **W6. State assumptions and open questions** instead of inventing requirements.

---

## Non-goals and applicability

These rules are defaults, not a claim that one design fits every F# project. Scripts, exploratory notebooks, performance-critical inner loops and code with mandated external APIs may need different treatment.

The rules are intended to encourage correct, maintainable and understandable F# code. They are not intended to require unnecessary abstraction, redundant validation, excessive documentation or mechanical compliance that makes the code worse.

---

## Before writing code

For a new module or a change spanning several files, briefly state when useful:

1. Where the code belongs, and which existing modules it touches.
2. The public surface and any signature-file changes it implies.
3. Effectful dependencies, and which logic remains pure.
4. Error convention: `Result` versus an exception, and where validation happens.
5. Disposal and lifetime of any resource the code acquires.
6. Concurrency and cancellation implications, if any.
7. Verification: the build and test commands to run.

For a small, localised edit, skip the note and proceed.

---

## When reviewing code

Prioritise correctness before style:

1. The expected load the change must hold under — one person running a script, or many users and processes at once — stated explicitly and used to judge everything below.
2. Disposal and lifetime of resources, and partially completed writes.
3. Error paths and swallowed failures.
4. Concurrency, locking and shared mutable state.
5. Validation of untrusted input at boundaries.
6. Exhaustive matches, partial functions and option handling.
7. Signature files and project files kept in step with the code.
8. Modularity, naming and style.

Report actionable findings with `file:line`, what the code does, what goes wrong, a concrete suggested fix and what happens if it is not fixed, plus the relevant rule ID where helpful.

Distinguish confirmed defects from potential risks and assumptions. Do not report style preferences as defects. Avoid speculative findings that the code cannot support.

If no actionable issues are found, say so and note any verification limits.

---

## Priority

Correctness and data safety, then compatibility, simplicity, maintainability, testability and performance.

When rules conflict, favour the earlier priority and explain the trade-off.

The purpose of these rules is to produce F# code that is correct, understandable and appropriate to its project — not to maximise the number of rules followed.
