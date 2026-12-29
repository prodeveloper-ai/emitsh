# Implementation Plan - `emitsh` v1

This document sequences **`emitsh` v1** (`POSIX.1-2017` + `Bash 3.2+` +
orthogonal utility capabilities) into nine vertical, verifiable milestones
(**M0-M8**) for human-supervised implementation (including work delegated to
coding agents). Every milestone traces directly to `REQUIREMENTS.md` and
`ARCHITECTURE.md`, and uses only what it or an earlier milestone delivers.

---

## 1. Execution Rules & Global Definition of Done

Each milestone is a vertical slice that may be delivered across multiple
focused pull requests. Every PR keeps CI green, and every milestone must
satisfy all applicable rules and exit criteria before the next milestone
starts:

1. **One Milestone at a Time:** Complete, verify, and merge all PRs for
   milestone `M(n)` before starting `M(n+1)`. Do not bundle speculative v1.1
   (`Bash 4.4+`) implementation beyond the `TargetId.Bash44` / `trait Bash44`
   type-lattice placeholder (`ARCHITECTURE.md` Section 3.1, Section 9).
2. **Never Weaken Safety to Turn CI Green:** Never loosen a type bound, widen a
   target, drop a `VR-1` negative compile test, suppress a `CR-3`/`PR-6` error,
   or silence a `VR-4` shell failure to make a milestone pass.
3. **Zero Core Dependencies & Scala 3.3 LTS Gate (`NFR-1`):** `emitsh-core`
   must compile on pinned **Scala 3.3.9** (and current Scala 3 in CI) with zero
   third-party runtime dependencies, and `emitsh-test` must depend only on
   `emitsh-core`.
4. **External Visibility Proof (`VR-1`):** Any new `private[emitsh]` boundary,
   macro, or `opaque` token must have an external-package negative compile test
   proving it cannot be bypassed from outside `package emitsh`.
5. **Determinism & Hygiene Gate (`VR-2`, `VR-5`):** Every new AST/renderer
   feature includes byte-for-byte determinism tests (`CR-6`), snapshot tests,
   and `shellcheck` hygiene verification (`VR-5`, remembering `VR-4` shells are
   the sole `POSIX.1-2017` oracle).
6. **Incremental Traceability & Human Review Summary (`VISION.md` - Scope):**
   Every milestone's closing PR updates the traceability checks for the
   requirements closed in that milestone and gets a concise human review
   checklist as a pull request comment, listing: requirements closed, negative compile tests added, shells
   verified locally/in CI, and any open risks or refusal-registry updates.

---

## 2. Toolchain Baseline

### 2.1 Locked Toolchain Baseline (Enforced from M0)

- **Build tool:** `sbt 2.1.3`.
- **Scala versions:**
  - Primary compatibility floor: pinned **Scala 3.3.9** (`NFR-1`), with strict
    compiler flags (`-deprecation`, `-feature`, `-Wunused:all`,
    `-Xfatal-warnings` on main sources).
  - Secondary forward-compatibility CI leg: current Scala 3 **`3.9.0`** so v1 stays verified on "Scala 3.3 LTS or newer" (`NFR-1`).
- **Module layout (non-cyclic):**
  - `emitsh-core` (published): Scala stdlib only, zero third-party runtime
    dependencies.
  - `emitsh-test` (published): depends **only** on `emitsh-core`; exposes
    framework-agnostic assertions (`AssertionError` and structured result
    types) so no test framework leaks onto downstream users' classpaths.
  - `emitsh-core-tests` (unpublished, `publish / skip := true`): depends on
    both `emitsh-core` and `emitsh-test`, using `scalatest` 3.2.20 in `Test` scope. Putting core's suites here avoids the sbt cyclic
    project dependency between `emitsh-core` and `emitsh-test`.
  - `examples/*` (unpublished, `publish / skip := true`): five acceptance
    benchmark subprojects added in M2, M4, M5, M6, and M7.
- **External verification tools & pinned CI images:**
  - `ubuntu:24.04` (`dash 0.5.12-6`), `debian:13` (`dash 0.5.12-12`),
    `alpine:3.24` (`busybox 1.37.0 ash`), `bash:3.2` (`3.2.57`), `bash:5.2` (`5.2.37`), and macOS GitHub
    Actions runner (`bash 3.2.57` and `bash 3.2.57 --posix`).
  - `shellcheck` `0.12.0`, pinned by image digest in `ci/run-matrix.sh`.
  - `scala-cli` `1.18.0`; `shfmt` is pinned in M8.

---

## 3. Phased Vertical Milestones (M0-M8)

### Milestone Overview

| Milestone | Theme | Primary Requirements Closed / Advanced | Key Proving Artifact |
| :--- | :--- | :--- | :--- |
| **M0** | Build Layout, External-`scalac` Harness & CI Matrix | `NFR-1` (build/CI), `VR-1` (harness), `VR-4`/`VR-5` (CI setup) | Green `sbt 2.1.3` build + pinned Scala & shell CI matrix |
| **M1** | Target Lattice, Type System, Validator Macros & `ext` Factories | `PR-1`, `SR-1`, `SR-2` (types), `SR-5`, `SR-6`, `AR-6` | Inline + `externalcaller` negative suite |
| **M2** | Core Tier 0 (`POSIX.1-2017`), 4-Stage Skeleton, `scala-cli` Gate & Bench 1 | `SR-4`, `SR-7`, `FR-1`, `FR-3`, `FR-5`-`FR-7`, `AR-1`, `AR-7`, `VR-7` | `ES007`, `ES008`, `ES010`, `ES014`, `ES019`, `ES020`, `ES022` + **Benchmark 1 (Universal Launcher)** + `scala-cli` smoke test |
| **M3** | Tier 0 Control Flow, Redirections, Heredocs, `read` & Script Stage 3 | `SR-8`, `SR-9`, `FR-2`, `FR-4`, `FR-8`-`FR-14`, `FR-30` | Script-level Stage 3 (`ES002`-`ES004`, `ES013`, `ES017`-`ES018`, loop cases of `ES007` and `ES014`) |
| **M4** | `ShFn`, `Namespace`, Hoisting, POSIX Hygiene, Library Mode & Bench 4 (POSIX) | `FR-16`, `AR-2`, `AR-5`, `CR-1`, `VR-3` | `ES001`/`ES005`/`ES006` + `ShRunner.runFn` + **Benchmark 4 (POSIX half)** |
| **M5** | `FR-15` Traps, `FR-28` `mktempDir`, `AR-8` Cleanup, Guards & Bench 2 | `PR-5`, `FR-15`, `FR-29`, `AR-3`, `CR-4` | `ES009`/`ES012`/`ES015`/`ES016` + **Benchmark 2 (Flag Parser & Config Gen)** |
| **M6** | Tier 1 (`Bash 3.2+`) Backend, Bench 3 & Bench 4 Completion | `PR-2`-`PR-4`, `PR-6`, `SR-3`, `SR-11`, `FR-17`-`FR-22`, `FR-28`, `AR-4`, `AR-8`, `CR-2`-`CR-3`, `CR-5`-`CR-6` | All `ES001`-`ES022` + **Benchmark 3** + **Benchmark 4 (complete)** |
| **M7** | Legacy Interop, Raw Opt-Outs, `DiffRunner`, Adversarial Corpus & Bench 5 | `SR-10`, `IR-1`-`IR-4`, `VR-1`-`VR-2`, `VR-4`-`VR-6` | **Benchmark 5 (Brownfield Interop)** + `VR-6` corpus across `VR-4` |
| **M8** | Docs, `shfmt` Eject Gate, Release Readiness & v1 Audit | `NFR-1`-`NFR-6` | Complete docs, `shfmt` parity gate, compile-budget & human sign-off |

---

### M0: Build Layout, External-`scalac` Harness & CI Matrix

**Goal:** Establish the non-cyclic `sbt 2.1.3` build on
Scala `3.3.9` LTS and current Scala 3, stand up the external-package `scalac`
harness, and verify the pinned CI shell matrix before writing compiler logic.

- **Deliverables:**
  1. Create the non-cyclic `sbt 2.1.3` build (`emitsh-core`, `emitsh-test`,
     unpublished `emitsh-core-tests`, and `examples/*` placeholders) with
     `organization`, `0.1.0-SNAPSHOT` version, `LICENSE`, and a minimal
     `README.md` stub. Verify zero third-party runtime dependencies in
     `emitsh-core` and only `emitsh-core` as a dependency of `emitsh-test`.
  2. Implement the external-package negative compile harness (`package
     externalcaller`) in `emitsh-core-tests` invoking real `scalac` against
     `emitsh-core`'s compiled classpath (`VR-1`).
  3. Implement `ShellMatrix.scala` in `emitsh-test` and configure GitHub
     Actions CI running all pinned legs (`VR-4`, `VR-5`, `NFR-1`):
     - Scala `3.3.9` LTS (primary) and current Scala 3 (`3.9.0`).
     - `ubuntu:24.04` (`dash 0.5.12-6`), `debian:13` (`dash 0.5.12-12`),
       `alpine:3.24` (`busybox 1.37.0 ash`), `bash:3.2` (verify patch tag in
       M0; runnable locally on Linux), `bash:5.2` (`5.2.37`),
       macOS runner (`bash 3.2.57` and `bash 3.2.57 --posix`), and `shellcheck
       0.12.0` (pinned by image digest).
  4. Create initial stubs for `docs/refusals.md` and
     `docs/adr/0001-portability-targets.md`.
- **Exit Criteria:**
  - `sbt "emitshCore/compile" "emitshTest/compile" "emitshCoreTests/test"`
    passes on Scala `3.3.9` and current Scala 3 (`3.9.0`).
  - `sbt "show emitshCore/libraryDependencies"` lists only the Scala stdlib,
    and `sbt "show emitshTest/libraryDependencies"` lists only `emitsh-core`
    and the Scala stdlib.
  - The external-`scalac` harness test proves one smoke positive snippet
    compiles and one smoke negative snippet fails with captured diagnostics.
  - All pinned Linux legs run locally in containers with one command
    (`ci/run-matrix.sh`) and report the expected Scala, shell, and `shellcheck`
    versions. The GitHub Actions workflow runs the same command; until the
    repository has a remote, the local run is the gate, and the macOS leg stays
    listed as open in each milestone's review summary.

---

### M1: Target Lattice, Type System, Capabilities, Validator Macros & `ext` Factories

**Goal:** Lock down the compile-time type contract, `opaque` validator macro
boundaries, and `emitsh.ext.*` surface before building AST lowering and
rendering.

- **Deliverables:**
  1. `emitsh.target`: `ShellTarget`, `Posix2017`, `Bash32`, `Bash44`
     (placeholder), `Capability`, `Mktemp`, `TargetId`, `CapEntry`, `CapSpec`,
     `Caps` (`none`, `mktemp`), `Target` (`Posix2017`, `Bash32`, `withCaps`,
     `script`), and the failing bare `inline def script(...)` stub (`PR-1`).
  2. `emitsh.types`: Open `Str`, sealed `Num`/`Path`/`Silent`, `Expr[+A]`,
     `Capture[+A]` (not an `Expr`; owner of `infix orElse`), `WithFallback[+A]`,
     `ParamRef[+A]`, `PositionalParam[+A]`, invariant `Var[A]`/`EnvVar[A]`/
     `ArrayVar[A]` (private constructors), `Spread[+A]` (`allArgs`), `Arg`/
     `WordArg`/`NumArg`, `RedirectSpec`, `SingleCmd`/`SilencedCmd`/`MergedCmd`/
     `Pipeline`/`AndOr`, and `Silent` `&&`/`||` extensions (`SR-1`, `SR-2`,
     `SR-4`, `SR-6`-`SR-8`, `SR-11`, `FR-8` type surface).
  3. `emitsh.dsl`: Covariant `Builder[+T, +C]` with `@implicitNotFound`,
     enforcing `(using b: Builder[T, C])` before `(body: Builder[T, C] ?=>
     Unit)` on block combinators (`ARCHITECTURE.md` Section 3.2).
  4. `emitsh.macros`: All leaf validator macros returning `opaque` validated
     tokens (`IdentMacro.checkVarName`, `checkFnName`, `checkNamespace`,
     `checkCapId`; `LiteralMacro.checkExitCode`, `checkHereDoc`, `checkAnsiC`;
     `TypeMacro.checkCustomStr` - `ARCHITECTURE.md` Section 6).
  5. `emitsh.ext`: `typedCmd`, `silentCmd`, `typedLit`, `declareCapability`
     (`AR-6`, `FR-29` declaration surface).
  6. Named top-level `export` facade in `package emitsh` (`NFR-3`).
- **Exit Criteria:**
  - `sbt "emitshCoreTests/test"` passes inline `typeCheckErrors` negative
    tests (asserting failure and diagnostic substrings) covering: `PR-1` (bare
    `script: ()`), `Builder` target/capability subtyping (`summon[Builder[Bash32,
    Capability]]` and `summon[Builder[Posix2017, Mktemp]]` fail inside
    `Target.Posix2017.script`), `SR-1`, `SR-2`, `SR-4`, `SR-5`, `SR-6`, `SR-7`,
    `SR-8`, `SR-9` (literal exit codes and literal heredoc delimiters), `SR-11`
    (`Spread` rejected in single-word slots), `AR-6` (`typedLit` rejecting
    `Str`/`Num`/`Path`/`Silent`/abstract/union/intersection types), and
    `declareCapability` rejecting `Capability`/`Mktemp`.
  - External-package `scalac` tests (`package externalcaller`) confirm
    `private[emitsh]` constructors (`Var`, `EnvVar`, `ArrayVar`, `Builder`,
    `Target`, `CapSpec`) and `opaque` macro tokens cannot be bypassed from
    outside `package emitsh` (`SR-3` constructor boundary), while a positive
    snippet using only `import emitsh.*` (without `import emitsh.given`)
    compiles cleanly using M1 APIs.

---

### M2: Core Tier 0 (`POSIX.1-2017`), 4-Stage Pipeline Skeleton, `scala-cli` Gate & Benchmark 1

**Goal:** Deliver an end-to-end compiling, executing, deterministic,
ShellCheck-clean `POSIX.1-2017` vertical slice proving Benchmark 1 and early
single-file `scala-cli` ergonomics.

- **Deliverables:**
  1. Core `emitsh.ast` nodes (designed anew): `ScopeId`, `WordPart` (`Lit`,
     `VarRef`, `SpecialParam`, `Capture`, `Arith`), `Word`, `ArithExpr`
     (`FR-3`), `ArgItem` (`Single`, `AllPositional`), `Pipeline` (`Cmd`,
     `Pipe`), `AndOr`, `Stmt` (`Run`, `Assign`, `Reassign`, `Exit`),
     `CompilationUnit`, and `Script`.
  2. Core DSL & builtins (`FR-1`, `FR-2` core, `FR-3`, `FR-5`-`FR-7`, `AR-1`,
     `AR-7`, `SR-10`): literals, `str"..."`, `/` path join, `$0`/`$1..$N`/`$#`/
     `defineLastStatus`/`saveLastStatus`/`$$`/`allArgs`, arithmetic ops, `parseNum`, `unsafeNonZero`, `define`, `:=`, `envVar`, `capture`,
     `orElse`, `run`, `cmd`, `withEnv`, `cd` (`CDPATH= cd --`), `pwd`
     (`pwd -P`), `dirname` (`--`), `basename` (`--`), `printf`/`echo`
     (lowering to `printf`), `trueCmd`, `falseCmd`, `commandCheck`, `exit`.
  3. 4-stage compiler skeleton (`Nel`, `ErrorCode` `ES001`-`ES022`,
     `AuditRule`, `ScriptError`, `CompileConfig`, `ProtectiveOptions`,
     `EmitSh.compile`) wiring a non-short-circuiting `ListBuffer[ScriptError]`
     across Stages 1-3 into Stage 4.
  4. Stage 4 core POSIX renderer (`CR-5` standalone defaults, `CR-6`):
     minimal quoting, operator precedence, shebang, `PR-2` header (`# emitsh: target=posix-2017`),
     configurable `set -eu`, command-position `=` and reserved-word quoting,
     `${10}`/`${1}` digit lookahead, lone-RHS quote omission, `${1+"$@"}`,
     arithmetic parenthesization, and `&&`/`||` `{ ...; }` grouping.
  5. Initial `emitsh-test`: `HostAssert` (`assertCompiles`, `assertFailsWith`,
     `assertSnapshot`, `assertDeterministic` - `VR-7`) and `ShRunner.runScript`
     with `PATH` stubbing.
  6. `examples/benchmark-launcher/` (**Benchmark 1: Universal Launcher**).
  7. Early CI `scala-cli` single-file smoke test (`sbt publishLocal` + running
     a standalone `.scala` file with `import emitsh.*` compiling and executing
     a POSIX script, `NFR-3`).
- **Exit Criteria:**
  - `sbt "emitshCoreTests/test"` passes unit, snapshot, and determinism tests
    for all M2 nodes, plus `externalcaller` negative tests proving `SR-3`
    forward references on `define` fail under real `scalac` and a positive
    `import emitsh.*` script using `define`/`cmd`/`run` compiles.
  - Benchmark 1 passes `HostAssert.assertDeterministic`, `shellcheck -s sh`,
    and execution (including spaces in `$0`, poisoned `CDPATH`, relative paths,
    zero-arg `"$@"` under `set -u`, and stubbed binary invocation) across
    `ubuntu:24.04` (`dash 0.5.12-6`), `debian:13` (`dash 0.5.12-12`),
    `alpine:3.24` (`busybox 1.37.0 ash`), and macOS (`bash 3.2.57 --posix`).
  - CI `scala-cli` single-file smoke test passes.

---

### M3: Tier 0 Control Flow, Redirections, Heredocs, `read` & Script-Level Stage 3

**Goal:** Reach full `POSIX.1-2017` statement/expression coverage (prior to
functions and traps/`mktemp`) and implement all script-level Stage 3 static
verification checks.

- **Deliverables:**
  1. Remaining Tier 0 expressions and statements:
     - `FR-4`: All `ParamOp` forms (`orDefault`, `orDefaultUnset`, `alt`,
       `orFail`, `assignDefault`, `strip*`, `length`).
     - `FR-8`: Full redirections (`>`, `>>`, `<`, `2>&1`, `>&-`, `<&`, custom
       FDs `0..9`, compound-command redirects, `execRedirects`) preserving
       left-to-right POSIX FD evaluation order and `SingleCmd`/`SilencedCmd`/
       `MergedCmd` stdout typing.
     - `FR-9`: Literal (`<<'EOF'`) and expanded (`<<EOF`, no `\"` escaping)
       heredocs with column-0 flushing on simple commands, compound closing
       keywords (`fi`/`done`/`esac`/`}`/`)`), and inside `$(...)`.
     - `FR-10`-`FR-14`, `FR-16`: `when`/`elif`/`otherwise` (with `&&`/`||`/`!`
       grouping and no `! !`), `loopWhile`, `loopUntil`, `forEach`,
       `breakLoop`, `continueLoop`, `matchOn`/`caseOf` (`glob`/`lit`, no raw
       tuples), `shift`, `setArgs`, `subshell`, `group`, `background`
       (returning typed `Var[Num]` PID, `FR-2`), `waitFor`, split `exportVar`
       (on `EnvVar` and script-level `Var`), `unsetEnv` (restricted to
       `EnvVar`), `returnCode`, empty-block `:` guard.
     - `FR-30`: `readLine`, `readLineRaw`, `defineRead`, `defineReadRaw`,
       `whileRead`, `whileReadRaw`.
  2. Script-level Stage 3 static verifier with multi-error accumulation
     (`CR-2`) and post-Stage-3 pure-`Assign` DCE (`CR-5`):
     - `ES002` (`HeredocCollision`),
     - `ES003` (`UnreachableStmt` after unconditional `Exit`/`Return`),
     - `ES004` (`InvalidControlFlow`: `Return` outside any `FnDef`;
       `Break`/`Continue` outside loops or bad `levels`; `Subshell` reset),
     - `ES007` (`CrossScopeVarLeak` across scripts/blocks, pre-DCE),
     - `ES008` (`InvalidExitCode`: non-literal `Exit`/`Return` outside `0..255`),
     - `ES010` (`TargetBoundaryViolation`: `ProtectiveOptions(pipefail =
       Some(true))` on `POSIX.1-2017`),
     - `ES013` (`UnusedPureVar`, pre-DCE, configurable via
       `failOnUnusedPureVars`),
     - `ES014` (`DuplicateLocalVar` within a script),
     - `ES017` (`ReadInPipeline`),
     - `ES018` (`InvalidRedirectFd`, `Fd.Custom` outside `0..9`).
- **Exit Criteria:**
  - `sbt "emitshCoreTests/test"` passes unit, snapshot, determinism, and
    multi-error accumulation tests covering all M3 AST nodes and all 10
    script-level error codes (`ES002`, `ES003`, `ES004`, `ES007`, `ES008`,
    `ES010` pipefail, `ES013`, `ES014`, `ES017`, `ES018`) with remediation hints.
  - Execution tests verify `FR-4`, `FR-8` (`>file 2>&1` vs. `2>&1 >file`),
    `FR-9` (indented and nested `$(...)` heredocs), `FR-10`-`FR-14`, `FR-16`,
    and `FR-30` across all `POSIX.1-2017` CI shells (`dash 0.5.12-6`,
    `dash 0.5.12-12`, `busybox 1.37.0 ash`, `bash 3.2.57 --posix`) and
    `shellcheck -s sh`.

---

### M4: `ShFn`, `Namespace`, Link/Hoist, POSIX Hygiene, Library Mode & Benchmark 4 (POSIX Half)

**Goal:** Deliver reusable target-tagged shell functions, collision-free
namespacing, Stage 1 hoisting, Stage 2 POSIX variable hygiene, Sourceable
Library Mode, isolated function testing, and the POSIX half of Benchmark 4.

- **Deliverables:**
  1. `ShFn[-ReqT, -ReqC, Args, +Out]`, lazy `FnDef` (`FnId`), `Target.shFn0..3`,
     `shFnVarargs` (hygienic fixed-param binding + `shift N`), `Target.library`,
     `Library[T, C]`, `Script.withExtraFns`, and contextual `Namespace` with
     `object Namespace` companion default `Namespace.none` (`AR-2`, `AR-5`,
     `IR-1` emission).
  2. Stage 1 Link & Hoist (`AR-3`, `CR-1`, `CR-3.1`): transitive discovery from
     `main` / `exports` / `extraFns` (when `deadCodeElimination = Some(false)`),
     cycle-safe structural deduplication under owned-`ScopeId` bijection,
     non-short-circuiting `ES001` (`DuplicateFnName`), deterministic topo-sort
     and cycle ordering.
  3. Stage 2 POSIX Hygiene (`AR-4`) and Library Mode rendering (`CR-5`):
     deterministic `_${fnName}_${v}` prefixing for `POSIX.1-2017` `FnDef`s;
     Library Mode omits shebang, top-level `set`, and guards, defaulting DCE to
     OFF for exports.
  4. Stage 3 function-level verification:
     - `ES001` (`DuplicateFnName`),
     - `ES003` (`UnreachableStmt` after `Return` in `FnDef`),
     - `ES004` (`Return` valid in `FnDef`, `Break`/`Continue` across `FnDef`
       rejected),
     - `ES005` (`RecursivePosixLocals`, direct + mutual SCCs),
     - `ES006` (`HygieneCollision`, including `ExportVar` on POSIX function
       locals and top-level `_fn_v` / `_emitsh_*` collisions),
     - `ES007` (cross-`ShFn` `Var` leak),
     - `ES010` (out-of-tier hoisted `FnDef` defense-in-depth),
     - `ES013` / `ES014` inside `ShFn` bodies.
  5. `ShRunner.runFn` in `emitsh-test` (`VR-3`): compiles a `ShFn` + hoisted
     helpers through all four stages, executes with `PATH` stubs, and warns
     when stubbing BusyBox applet names under `busybox ash`.
  6. `examples/demo-libs/` (**Benchmark 4, POSIX half**): two independent
     namespaced `POSIX.1-2017` libraries defining custom `Str` subtypes and
     overlapping local names (`tmp`, `dir`) composed into a `POSIX.1-2017`
     script.
- **Exit Criteria:**
  - `sbt "emitshCoreTests/test"` passes unit, error-accumulation, Library vs.
    Standalone snapshot, and `ShRunner.runFn` tests for `ES001`, `ES005`,
    `ES006`, function cases of `ES003`/`ES004`/`ES007`/`ES010`/`ES013`/`ES014`,
    and `VR-1` capability-contravariance tests (`ShFn[Posix2017, Mktemp, ...]`
    rejected in `Target.Posix2017` script/library).
  - Benchmark 4 (POSIX half) compiles deterministically, passes `shellcheck -s
    sh`, and executes cleanly across all `POSIX.1-2017` CI shells, with
    library functions also verified individually via `ShRunner.runFn`.

---

### M5: `FR-15` Traps, `FR-28` `mktempDir`, `AR-8` Cleanup, Pre-Flight Guards & Benchmark 2

**Goal:** Deliver composable POSIX traps and portable `mktempDir` cleanup,
optional startup guards, remaining POSIX Stage 3 checks, real signal tests, and
Benchmark 2.

- **Deliverables:**
  1. `FR-15` raw traps: `onTrap(Signal.*)` and `resetTrap(Signal.*)` for
     `EXIT`, `INT`, `TERM`, `HUP`, `QUIT`.
  2. `FR-28` `mktempDir(prefix)` gated by `(using Builder[Posix2017, Mktemp])`,
     emitting `mktemp -d "${TMPDIR:-/tmp}/${prefix}.XXXXXX"` and recording
     `RegisterTempCleanup`.
  3. Stage 2 POSIX `AR-8` trap composition: pre-initialized post-hygiene temp
     vars, idempotent `_emitsh_cleanup` in reverse order ending with `:`, and
     `_emitsh_on_signal` for `INT`/`TERM` returning `130`/`143`.
  4. Optional pre-flight startup guards (`CR-5`, `FR-29`): `emitCommandGuard`
     (static single-literal external commands only) and `emitCapabilityGuard`
     (Stage 1 discovery of `CapEntry.startupCheck` trees, exiting `127` on
     failure).
  5. Remaining POSIX Stage 3 checks:
     - `ES004` (`Trap` boundary reset for enclosing loop/function depth),
     - `ES009` (`TrapConflict`: duplicate raw traps, raw traps/resets colliding
       with `RegisterTempCleanup`, and traps/`RegisterTempCleanup` in Library
       Mode),
     - `ES010` (undeclared capability and `CapEntry.startupCheck` boundary
       checks),
     - `ES012` (`TempDirWithoutCleanup` audit on raw `cmd("mktemp", ...)`
       without `EXIT` trap or `RegisterTempCleanup`, suppressible via
       `AuditRule.TempDirWithoutCleanup`, `CR-4`),
     - `ES015` (`RepeatedPosixTempDir`: POSIX `mktempDir` in loops or `ShFn`
       called more than once, non-suppressible, `PR-6`),
     - `ES016` (`SubshellTempDir`: `mktempDir` inside `Capture`, `Subshell`,
       `Background`, `Pipe` directly or transitively via `CallFn`).
  6. Non-interactive process-group signal test helper in `emitsh-test` for
     reliable `INT`/`TERM` verification in headless CI.
  7. `examples/benchmark-flags-config/` (**Benchmark 2: CLI Flag-Parser &
     Config-Generator**).
- **Exit Criteria:**
  - `sbt "emitshCoreTests/test"` passes unit, accumulation, and `VR-1` tests
    for `PR-5` (`mktempDir` and custom `declareCapability` rejected without
    `withCaps`), `ES009`, `ES012` (fail-by-default and suppressed), `ES015`,
    `ES016`, `Trap` depth reset (`ES004`), `emitCommandGuard`, and
    `emitCapabilityGuard`.
  - Benchmark 2 compiles deterministically, passes `shellcheck -s sh`, and
    executes cleanly across all `POSIX.1-2017` CI shells (`dash 0.5.12-6`,
    `dash 0.5.12-12`, `busybox 1.37.0 ash`, `bash 3.2.57 --posix`), verifying
    custom `$TMPDIR` cleanup and real `INT`/`TERM` signals exiting `130`/`143`
    with reverse cleanup and zero post-signal resumption.

---

### M6: Tier 1 (`Bash 3.2+`) Backend, Benchmark 3 & Benchmark 4 Completion

**Goal:** Deliver the complete `Bash 3.2+` dialect verified against `bash:3.2`,
macOS `bash 3.2.57`, and `bash:5.2`, closing all 22 error codes, `PR-2`-`PR-4`,
Benchmark 3, and the Bash half of Benchmark 4.

- **Deliverables:**
  1. `emitsh.bash32.*` API (`FR-17`-`FR-22`), every constructor gated by
     `(using Builder[Bash32, Capability])`:
     - `pipefail` default in `ProtectiveOptions` for `Bash32`.
     - `defineArray`, `ArrayVar` (`apply`, `length`, `all` rendering
       `${arr[@]+"${arr[@]}"}`, `append`, `update`).
     - `[[ ... ]]` (`matchesGlob`, `matchesRegex` accepting `ParamRef[Str]`
       unquoted, plus unified `[[ ... ]]` rendering with `( ... )` grouping for
       pure Bash-test `Cond` subtrees).
     - `ansiC` (`$'...'` rendered outside `"..."` and decoded inside `<<EOF`),
       `hereString` (`<<<`), `procSubIn`/`procSubOut` (`< <(...)`, `> >(...)`).
     - `readNul`, `defineReadNul`, `whileReadNul`, `bashSource0`.
  2. Stage 2, 3 & 4 `Bash 3.2+` support:
     - Split `local` emission (`local v` / `local -a arr` on its own line for
       `Assign`, `ArrayDecl`, `ForIn`, `Background` inside `Bash32` `ShFn`s,
       verified by Stage 3 `ES011` `SplitLocalViolation`), while imported
       `POSIX.1-2017` `ShFn`s preserve prefixed hygiene (`AR-4`).
     - `_emitsh_tmpdirs=()` array-based `AR-8` cleanup guarded by
       `${#_emitsh_tmpdirs[@]}` (supporting `mktempDir` in loops and
       multi-call functions on `Bash 3.2+`).
     - Complete Stage 3 Bash checks: `ES010` (every `Bash32`-only AST node
       rejected in `POSIX.1-2017`), `ES007` and `ES014` for `ArrayVar`, and
       `ES016` (`SubshellTempDir`) extended to `ProcSubIn`/`ProcSubOut`.
  3. Complete `VR-1` negative compile tests for `PR-3` and `PR-4`:
     - Every `emitsh.bash32.*` construct fails inside `Target.Posix2017`.
     - Calling or exporting a `Bash32` `ShFn` fails inside `Target.Posix2017`.
     - Bash 4.0+ constructs (`Bash44` placeholder / no `declare -A`, `mapfile`,
       `${v,,}`, `local -`, `declare -n`, `globstar`) are unavailable under
       `Target.Bash32`.
  4. `examples/benchmark-bash32/` (**Benchmark 3: Standalone Automation**).
  5. Complete `examples/demo-libs/` (**Benchmark 4**): compose the two M4
     `POSIX.1-2017` libraries into a `Bash 3.2+` script alongside a `VR-1`
     negative test blocking a `Bash32` library in `POSIX.1-2017`.
  6. Extend CI `scala-cli` smoke test to cover a single-file `Bash 3.2+`
     script (`import emitsh.*`, `import emitsh.bash32.*`).
- **Exit Criteria:**
  - `sbt "emitshCoreTests/test"` passes dedicated unit, error-accumulation,
    and hint tests for all 22 `ErrorCode`s (`ES001`-`ES022`) and full `VR-1`
    negative suites for `PR-1`, `PR-3`, `PR-4`, `PR-5`, `SR-1`-`SR-11`, and
    `AR-6`.
  - Benchmark 3 and Benchmark 4 (both POSIX and Bash 3.2+ scripts) compile
    deterministically, pass `shellcheck -s bash` / `shellcheck -s sh` (zero
    SC2155 or quoting warnings), and execute cleanly on `bash:3.2`, macOS
    `bash 3.2.57`, and `bash:5.2` (including empty arrays under `set -u`,
    NUL-delimited streams containing spaces/newlines/globs, and loop
    `mktempDir` cleanup).
  - CI `scala-cli` smoke tests pass for both POSIX and Bash 3.2+ scripts.

---

### M7: Legacy Interop, Raw Opt-Outs, `DiffRunner`, Adversarial Corpus & Benchmark 5

**Goal:** Deliver brownfield interoperability (`source`, `externShFn`,
`unsafeRawSh`/`unsafeRawExpr`), the differential migration harness, the shared
adversarial input corpus across all pinned shells, and Benchmark 5.

- **Deliverables:**
  1. Legacy interop & explicit opt-outs (`IR-2`, `IR-3`):
     - `source(path)` emitting `. "$path"`.
     - Distinct `ExternShFn[-ReqT, -ReqC, Args, +Out]` (`externShFn0..3`,
       `externShFnVarargs`, un-namespaced, non-exportable in `Target.library`,
       excluded from `emitCommandGuard`).
     - `unsafeRawSh` / `unsafeRawExpr` emitting `# emitsh:raw` on the
       immediately preceding comment line by default (configurable in
       `CompileConfig`), exempt from Stage 3 `ES010` target-boundary checks.
  2. Complete `emitsh-test` (`IR-4`, `VR-6`):
     - `DiffRunner`: parallel isolated temp directories, identical args/env/
       stdin/stubs, and structured `DiffReport` supporting *Strict Equivalence*
       and *Harden-on-Migrate* policies.
     - `Adversarial` shared `VR-6` fixture corpus covering spaces, single/double
       quotes, literal `$()`/backticks, `*` globs, leading dashes (`-rf`),
       poisoned `CDPATH`, zero-arg `"$@"` and empty arrays under `set -u`,
       custom/restricted `$TMPDIR`, and NUL-delimited streams on Bash tiers.
  3. `examples/benchmark-interop/` (**Benchmark 5: Brownfield Interop &
     Differential Migration**): Library Mode `.sh` sourced by a plain legacy
     `.sh` script, inbound `source` + `externShFn` call, and `DiffRunner`
     migration verification.
- **Exit Criteria:**
  - `sbt "emitshCoreTests/test"` passes unit, snapshot, determinism, and
    `VR-1` negative compile tests for `IR-2`/`IR-3` (proving `ExternShFn`
    cannot be passed to `Target.library` and respects `ReqT`/`ReqC`
    contravariance).
  - Benchmark 5 passes determinism, `shellcheck`, and full execution across all
    pinned `VR-4` CI shells, proving outbound sourcing from plain legacy
    `/bin/sh` and both `DiffRunner` policies.
  - The shared `Adversarial` (`VR-6`) suite passes across all pinned `VR-4` CI
    shells (`dash 0.5.12-6`, `dash 0.5.12-12`, `busybox 1.37.0 ash`,
    `bash:3.2`, `bash 3.2.57` + `--posix`, `bash:5.2`).

---

### M8: Public Documentation, `shfmt` Eject Gate, Release Readiness & v1 Audit

**Goal:** Close `NFR-1`-`NFR-6`, verify clean ejection with `shfmt`, confirm
compile-time budgets and release packaging, and complete human sign-off for v1.

- **Deliverables:**
  1. `docs/refusals.md` (`NFR-5`): Complete registry of every deliberate
     refusal/deferral (`POSIX.1-2024`, `getopts`, POSIX+`local`/`pipefail`,
     `Bash 4.3`, brace expansion, POSIX loop/multi-call `mktempDir`, subshell
     `mktempDir`, `readLine` in pipeline, Library traps/temp cleanup, POSIX
     local `export`) and every unchecked static boundary (`AR-2`/`AR-6`/`IR-2`
     stdout types, raw `cmd(...)`, dynamic `Expr[Path]` in `emitCommandGuard`,
     `source`, `unsafeRawSh`/`unsafeRawExpr`, `set -e` conditional/subshell
     quirks, BusyBox applet shadowing).
  2. `docs/onboarding.md` (`NFR-3`): Single-file `scala-cli` quickstarts for
     `POSIX.1-2017` and `Bash 3.2+`, plus the concrete target-selection guide.
  3. `CONTRIBUTING.md` (`NFR-5`): Scope boundaries, progressive
     architecture tutorial for humans and coding agents, and human-accountable
     PR review checklist.
  4. `docs/adr/0001-portability-targets.md`: Concise decision record capturing
     the empirical portability basis for the target lattice and pinned CI
     shells.
  5. Finalize `README.md`, `LICENSE`, `organization`, and release versioning
     in `build.sbt` (confirming `emitsh-core-tests` and `examples/*` have
     `publish / skip := true`).
  6. Automated `shfmt` post-processing parity gate in CI (`NFR-6`, with a
     pinned `shfmt`): format all five rendered benchmark scripts with
     `shfmt` and re-execute them across the `VR-4` shell matrix confirming
     identical runtime behavior.
  7. CI compile-time budget measurement (`NFR-4`): record clean compile times
     for `emitsh-core` and all five benchmarks on Scala `3.3.9` and current
     Scala 3.
  8. Final requirement traceability audit verifying every item in Section 4.
- **Exit Criteria:**
  - **Automated gates:** Full CI matrix is green with zero skipped gates:
    Scala `3.3.9` LTS + current Scala 3 (`3.9.0`), zero core runtime deps,
    framework-agnostic `emitsh-test`, all `VR-4` shells, `shellcheck 0.12.0`,
    `scala-cli` POSIX + Bash 3.2+ smoke tests, `shfmt` parity test across all
    five benchmarks, and external-`scalac` negative suite.
  - **Named human check - IDE & Onboarding (`NFR-1`, `NFR-3`):** Maintainer
    opens a benchmark script in Metals or IntelliJ on Scala 3.3.9 confirming
    standard diagnostics/completion without bespoke plugins, and reviews
    `docs/onboarding.md` target guidance for clarity.
  - **Named human check - Compile Budget & Diagnostics (`NFR-4`):** Maintainer
    reviews CI compile timings across all five benchmarks and sample compiler
    diagnostics to confirm no pathological type-inference slowdowns.
  - **Named human check - Candor & Scope Audit (`NFR-5`):** Maintainer reviews
    `docs/refusals.md`, `CONTRIBUTING.md`, and
    `docs/adr/0001-portability-targets.md` against `VISION.md` and
    `REQUIREMENTS.md` confirming every refusal and unchecked guarantee is
    stated plainly.
  - **Named human check - Clean Eject & Zero Target Runtime (`NFR-2`,
    `NFR-6`):** Maintainer inspects all five emitted benchmark scripts and
    library outputs as ordinary shell, confirming zero target runtime
    dependencies, zero tool lock-in comments/checksums, and hand-maintainable
    output before and after `shfmt`.

---

## 4. v1 Requirement Closure Table

Every v1 requirement closes in the milestone listed below. Requirements marked
**(Automated + Human)** cannot be proved solely by automated tests and require
the named M8 human check alongside their automated CI gates. (`FR-23`-`FR-27`
are `Bash 4.4+` Tier 2 requirements deferred to v1.1 per `REQUIREMENTS.md`
Section 1.2.)

| Requirement(s) | Closing Milestone | Closure Verification Method |
| :--- | :--- | :--- |
| **`PR-1`** | **M1** (end-to-end M2) | Automated (`VR-1` bare `script:` negative test + `Target.Posix2017.script` build). |
| **`PR-2`** | **M6** (POSIX M2, caps M5) | Automated (header snapshot tests for `posix-2017`, `caps=...`, and `bash-3.2+`). |
| **`PR-3`, `PR-4`, `PR-6`** | **M6** (POSIX M1/M4/M5) | Automated (`VR-1` negative compile tests, Stage 3 `ES010`/`ES015`, Benchmark 3 & 4). |
| **`PR-5`** | **M5** (types M1) | Automated (`VR-1` `mktempDir`/custom-cap rejection without `withCaps` + Stage 3 `ES010`). |
| **`SR-1`, `SR-2`, `SR-5`, `SR-6`, `AR-6`** | **M1** (`ES014` M3/M4/M6) | Automated (inline `typeCheckErrors` + `externalcaller` `scalac` tests). |
| **`SR-3`** | **M6** (ctors M1, forward-ref M2, `Var` M3-M4) | Automated (`externalcaller` `scalac` tests + Stage 3 `ES007` for `Var` and `ArrayVar`). |
| **`SR-4`, `SR-7`** | **M2** (types M1) | Automated (`VR-1` negative tests + M2 execution/snapshot tests). |
| **`SR-8`, `SR-9`** | **M3** (macros M1) | Automated (`VR-1` type/macro rejections + Stage 3 `ES002`/`ES008` tests). |
| **`SR-10`** | **M7** (core M2-M3) | Automated (quoting snapshots + `VR-6` `Adversarial` corpus on `VR-4` shells). |
| **`SR-11`** | **M6** (POSIX M1-M2) | Automated (`VR-1` spread rejection + `${1+"$@"}` & `${arr[@]+"${arr[@]}"}` shell tests). |
| **`FR-1`, `FR-3`, `FR-5`-`FR-7`, `AR-1`, `AR-7`** | **M2** (core cleanup M0) | Automated (unit/snapshot tests + Benchmark 1 on `VR-4` shells + `shellcheck`). |
| **`FR-2`, `FR-4`, `FR-8`-`FR-14`, `FR-30`** | **M3** (core `FR-2` M2) | Automated (unit/snapshot/Stage 3 tests + execution on all `POSIX.1-2017` `VR-4` shells). |
| **`FR-15`, `FR-29`, `AR-3`, `CR-4`** | **M5** (hoisting M4, `UnusedPureVar` M3) | Automated (Stage 1/3 tests `ES009`/`ES012`, signal tests, Benchmark 2). |
| **`FR-16`, `AR-2`, `AR-5`, `CR-1`, `VR-3`** | **M4** (script `FR-16` M3) | Automated (4-stage tests, `ES001`/`ES005`/`ES006`, `ShRunner.runFn`, Benchmark 4 POSIX). |
| **`FR-17`-`FR-22`, `FR-28`, `AR-4`, `AR-8`, `CR-2`, `CR-3`, `CR-5`, `CR-6`** | **M6** (POSIX M2-M5) | Automated (all `ES001`-`ES022` tests, determinism/snapshot suites, Benchmark 3 & 4 on `VR-4`). |
| **`FR-23`-`FR-27`** | **v1.1 (Deferred)** | Out of v1 scope (`Bash44` placeholder in M1; tracked in `docs/refusals.md` / `ARCHITECTURE.md` Section 9). |
| **`IR-1`-`IR-4`** | **M7** (`IR-1` emit M4) | Automated (Library sourcing from legacy `.sh`, `externShFn`, `unsafeRawSh`, `DiffRunner`, Benchmark 5). |
| **`VR-1`, `VR-2`, `VR-4`, `VR-5`, `VR-6`** | **M7** (setup M0, re-verified M8) | Automated (full negative suite, unit/determinism tests, `VR-4` CI matrix, `shellcheck`, `Adversarial` corpus). |
| **`VR-7`** | **M2** | Automated (`HostAssert` unit tests in `emitsh-core-tests`). |
| **`NFR-1`** | **M8** (CI active M0) | **Automated + Human:** CI Scala `3.3.9` + `3.9.0` & zero-dep check + M8 Maintainer IDE Check (Metals/IntelliJ). |
| **`NFR-2`** | **M8** (shells M2-M7) | **Automated + Human:** Clean-container `VR-4` execution with no JVM/runtime + M8 Maintainer Clean-Eject Inspection. |
| **`NFR-3`** | **M8** (smoke test M2/M6) | **Automated + Human:** CI `scala-cli` POSIX & Bash 3.2+ smoke tests + M8 Maintainer Onboarding Review. |
| **`NFR-4`** | **M8** | **Automated + Human:** CI clean compile timings for `emitsh-core` and all 5 benchmarks + M8 Maintainer Compile-Budget & Diagnostics Check. |
| **`NFR-5`** | **M8** | **Human (with doc-presence checks):** M8 Maintainer Candor & Scope Audit of `docs/refusals.md`, `CONTRIBUTING.md`, and `docs/adr/0001-portability-targets.md`. |
| **`NFR-6`** | **M8** | **Automated + Human:** CI `shfmt` post-processing parity test across all 5 benchmarks on `VR-4` shells + M8 Maintainer Clean-Eject Readability Check. |

---

## 5. High-Risk Implementation Hotspots (Watch List)

| Milestone | Risk Hotspot | Prevention Rule |
| :--- | :--- | :--- |
| **M0** | Circular sbt dependency if `emitsh-core` tests depend on `emitsh-test` | Keep core's test suites in an unpublished `emitsh-core-tests` subproject depending on both `emitsh-core` and `emitsh-test`; keep `emitsh-test` free of third-party test-framework dependencies. |
| **M1** | `inline` validator macros calling `private[emitsh]` constructors fail under Scala 3.3 LTS (no `@publicInBinary`) | Always return `opaque` validated tokens from macros and accept them in public DSL methods; verify immediately via `package externalcaller` tests. |
| **M1** | Scala 3.3 LTS loses `T`/`C` inference on nested block combinators | Always place `(using b: Builder[T, C])` *before* `(body: Builder[T, C] ?=> Unit)`. |
| **M3** | POSIX left-to-right redirection evaluation order (`>file 2>&1` vs. `2>&1 >file`) silently drifts if AST or renderer reorders redirects | Preserve exact redirection list order through AST and Stage 4, and verify both `SilencedCmd` and `MergedCmd` transitions with runtime stderr/stdout separation tests (`FR-8`). |
| **M3** | Heredoc flushing inside `$(...)` or compound commands breaks POSIX parsers | Flush immediately after the closing keyword (`fi`/`done`/`esac`/`}`/`)`) and place `)` on the line *after* the closing delimiter inside `$(...)`; test on `dash 0.5.12-6`. |
| **M4** | Lazy `FnDef` cycles causing infinite loops in equality or traversal | Deduplicate by `FnId` first; track visited pairs during cycle-safe structural equality and Stage 1-3 graph walks. |
| **M4** | `ShRunner` `PATH` stubs silently bypassed by BusyBox applets (`dirname`, `mktemp`) | Test applet-stubbing suites on non-BusyBox shells and stub non-applet binaries (e.g., `git`, `mytool`) in cross-shell BusyBox suites. |
| **M5** | Headless CI runners lack a controlling TTY, causing naive `SIGINT`/`SIGTERM` tests to miss traps or hang | Drive signal tests via a dedicated process-group / helper harness (e.g., `setsid` or a small Python/PTY helper) that delivers `INT`/`TERM` to the script's process group and asserts exit codes `130`/`143`, single-run reverse cleanup, and zero post-signal execution. |
| **M6** | Empty-array guard `[ -n "${arr[@]+x}" ]` silently evaluates true on Bash | Always guard `_emitsh_cleanup` with `${#_emitsh_tmpdirs[@]}` and expand arrays with `${arr[@]+"${arr[@]}"}`; test under `set -u` on `bash:3.2` and macOS `bash 3.2.57`. |
