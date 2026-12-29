# Requirements Specification - `emitsh`

This document defines the portability, safety, language, composition,
compilation, interoperability, and verification requirements for **`emitsh`**,
aligned with `VISION.md`. Requirement IDs (`PR-*`, `SR-*`, `FR-*`, `AR-*`,
`CR-*`, `IR-*`, `VR-*`, `NFR-*`) provide traceability across `ARCHITECTURE.md`,
`PLAN.md`, and automated tests.

---

## 1. Scope, Target Lattice & Release Boundaries

### 1.1 Portability Target Lattice

`emitsh` defines a strict, one-way target lattice. **There is no silent
default target**; every script and library declares its target explicitly.

| Tier | Target ID | Header Token | Shebang (Standalone) | Portability Promise | Typical Role |
| :--- | :--- | :--- | :--- | :--- | :--- |
| **Tier 0** | `POSIX.1-2017` | `posix-2017` | `#!/bin/sh` | Strict POSIX.1-2017 `/bin/sh` (`dash`, BusyBox `ash`, BSD `sh`, macOS `sh`, `bash --posix`). | Shared libraries, CLI wrappers, Alpine/BusyBox containers, universal bootstrappers. |
| **Tier 1** | `Bash 3.2+` | `bash-3.2+` | `#!/usr/bin/env bash` | GNU Bash 3.2.57 and newer (mainstream Linux servers, stock macOS, GHA Linux/macOS/Git-Bash runners, glibc containers). Excludes Alpine/BusyBox and stock BSDs. | Pragmatic standalone automation scripts needing `pipefail`, arrays, `[[ ]]`, `<<<`, `<(...)`, and NUL-safe `read`. |
| **Tier 2** | `Bash 4.4+` | `bash-4.4+` | `#!/usr/bin/env bash` | GNU Bash 4.4 and newer (RHEL 8+, Debian 12+, Ubuntu 22.04+, AL2023, Git Bash). Excludes stock macOS, Alpine/BusyBox, and stock BSDs. | Modern Linux automation needing associative arrays (`declare -A`), `mapfile -d ''`, `local -`, namerefs, and `globstar`. |

Capability-gated utilities (`mktemp`, `timeout`, `realpath -E`, GNU flags) are
not a sequential shell tier. They form an orthogonal capability layer combined
with Tier 0, Tier 1, or Tier 2 so scripts declare host tool contracts openly
instead of assuming them.

### 1.2 Release Staging

- **v1 Core Delivery:**
  - Explicit target lattice and one-way composition enforcement (`PR-*`).
  - **Tier 0 (`POSIX.1-2017`)** and **Tier 1 (`Bash 3.2+`)** language coverage,
    compile-time guardrails, and verified emitters so explicit target choice and
    one-way library composition are real on day one.
  - Orthogonal utility capability-gating mechanism (including the portable
    `mktemp` temporary-directory helper of `FR-28`).
  - Core testing helpers (`emitsh-test`) for isolated function execution,
    temporary `PATH` stubbing, and differential migration checks.
- **v1.1 / Staged Delivery (Architecturally Accommodated in v1):**
  - **Tier 2 (`Bash 4.4+`)** constructs (`FR-23`–`FR-27`).
  - Guided/AI-assisted legacy migration playbooks built on top of `IR-4`.
- **Explicitly Deferred or Refused (Documented with Rationale):**
  - **`POSIX.1-2024` (`#!/bin/sh`) - Deferred (no target date):** Shipped LTS
    `dash` fleets block `pipefail` on Ubuntu 24.04 LTS (`dash 0.5.12-6`) until
    May 2029, and Debian 13 and Ubuntu 26.04 LTS (`dash 0.5.12-12`) lack
    `$'...'` and `read -d` past 2030, making a full `POSIX.1-2024` `#!/bin/sh`
    promise dishonest on mainstream systems.
  - **POSIX `getopts` - Deferred:** `while`/`case`/`shift` loops (`FR-11` to
    `FR-13`) handle both short and long flags without `OPTIND`/`OPTARG` state;
    tracked in the `NFR-5` refusal registry and open for a later release.
  - **`POSIX.1-2017` + `local`/`pipefail` hybrid - Refused:** `local` has
    incompatible semantics across `dash`, `bash`, `zsh`, and `ksh93`, while
    deterministic variable prefixing solves non-recursive isolation cleanly;
    `pipefail` breaks Ubuntu 24.04 LTS `dash` while still lacking Bash arrays
    and `[[ ]]`.
  - **`Bash 4.3` floor - Refused:** Omitting `mapfile -d ''` and `local -`
    for negligible reach gain over `Bash 4.4+` (RHEL 8 ships Bash `4.4.20`).
  - **Shell brace expansion (`{a,b}`) - Refused:** Non-POSIX, and host-language
    compile-time collections/loops express static expansion more safely.
  - **General-purpose language-to-shell compilation, target runtimes, and JVM
    emulation of Unix utilities - Out of Scope** per `VISION.md`.

---

## 2. Portability & Target Lattice Requirements (`PR-*`)

| ID | Requirement | Acceptance Criteria |
| :--- | :--- | :--- |
| **PR-1** | **No Silent Default Target** | Every script and library unit must declare its target (`POSIX.1-2017`, `Bash 3.2+`, `Bash 4.4+`, etc.) explicitly at the authoring boundary. Omitting a target is a compile-time error - never silently defaulted. |
| **PR-2** | **Plainly Stated Portability Contract** | Every emitted standalone script and sourceable library states its exact target header token (from Section 1.1: `posix-2017`, `bash-3.2+`, `bash-4.4+`) and opted-in utility capabilities in a lightweight, greppable header comment by default (configurable off in `CompileConfig`), alongside the target shebang on standalone scripts. A target's portability promise never widens silently. |
| **PR-3** | **Compile-Time Target Boundary Enforcement** | Constructs belonging to a richer target fail at compile time when used inside a stricter target: e.g., `pipefail`, `local`, arrays, `[[ ]]`, `$'...'`, `read -d`, `<<<`, `<(...)`, and non-`POSIX.1-2017` `[ ... ]` operators (`\<`, `\>`, `-ot`, `-nt`, `-ef`) fail to compile in `POSIX.1-2017`; `declare -A`, `mapfile`/`readarray`, `${v,,}`/`${v^^}`, `globstar`, `declare -n`, and `local -` fail to compile in `Bash 3.2+`. |
| **PR-4** | **Strict One-Way Library Composability** | A library targeting a stricter tier composes cleanly into any script whose target includes it (`POSIX.1-2017` $\rightarrow$ `Bash 3.2+` $\rightarrow$ `Bash 4.4+`). Importing or calling a richer-target or incompatible-target library fails at compile time, and importing a library never widens a script's shell target or declared utility capabilities. |
| **PR-5** | **Explicit Capability Gating for Non-Uniform Utilities** | External utilities whose availability, flags, or exit codes diverge across platforms (e.g., `timeout` absent on macOS and exiting `143` on BusyBox vs. `124` on GNU; `realpath -E` missing on pre-9.8 coreutils/BSD; GNU-specific flags; non-POSIX `mktemp`) are never silently assumed by Tier 0/1/2 targets. Using a capability-gated helper or library without declaring that capability on the unit fails at compile time. |
| **PR-6** | **No Silent Workarounds or Hidden Runtime Shims** | When a requested construct is absent from the declared target (e.g., runtime arrays or `pipefail` in `POSIX.1-2017`), the tool refuses at compile time rather than silently generating long runtime emulations or guessing ambiguous semantics. |

---

## 3. Type System & Pre-Execution Safety (`SR-*`)

All requirements below **must fail before execution - at host compile time
(`scalac`)** unless explicitly designated as a static verification pass check.

| ID | Requirement | Acceptance Criteria |
| :--- | :--- | :--- |
| **SR-1** | **Extensible Phantom Type Hierarchy** | Core defines an **open** root string type (`Str`) with built-in subtypes `Num <: Str`, `NonZero <: Num`, `Path <: Str`, and `Silent <: Str`. External libraries can define domain subtypes (e.g., `GitSha <: Str`, `NetIface <: Str`) without modifying core. |
| **SR-2** | **Sound Expression & Variable Variance** | Read-only expressions are covariant (`Expr[+A]`), allowing `Path`/`Num` wherever `Str` is accepted. Mutable variable handles (`Var[A]`) are **invariant** in `A` while remaining readable as `Expr[A]`, preventing unsafe upcast-and-overwrite bugs. |
| **SR-3** | **No Uninitialized Local Variables** | Local variables cannot be constructed outside a script/function body without initialization. Defining a local binds its handle and emits initialization together; reassignment requires an existing handle of matching type `A`. Constructor access and forward references fail at host compile time (`scalac`); cross-script and cross-function `Var`/`ArrayVar` handle leakage is explicitly designated as a Stage 3 static verification pass check. |
| **SR-4** | **Explicit External Environment Reads** | Reading an external environment variable requires an explicit typed declaration (`envVar[A]("HOME")`), making external runtime inputs visible and auditable. `envVar[A]` rejects `Num` at compile time, because external text must be validated with `parseNum` before it enters numeric contexts (`SR-10`), and rejects `Silent`, which only a command can be. |
| **SR-5** | **Compile-Time Identifier & Reserved-Word Validation** | Variable, shell-function, and `Namespace` names must be compile-time string literals matching `[A-Za-z_][A-Za-z0-9_]*`. Variable names reject read-only shell variables of the declared target (e.g., `PPID`, `UID`, `EUID`, `BASH_VERSINFO` on Bash), and shell-function names reject target reserved words and POSIX special builtins (`break`, `continue`, `eval`, `exec`, `exit`, `export`, `readonly`, `return`, `set`, `shift`, `times`, `trap`, `unset`). |
| **SR-6** | **Type-Preserving `Silent` Chaining** | Chaining `AndOr[Silent] && AndOr[B]` preserves stdout type `AndOr[B]`. Chaining a non-`Silent` left operand with `&&` or `||` widens stdout type to `AndOr[Str]`. |
| **SR-7** | **Fallible Operation Restriction** | Command substitution returns a specialized `Capture[A]`, and integer parsing (`FR-3`) returns a `NumCheck`; neither is a subtype of `Expr[A]`. A `Capture[A]` compiles only as the whole right-hand side of `define` or `:=`, or as the whole source of `parseNum`, where the shell checks its exit status; a word, an argument, or another capture takes it only through the explicit opt-out `Capture[A].unsafeInline: Expr[A]`. A pipeline in a `Capture[A]` is refused where the shell reports only its last command and an earlier one can fail (`CR-3` item 9), except through the explicit opt-out `Capture[A].unsafeLastStatus: Capture[A]`. Fallback attachment (`orElse`, plus `orDefault` on `NumCheck`) is valid only on these two and fails to compile on non-fallible expressions (`Lit`, `Var`, `Concat`). A `NumCheck` compiles only with its fallback attached, as the whole right-hand side of `define` or `:=`. |
| **SR-8** | **Typed Condition Operators** | File tests (`isDir`, `isFile`, `exists`, etc.) require `Expr[Path]`. Numeric comparisons require `Expr[Num]` and emit `-eq`/`-ne`/`-lt`/`-le`/`-gt`/`-ge`. String comparisons emit `=`/`!=`/`-z`/`-n`. |
| **SR-9** | **Compile-Time Literal Guardrails** | Compile-time literal checks reject exit/return codes outside `0..255`, literal `0` divisors in `/` and `%`, and literal heredoc bodies containing their closing delimiter on a standalone line; non-literal host integer exit/return codes (against `0..255`) and divisors (against `0`) are checked at script generation time. |
| **SR-10** | **Safe Quoting & Injection Defense by Construction** | Standard authoring never requires hand-written shell quotes or escapes. All literals, variables, paths, arrays, captures, arithmetic expressions, and array subscripts are structurally protected against word splitting, globbing, and command injection: untrusted external text cannot be claimed as `Num` and must pass runtime `parseNum` validation before it reaches `$((...))` or a Bash array subscript, and option terminators (`--`) are used by default in built-in file/navigation primitives. |
| **SR-11** | **Distinct Single-Word vs. Multi-Word Spread Types** | Multi-word expansions (`"$@"` in `FR-2`, `"${arr[@]}"` in `FR-18`, and map spreads in `FR-23`) have a distinct spread type that is not a subtype of single-word `Expr[A]`. Spreads compile only in multi-word slots (command/function argument lists and `for` item lists) and fail at compile time in single-word slots (`define`, `:=`, `[ ... ]`, `case`, `str"..."`). |

---

## 4. Target Language Coverage (`FR-*`)

### 4.1 Tier 0 - `POSIX.1-2017` (`#!/bin/sh`)

All Tier 0 constructs must also be valid in Tier 1 and Tier 2.

- **FR-1 (Literals & Composition):** String, integer, and path literals; safe
  concatenation; path joining (`dir / "sub"`); and ergonomic interpolation
  producing composed `Expr[Str]` without manual `+` chains.
- **FR-2 (Special & Positional Parameters):** Typed access to `$0`
  (`Expr[Path]`), positional arguments `$1..$N` (rejecting `Num` at compile time,
  so external arguments are validated with `parseNum`, and `Silent`), argument
  count (`$#` as trusted `Expr[Num]`), current PID (`$$` as trusted `Expr[Num]`),
  immediate binding of the last exit status (`$?` saved into a `Var[Num]` by the
  statements `defineLastStatus` / `saveLastStatus`, never exposed as a movable
  `Expr[Num]`, because every command overwrites it), safe access to last
  background PID (`$!` returned by background launch in `FR-14`), and
  word-preserving multi-word forwarding of all positional arguments (`SR-11`),
  rendered as plain `"$@"`, which succeeds without arguments under `set -u` in
  every pinned shell (unlike `FR-18` empty arrays on GNU `bash 3.2.57`). The
  older idiom `${1+"$@"}` is not used, because `bash 3.2.57` joins all arguments
  into one there when `IFS` is empty.
- **FR-3 (POSIX Arithmetic & Integer Parsing):** Integer arithmetic (`+`, `-`,
  `*`, `/`, `%`) over trusted `Expr[Num]` rendered inside `$((...))` with
  grouping preserving host precedence. `/` and `%` require a divisor that is a
  host integer other than `0` or an `Expr[NonZero]`, which only the explicit
  opt-out `unsafeNonZero(expr)` makes from a run-time number, because
  non-POSIX Bash (`Bash 3.2+` / `Bash 4.4+`) reports a division by zero and then
  goes on with the old value, also under `set -e`. Text becomes a number only
  through explicit runtime integer parsing (`parseNum(value, trim = false)`),
  which accepts canonical base-10 integers (optional single `-`, then `0` or
  `[1-9][0-9]*` in ASCII digits, rejecting leading zeros such as `010` and `08`
  to prevent octal misinterpretation), optionally trims leading and trailing
  POSIX blanks (`trim = true`), and requires an author failure handler (`orElse`
  with terminating control flow, or `orDefault` substituting a trusted `Num`)
  that holds with or without `set -e`.
- **FR-4 (POSIX Parameter Expansions):** `${v:-word}`, `${v-word}`,
  `${v:+word}`, `${v:?msg}`, type-safe `${v:=word}`, prefix/suffix stripping
  (`${v#pat}`, `${v##pat}`, `${v%pat}`, `${v%%pat}`), and string length
  (`${#v}` returning `Expr[Num]`).
- **FR-5 (Command Substitution):** `capture(andOr)` rendering as `$(...)`,
  restricted by default to the whole right-hand side of an assignment (`SR-7`),
  with full mutual recursion for nested or inline captures via explicit
  `unsafeInline`.
- **FR-6 (Commands & Per-Command Environment):** Invoking programs with typed
  arguments, optional per-command environment overrides (`CDPATH= cd ...`), and
  multi-word `"$@"` forwarding.
- **FR-7 (Pipelines & And-Or Lists):** `|`, `&&`, and `||` with automatic
  `{ ...; }` grouping whenever logical grouping differs from POSIX
  left-to-right equal precedence of `&&` and `||`.
- **FR-8 (Redirections & File Descriptors):** Attach `>`, `>>`, `<`, `2>&1`,
  `>&-`, and custom numeric FDs (`0..9`) to simple commands, subshells, groups
  (including redirected pipelines), and compound statements, plus `exec` FD
  redirections. Stdout typing follows POSIX left-to-right FD order: redirecting
  stdout away (`>`, `>>`, `1>&2`, `1>&-`) narrows stdout type to `Silent` only
  while stderr or a custom FD has not been merged into caller stdout; merging
  stderr (`2>&1`) or redirecting custom FDs widens stdout type to `Str`, except
  `2>&1` after stdout is already redirected away stays `Silent`.
- **FR-9 (Heredocs):** Distinct literal (`<<'EOF'`, zero expansion) and
  expanded (`<<EOF`, safe `$var` expansion with escaped literal `$`, `` ` ``,
  `\`) heredocs. Heredoc bodies and closing delimiters always start at
  column 0 regardless of surrounding indentation.
- **FR-10 (Conditionals):** `if / elif / else / fi` with boolean `&&`, `||`,
  `!` and automatic `{ ...; }` grouping preventing precedence drift and
  illegal `! ! cmd`.
- **FR-11 (Loops & Loop Control):** `while`, `until`, `for v in ...` (over
  typed items or `"$@"`), `break`, and `continue`.
- **FR-12 (Pattern Matching - `case ... esac`):** Match an `Expr[Str]`
  scrutinee against one or more patterns per branch using distinct glob-pattern
  forms (`*`, `?`, `[...]` kept as globs with other syntax escaped) and
  literal-pattern forms (all metacharacters quoted so a literal `*`, `?`, or
  `[` can be matched).
- **FR-13 (Positional Manipulation):** `shift` (optional count) and
  `set -- ...` for POSIX flag-parsing loops.
- **FR-14 (Subshells, Groups & Background Jobs):** `( ... )` subshells,
  `{ ...; }` groups, background execution (`&`), and `wait`.
- **FR-15 (Signals & Traps):** `trap '...' SIGNAL...` for POSIX signals
  (`EXIT`, `INT`, `TERM`, `HUP`, `QUIT`) with properly quoted trap bodies, plus
  trap reset (`trap - SIGNAL`).
- **FR-16 (Process & Environment Control):** `exit`, `return`, split-assignment
  `export` (never `export x=$(cmd)`) on external environment declarations (`SR-4`)
  and script-level `Var[A]` handles (excluding prefixed `POSIX.1-2017` function
  locals per `AR-4`; use per-command env prefixes for command-scoped overrides),
  and `unset` restricted to external environment declarations (`SR-4`) so
  initialized local `Var[A]` handles cannot become unbound in scope (`SR-3`).

- **FR-30 (POSIX `read`):** Typed `read` into a `Var[Str]` (or binding a new
  `Var[Str]`), emitting `IFS= read -r var` by default to prevent backslash
  interpretation and whitespace stripping, with explicit opt-out for raw
  `read` semantics.
- **FR-31 (Loops over Matching Files):** `for v in "$dir"/*.log` over the names
  in one typed, always quoted folder that match a glob pattern of `FR-12`,
  binding a `Var[Path]`. The body runs only for files that exist, so never for
  the unmatched pattern itself, and an empty folder path must never read the
  root folder.

### 4.2 Tier 1 - `Bash 3.2+` (`#!/usr/bin/env bash`)

Unlocks features verified across Bash `3.2.57` through `5.x` while rejecting
all Bash `4.0+` constructs at compile time (`PR-3`).

- **FR-17 (`pipefail`):** Support `set -o pipefail` (enabled by default in
  standalone `Bash 3.2+` scripts as a documented, author-controllable
  protective setting).
- **FR-18 (Typed Indexed Arrays):** Declare, initialize, append (`+=`),
  index, compute length (`${#arr[@]}` as `Expr[Num]`), and safely expand
  all elements of typed indexed arrays (`ArrayVar[A]`) as a multi-word spread
  (`SR-11`) without word-splitting, emitting `${arr[@]+"${arr[@]}"}` on
  `Bash 3.2+` so empty arrays do not fail under `set -u` on Bash 3.2 through
  4.3.
- **FR-19 (Extended Tests `[[ ... ]]`):** Support `[[ ... ]]` with glob
  matching, regex matching (`=~`, properly preserving unquoted regex RHS),
  and safe internal `&&`/`||` grouping.
- **FR-20 (ANSI-C Quoting, Here-Strings & Process Substitution):** Support
  `$'...'` literals, `<<<` here-strings, and `<(...)` / `>(...)` process
  substitution redirections.
- **FR-21 (NUL-Delimited `read` & `BASH_SOURCE`):** Support `read -r -d ''`
  for safe NUL-delimited iteration and typed access to `BASH_SOURCE[0]`
  (`Expr[Path]`).
- **FR-22 (Safe Split `local` Semantics):** When emitting `local` in Bash
  functions, **never** combine `local` declaration with a command substitution
  (`local x=$(cmd)` masks non-zero exit status under `set -e` / SC2155). Always
  emit `local x` on its own statement followed by `x=$(cmd)`. The sole
  non-split exception is `defineLastStatus`, which emits `local x=$?` on one
  line, because a separate `local x` resets `$?` to `0` and `$?` is not a
  command substitution.

### 4.3 Tier 2 - `Bash 4.4+` (`#!/usr/bin/env bash`) *(Staged / Opt-In)*

- **FR-23 (Typed Associative Arrays):** `declare -A` maps with typed keys and
  values, safe lookup, mutation, key listing, and length.
- **FR-24 (NUL-Safe Array Loading):** `mapfile -d ''` / `readarray -d ''`
  loading into typed `ArrayVar[A]`.
- **FR-25 (Scoped Shell Options & Namerefs):** `local -` for function-scoped
  shell options and type-checked `declare -n` namerefs.
- **FR-26 (Case Modification & `globstar`):** `${v,,}`, `${v^^}`, `${v,}`,
  `${v^}` parameter expansions and explicit `shopt -s globstar`.
- **FR-27 (Optional `BASH_VERSINFO` Guard):** Author-controllable pre-flight
  version check at script startup verifying Bash `>= 4.4` and exiting with a
  clear diagnostic if invoked on an older Bash (such as stock macOS `3.2.57`).

### 4.4 Capability-Gated Utilities (Orthogonal to Tiers 0, 1, and 2)

- **FR-28 (Portable Temp-Directory Helper - Explicit `mktemp` Capability):**
  When the `mktemp` capability is opted in, the temporary-directory helper must
  emit `mktemp -d "${TMPDIR:-/tmp}/prefix.XXXXXX"` across all targets (never
  bare `mktemp -d`, never `-t`, never `--suffix` or non-trailing `X` runs),
  guaranteeing identical behavior across GNU coreutils, BusyBox, BSD, and
  sandboxed macOS. Named files with extensions are created inside that temp
  directory and cleaned up idempotently on `EXIT`, with `INT` and `TERM`
  handlers terminating immediately rather than resuming execution after cleanup
  (composing safely with other cleanups per `AR-8`).
- **FR-29 (Host Utility Capability Declarations):** Provide a uniform mechanism
  for scripts and wrapper libraries to declare external utility/flag
  capabilities (e.g., `timeout`, `realpath -E`, GNU coreutils flags) so host
  assumptions are explicit in source and optionally checked at script startup.

---

## 5. Composition, Reuse & Ecosystem Extensibility (`AR-*`)

- **AR-1 (Host-Language Compile-Time Composition):** Ordinary host-language
  functions, collections, and loops compose and inline typed shell intent
  cleanly without runtime overhead.
- **AR-2 (First-Class Target-Tagged Shell Functions - `ShFn`):** Reusable
  shell functions declare their explicit portability target (`T`), typed
  parameters (`0..N` plus variadic `"$@"` per `SR-11`), and an author-declared
  stdout type (`Out <: Str`, rejecting `Num` at compile time and documented as
  unchecked against the body in `NFR-5`). Calling a `ShFn` produces a
  `Pipeline[Out]` usable in `run`, `|`, `&&`, and `capture`, subject to one-way
  target compatibility (`PR-4`). `ShFn`s taking `Num` parameters are allowed
  within `emitsh` code (where every call site is type-checked) and refused as
  exports of a Sourceable Library (`CR-5`, `IR-1`), where external shell callers
  are unchecked.
- **AR-3 (Automatic Transitive Hoisting & Ordering):** Emission roots are
  `main` in Standalone Mode (plus any `ShFn`s explicitly attached to the
  `Script` when dead-code elimination is disabled per `CR-5`) and the unit's
  explicitly designated exported `ShFn`s in Sourceable Library Mode (`CR-5`).
  Referenced `ShFn` definitions
  are discovered transitively from those roots, deduplicated, and emitted in
  deterministic topological order (helpers before callers, with deterministic
  ordering for cycles).
- **AR-4 (Target-Safe Variable Isolation / Hygiene):**
  - Under **`POSIX.1-2017`**: locals inside a `ShFn` are deterministically
    prefixed (e.g., `_${fnName}_${varName}`), eliminating cross-function
    clobbering and avoiding `local`'s cross-shell semantic divergences.
  - Under **`Bash 3.2+` / `Bash 4.4+`**: functions may use split `local`
    (`FR-22`), while imported `POSIX.1-2017` library functions preserve
    deterministic prefixed isolation (guarded by `CR-3` item 6).
- **AR-5 (Cross-Library Namespacing):** Optional contextual `Namespace`
  prefixes `ShFn` names automatically so independent libraries compose inside
  one script without out-of-band coordination or function-name collisions.
- **AR-6 (Safe Public Extension Factories):** Core exposes safe public
  constructors (`typedCmd`, `silentCmd`, `typedLit`, etc.) so external CLI
  wrapper libraries build strongly typed APIs without touching mutable or
  unsafe compiler internals. `typedCmd` rejects `Num` (and abstract or missing
  types) at compile time so external stdout cannot forge an unchecked `Num`;
  `typedLit` accepts only open user-defined `Str` subtypes so callers cannot
  forge unchecked `Num`, `Path`, or `Silent` literals.
- **AR-7 (Strict Core Language Boundary):** Core owns only shell language
  semantics, essential target builtins (`cd`, `pwd`, `true`, `false`,
  `command`, `test`/`[`, `read`), POSIX-standardized utilities (`printf`,
  `dirname`, `basename`, with output helpers lowering to `printf` rather than
  `echo`), and the utility capability-gating mechanism (`FR-28`, `FR-29`).
  Wrappers for third-party CLI tools (`git`, `ip`, `claude`, `docker`) and
  higher-level
  automation layers live outside core.
- **AR-8 (Collision-Free Cleanup & Trap Composition):** Independent libraries
  and script blocks registering `FR-28` temp-directory cleanups compose in one
  script without overwriting each other's `EXIT`, `INT`, or `TERM` traps,
  cleaning up all registered directories in reverse order on normal exit or
  signal termination. Conflicting raw `FR-15` traps on the same signal within
  one unit are composed or rejected by static verification.

---

## 6. Compilation, Static Verification & Author-Controlled Emission (`CR-*`)

- **CR-1 (Pure Multi-Stage Compilation Pipeline):** Compiling a script or
  library unit is a pure function returning either a non-empty collection of
  `ScriptError`s (using zero third-party dependencies per `NFR-1`) or rendered
  shell, comprising independently testable stages that do not short-circuit
  before static verification:
  1. **Link & Hoist:** Transitive `ShFn` discovery from `AR-3` roots,
     deduplication, topological sorting, and recording duplicate-name
     conflicts.
  2. **Hygiene & Optimization:** Target-appropriate local variable isolation
     and optional elimination of unused `ShFn`s and side-effect-free variable
     declarations (never removing side-effecting captures).
  3. **Static Verification:** Full-tree invariant checks accumulating all
     link, hygiene, and verification errors together.
  4. **Target Renderer:** Deterministic, idiomatic emission for the declared
     target when no errors were found.
- **CR-2 (Error Accumulation & Actionable Diagnostics):** Compilation
  accumulates **all** detectable errors across stages rather than stopping at
  the first error or letting an earlier stage (such as duplicate `ShFn` names)
  hide unrelated static verification errors. Every `ScriptError` includes a
  stable error code, clear description, offending symbol/node context, and a
  concrete remediation hint readable by humans and coding agents.
- **CR-3 (Required Static Verification Invariants):** At minimum, static
  verification must reject:
  1. Duplicate `ShFn` names bound to distinct bodies.
  2. Dynamic or non-literal heredoc delimiter collisions.
  3. Unreachable statements immediately following unconditional `exit` or
     `return` in the same block.
  4. `return` outside a `ShFn`, or `break`/`continue` outside a loop.
  5. Self-recursive or mutually recursive `POSIX.1-2017` `ShFn` declaring or
     mutating prefixed locals (where static prefixing cannot isolate frames).
  6. Variable name collisions introduced after deterministic prefixing (e.g.,
     a top-level variable manually named `_foo_bar` colliding with `foo`'s
     local `bar`).
  7. Any emission-time target boundary or split-`local` invariant violation
     (defense in depth behind `PR-3` / `FR-22`).
  8. Unsound `parseNum` fallbacks: an `orElse` block that does not terminate,
     one that on reassignment (`:=`) breaks or continues past the target
     variable's declaring scope, an `orDefault` value that Bash could skip, and
     any read of the target variable while it holds the unvalidated text; and
     `Library` exports of any `ShFn` with a `Num` parameter (defense in depth
     behind `AR-2` / `SR-10`).
  9. A pipeline in a command substitution without `pipefail`, if a command
     before its last one can fail: its failure would reach neither the exit
     status nor the fallback (`SR-7`).
- **CR-4 (Configurable Static Audits & Explicit Suppressions):** Safety and
  resource-leak audits (such as direct `mktemp` usage without an `EXIT` trap)
  fail compilation by default and can be explicitly disabled or suppressed per
  rule in `CompileConfig`. Non-safety hygiene checks (such as unused pure
  variable declarations) are configurable in `CompileConfig`.
- **CR-5 (Author-Controlled Emission & Protective Defaults):** `CompileConfig`
  gives authors explicit control over generated shell shape:
  - **Standalone Script Mode:** Emits the declared target's shebang
    (`#!/bin/sh` or `#!/usr/bin/env bash`) and lightweight, documented
    protective defaults (`set -eu` for `POSIX.1-2017`; `set -euo pipefail` for
    `Bash 3.2+` / `Bash 4.4+`), with explicit config controls allowing authors
    to adjust or disable individual protective options. Dead-code elimination
    of unused side-effect-free variables and `ShFn`s explicitly attached to the
    `Script` defaults to **ON** (configurable OFF; unreferenced host-language
    `ShFn` values not attached to the `Script` are not discovered, and
    side-effecting captures are never removed).
  - **Sourceable Library Mode:** Omits shebang and top-level `set` mutations
    (never alters or depends on caller shell options such as `set -e`,
    `set -u`, or `pipefail`), emits all `AR-3` exported `ShFn`s and their
    transitive helpers, and defaults dead-code elimination to **OFF** for
    exported `ShFn`s so unmigrated scripts can source the output cleanly.
  - **Optional Pre-Flight Guards (Author Opt-In):**
    - External command guard (`command -v` check exiting `127` when a
      referenced command is absent from `PATH` and shell builtins/applets,
      documenting that BusyBox built-in applets satisfy `command -v`).
    - Bash version guard (`FR-27`, `Bash 4.4+` tier).
  - **Formatting:** Configurable indentation width (default: 2 spaces).
- **CR-6 (Idiomatic, Deterministic, Diff-Friendly Output):**
  - Identical input + `CompileConfig` always produces **byte-for-byte
    identical** output.
  - Non-empty pure literals made solely of shell-inert ASCII characters
    (`[A-Za-z0-9_./:@%+,=-]+`, excluding `=` in command or assignment-builtin
    position) render bare; all other pure literals render in single quotes
    (`'...'`, escaping `'` as `'\''`).
  - Double-quoted expressions escape only `\`, `$`, `` ` ``, `"`, and use
    one-character lookahead (`${v}_x` vs. `$v/x`).
  - Lone variable, capture, or arithmetic assignment RHS omits redundant outer
    quotes (`baseDir=$(...)`).
  - Empty blocks emit `:` so no target shell rejects empty compound bodies.

---

## 7. Legacy Interoperability, Opt-Outs & Migration (`IR-*`)

- **IR-1 (Outbound - Sourceable Libraries):** Compile a set of `ShFn`s in
  Library Mode (`CR-5`) to produce an ordinary `.sh` file importable by
  unmigrated scripts via `. ./lib.sh`.
- **IR-2 (Inbound - Sourcing & External Function Stubs):** Support sourcing an
  existing shell file (`. "$path"`) and declaring manual typed external
  function stubs (`externShFn...`) backed by sourced legacy scripts without
  hoisting definitions for them; automatic parsing of legacy shell is out of
  scope. Stub stdout types reject `Num` at compile time; all other stub types
  are unverified author claims, and sourcing may run code or alter shell state
  (documented in `NFR-5`).
- **IR-3 (Explicit, Visible Opt-Out into Raw Target Semantics):** Provide a
  clearly named, greppable opt-out primitive (e.g., `unsafeRawSh(...)`)
  allowing authors to emit raw statements or expressions in the declared
  target when modeling an edge case directly is impractical. Opt-outs must
  never masquerade as verified code: they remain greppable in source and emit
  a lightweight marker comment (e.g., `# emitsh:raw`) in generated shell by
  default (configurable in `CompileConfig`) so auditors of the output alone
  can spot unverified regions.
- **IR-4 (Differential Testing Primitives for Migration):** `emitsh-test`
  provides a harness running a legacy script and an `emitsh`-generated script
  under identical isolated environments (temp working directory, args, env
  vars, stubbed binaries) and comparing exit codes, stdout, stderr, and
  selected filesystem outputs - supporting both **Strict Equivalence** and
  **Harden-on-Migrate** policies.

---

## 8. Testing & Verification (`VR-*`)

- **VR-1 (Negative Compile Tests):** Automated negative compile tests verify
  every `SR-*` rule plus `PR-1` (omitted target fails), `PR-3` (out-of-target
  constructs fail), `PR-4` (richer or incompatible libraries fail), and `PR-5`
  (missing capabilities fail), checking both compile failure and diagnostic
  clarity. Tests combine `scala.compiletime.testing.typeCheckErrors` with full
  `scalac` compilation from an external package for post-typer and visibility
  rules such as `SR-3`.
- **VR-2 (Compiler & Determinism Unit Tests):** Unit tests cover all AST
  nodes, all compilation stages, error accumulation (`CR-2`), protective-option
  overrides (`CR-5`), Library vs. Standalone output, and byte-for-byte
  determinism (`CR-6`).
- **VR-3 (Isolated Shell-Domain Unit Testing):** `emitsh-test` executes an
  individual `ShFn` in isolation inside its target shell with configurable
  arguments, env vars, stdin, and temporary stubbed binaries on `PATH`,
  returning structured exit status, stdout, and stderr. Documentation and
  helpers note that BusyBox built-in applets bypass `PATH` stubs, so tests
  stubbing applet names run on non-BusyBox shells or stub non-applet binaries
  under BusyBox.
- **VR-4 (Pinned Multi-Shell CI Matrix - Primary Runtime Portability Gate):**
  Generated scripts are continuously executed in CI against real pinned shell
  versions matching each tier's contract:
  - **`POSIX.1-2017` matrix:** `dash 0.5.12-6` (Ubuntu 24.04 LTS; primary
    oracle catching illegal `pipefail`), `dash 0.5.12-12` (Debian 13 / Ubuntu
    26.04 LTS; catches `$'...'` and `read -d`), and `busybox 1.37 ash`
    (Alpine 3.24; catches missing Bash and BusyBox divergences). `bash 3.2.57
    --posix` runs as a stock-macOS compatibility check rather than a
    bashism-rejection oracle; `BSD sh` stays outside automated CI verification
    until added to this matrix.
  - **`Bash 3.2+` matrix:** Real `bash 3.2.57` (catches accidental Bash 4.0+
    leaks) and modern `bash 5.x`.
  - **`Bash 4.4+` matrix:** `bash 4.4` (RHEL 8 floor) and `bash 5.x`, plus
    verification that the optional `BASH_VERSINFO` guard fails cleanly on
    `bash 3.2.57`.
- **VR-5 (Supplementary `ShellCheck` Gate - Explicit v0.12.0+ Caveat):** Run
  `shellcheck` against rendered scripts in tests as a secondary hygiene check
  (catching quoting, SC2155 split-`local`, and general lint defects). Because
  `shellcheck -s sh` (v0.12.0+) targets `POSIX.1-2024` and silently permits
  `pipefail`, `$'...'`, and `-ot`/`-nt`/`-ef` in `[ ... ]` with no
  `POSIX.1-2017` switch (while still warning on `\<`/`\>`, `read -d`, and
  `local`), `shellcheck` **must never** serve as the primary `POSIX.1-2017`
  gate; `PR-3` and `VR-4` own that guarantee.
- **VR-6 (Adversarial Input Suite):** Execution tests cover paths/values with
  spaces, single and double quotes, literal `$()` / backticks, `*` globs,
  leading dashes (`-rf`), poisoned `CDPATH`, zero-argument `"$@"` and empty
  arrays under `set -u`, custom/restricted `$TMPDIR` (verifying `FR-28`),
  NUL-delimited streams on Bash tiers, and integer-parsing attacks and edge
  cases (`n[$(...)]`, `""`, unset, `-`, `-5`, `--5`, `+5`, `0`, `010`, `08`,
  `"1 2"`, `"1\n2"`, digits of other scripts in a UTF-8 locale, and
  space-padded `wc -l` output) under both `set -eu` and `set +e`.
- **VR-7 (Host-Domain Verification Helpers in `emitsh-test`):** Alongside
  `VR-3` shell execution, `emitsh-test` exposes fast Scala-domain helpers
  allowing downstream authors to assert clean `CR-1` compilation, match
  expected `ScriptError` codes and hints, and run deterministic rendered-output
  snapshot assertions without spawning shell processes.

---

## 9. Packaging, Tooling Reuse & Non-Functional Requirements (`NFR-*`)

- **NFR-1 (Standard Tooling & Zero Core Dependencies):** Built on Scala 3.3
  LTS or newer (verified in CI against the pinned minimum supported Scala 3
  version, avoiding post-3.3 compiler features while 3.3 LTS is supported) with
  **zero** third-party runtime dependencies in `emitsh-core`.
  Authoring reuses standard Scala compiler diagnostics, build tools, and IDE
  tooling (Metals / IntelliJ) with no bespoke editor environment.
- **NFR-2 (Zero Target Runtime Dependencies):** Emitted scripts require only
  the declared shell target and any explicitly invoked external commands.
- **NFR-3 (Single-File Entry & Target Onboarding Guidance):** Usable from a
  single `.scala` file via `scala-cli`. Documentation and Quickstart templates
  provide concrete target recommendations (e.g., `POSIX.1-2017` for shared
  libraries and Alpine/minimal containers; `Bash 3.2+` for standalone
  cross-platform scripts) so omitting a silent default never causes onboarding
  friction.
- **NFR-4 (Safety-First Compile Budget):** Prioritize strong static checks and
  clear error messages over minimal compile times, while preventing
  pathological type-inference blowups on normal scripts.
- **NFR-5 (Candor, Refusal Registry & Human-Responsible Maintenance):**
  Maintain an explicit registry of deliberate refusals and omissions with
  rationales, plain statements of where static guarantees stop and what stays
  the author's responsibility (including unchecked author-declared non-`Num`
  stdout types in `AR-2`/`AR-6`/`IR-2`, `unsafeInline` captures,
  `unsafeNonZero` divisors, 64-bit integer overflow in shell arithmetic,
  delayed evaluation of `Expr` values across mutations, out-of-bounds
  `ArrayVar[Num]` reads under `set +u`, sourced legacy files, `IR-3` raw
  opt-outs, `set -e` conditional/subshell rules, and BusyBox applet shadowing),
  clear scope boundaries, and progressive onboarding docs usable by humans and
  coding agents, and human-accountable review standards.
- **NFR-6 (Clean Eject & Post-Processing Freedom):** Generated scripts and
  libraries contain no tool checksums, edit restrictions, or fragile layout
  dependencies. Teams can stop using `emitsh` and maintain emitted outputs by
  hand, and external post-processing (such as formatting with `shfmt` or
  author-chosen transformations) preserves `VR-4` runtime behavior.

---

## 10. Acceptance Benchmarks (Definition of "v1 Works")

`emitsh` v1 is functionally proven when all five benchmarks compile cleanly,
pass negative compile tests (`VR-1`), pass their pinned `VR-4` multi-shell
matrices, and pass `VR-5` supplementary `shellcheck` hygiene checks:

1. **Universal Launcher Benchmark (`POSIX.1-2017`):** Resolves `$0` safely
   under spaces and poisoned `CDPATH`, computes relative paths, forwards `"$@"`
   (including zero arguments under `set -u`), and verifies invocations via a
   stubbed binary across `dash 0.5.12-6`, `dash 0.5.12-12`, `busybox 1.37 ash`,
   and `bash 3.2.57 --posix`.
2. **CLI Flag-Parser & Config-Generator Benchmark (`POSIX.1-2017` + `mktemp`
   Capability):** `while`/`case`/`shift` parsing, portable
   `mktemp -d "${TMPDIR:-/tmp}/prefix.XXXXXX"` + idempotent `EXIT` cleanup
   with immediate `INT`/`TERM` termination under a custom `$TMPDIR`, literal
   and expanded heredocs inside indented blocks (bodies and delimiters at
   column 0 per `FR-9`),
   and FD redirections (`2>&1`).
3. **Standalone Automation Benchmark (`Bash 3.2+`):** Uses `pipefail`, typed
   indexed arrays (including empty-array expansion under `set -u`), `[[ ... ]]`,
   `read -r -d ''`, `<<<`, `<(...)`, and split `local` declarations, verified
   on real **`bash 3.2.57`** and `bash 5.x`, with negative compile tests
   confirming Bash 4.0+ constructs are rejected.
4. **One-Way Multi-Library Composition Benchmark (`POSIX.1-2017` Libraries
   $\rightarrow$ `POSIX.1-2017` & `Bash 3.2+` Scripts):** Two independent
   namespaced `POSIX.1-2017` wrapper libraries defining custom `Str` subtypes
   and `ShFn`s with identical internal local names (`tmp`, `dir`) compose
   cleanly into **both** a `POSIX.1-2017` script and a `Bash 3.2+` script with
   zero collisions - while a negative compile test proves a `Bash 3.2+` library
   cannot be imported into a `POSIX.1-2017` script.
5. **Brownfield Interop & Differential Migration Benchmark:** Emits a
   sourceable `POSIX.1-2017` helper library (Library Mode) sourced by a plain
   legacy `.sh` script, calls a legacy helper via `externShFn`, and validates
   a migrated script against its legacy original using `IR-4` differential
   testing.
