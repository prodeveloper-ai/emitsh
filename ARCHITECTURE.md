# Architecture Specification - `emitsh`

This document defines the technical architecture, type-level encoding, AST
model, compiler pipeline, macro boundaries, and verification harness for
**`emitsh` v1** (`POSIX.1-2017` + `Bash 3.2+` + orthogonal utility
capabilities), designed to satisfy `REQUIREMENTS.md` and `VISION.md`.

It describes version 1 as it will be. Parts of it are not built yet: `PLAN.md`
says which milestone brings what.

---

## 1. Architectural Principles

Design decisions follow `VISION.md` paired with the **Principle of Least Power**
(selecting the simplest Scala 3.3 LTS mechanism capable of enforcing each
requirement):

1. **Plain Immutable Data Over Higher-Kinded Abstractions:** The AST is plain
   immutable `enum` / `case class` data - no Free Monads, no tagless-final `F[_]`,
   and no third-party FP frameworks (`NFR-1`).
2. **Types First, Validator Macros Only at Leaves:** Target lattices,
   capabilities, phantom types, variance, `Silent` chaining, capture fallbacks,
   and single-word vs. multi-word spread separation are pure Scala types. Macros
   are restricted strictly to **leaf compile-time validation** (identifier
   regexes, reserved words, literal bounds, heredoc delimiter scans, `typedLit`
   type checks) and never rewrite control flow or synthesize hidden runtime
   behavior.
3. **Scoped Local Mutability, Pure Boundaries:** `Builder` and the compiler
   pipeline use private, tightly scoped `ListBuffer` accumulators internally,
   exposing strictly immutable ASTs and pure `Either` results at API boundaries.
4. **Explicit Dependencies Over Ambient Magic:** Target selection and capability
   opt-ins are always explicit values in user code, with no silent default
   targets (`PR-1`) and no `given Conversion` that converts anything (the few that
   exist only carry an error message, Section 3.3). Library `Namespace`
   supports optional contextual `given Namespace` scoping (`AR-5`, defaulting
   to unprefixed names) without introducing ambient target defaults.
5. **No Speculative v1.1 Abstraction:** v1 models `POSIX.1-2017`, `Bash 3.2+`,
   and orthogonal capabilities cleanly without unused generic AST hooks for
   `Bash 4.4+`. Adding Tier 2 nodes in v1.1 is a compiler-guided refactor over
   internal AST `enum`s.

---

## 2. Module & Package Topology

```text
emitsh/
├── emitsh-core/                 # Zero third-party runtime deps (Scala 3.3 LTS stdlib only)
│   ├── src/main/scala/emitsh/
│   │   ├── target/               # ShellTarget lattice, Capability, CapSpec, Target entrypoints
│   │   ├── types/                # Open Str hierarchy, Expr, Var, EnvVar, Spread, ArrayVar
│   │   ├── ast/                  # Immutable AST internals (private[emitsh]); public unit handles
│   │   ├── macros/               # Leaf validator macros (identifiers, literals, typedLit)
│   │   ├── dsl/                  # Builder[+T, +C], core builtins, Namespace, ShFn
│   │   ├── bash32/               # Tier 1 Bash 3.2+ operations (emitsh.bash32.*)
│   │   ├── ext/                  # Public library extension factories & capability declarations
│   │   └── compiler/             # 4-stage pipeline: Link, Transform, Verify, Render, Config
│   └── src/test/scala/           # Suites that need no helper: types, macros, external visibility (VR-1)
├── emitsh-test/                 # Depends on emitsh-core; test helpers for downstream & core
│   ├── src/main/scala/emitsh/test/
│   │   ├── HostAssert.scala      # Pure CR-1 compile, error-code, and snapshot assertions (VR-7)
│   │   ├── ShRunner.scala        # Isolated ShFn & Script execution + PATH stubs (VR-3)
│   │   ├── DiffRunner.scala      # Legacy vs. emitsh differential test harness (IR-4)
│   │   ├── ShellMatrix.scala     # Pinned multi-shell discovery & ShellCheck helper (VR-4/5)
│   │   └── Adversarial.scala     # Shared VR-6 adversarial input fixtures
│   └── src/test/scala/           # Suites of the helpers, and those of core that use them (errors, goldens, execution)
├── docs/                         # Refusal registry, target onboarding, contributor guide (NFR-3/5)
└── examples/                     # Acceptance benchmarks & multi-library demo (not published in core)
    ├── benchmark-launcher/       # Benchmark 1: POSIX.1-2017 universal launcher
    ├── benchmark-flags-config/   # Benchmark 2: POSIX.1-2017 + Mktemp flag parser & heredocs
    ├── benchmark-bash32/         # Benchmark 3: Bash 3.2+ arrays, [[ ]], pipefail, NUL read
    ├── demo-libs/                # Benchmark 4: Independent namespaced POSIX wrapper libs
    └── benchmark-interop/        # Benchmark 5: Library mode + externShFn + diff testing
```

- **Visibility boundary (`private[emitsh]`):** Raw AST nodes,
  `Var`/`EnvVar`/`ArrayVar` constructors, `ScopeId`, and `Builder` mutation
  methods are `private[emitsh]`. Authoring-level types (`Target`, `CapSpec`,
  `ShFn`, `CompilationUnit`, `Script`, `Library`, `ErrorCode`, `ScriptError`)
  are public with `private[emitsh]` constructors. Because Scala 3.3 LTS lacks
  `@publicInBinary` (`NFR-1`) and forbids calling `private[emitsh]`
  constructors directly from `inline` methods, validator macros return `opaque`
  validated tokens (`Checked[Rule, V]`, Section 6) passed to public DSL methods. External consumers and
  external negative compile tests (`VR-1`) live outside package `emitsh`.
- **Single-file `scala-cli` ergonomics (`NFR-3`):** Explicit named top-level
  `export` clauses in `package emitsh` (not wildcard package exports, which
  Scala 3 rejects) re-export `Target`, core types, DSL operations, `Caps`,
  `Namespace`, `CompileConfig`, and `EmitSh.compile` so one `import emitsh.*`
  suffices. Because Scala 3 wildcard imports omit `given` instances, the default
  `Namespace.none` is resolved via `object Namespace` companion implicit scope
  (or a default `using` parameter on `shFn*`) so callers do not need
  `import emitsh.given`. Bash 3.2+
  operations live exclusively in `emitsh.bash32.*`, keeping POSIX autocomplete
  clean.

---

## 3. Type-Level Architecture

### 3.1 One-Way Target Lattice & Orthogonal Capabilities (`PR-1`–`PR-5`)

Shell targets form a linear subtyping hierarchy; utility capabilities form an
orthogonal intersection lattice:

```scala
package emitsh.target

sealed trait ShellTarget
sealed trait Posix2017 extends ShellTarget
sealed trait Bash32    extends Posix2017
sealed trait Bash44    extends Bash32 // Type-level placeholder for v1.1; no v1 emitter yet

trait Capability
trait Mktemp extends Capability // Built-in FR-28 capability; external tools use declareCapability (AR-7)
```

Runtime target and capability metadata travels alongside compile-time phantom
types in lightweight value tokens, requiring zero macros or reflection to render
`PR-2` portability headers or `FR-29` optional startup probes:

```scala
enum TargetId(val headerId: String, val shebang: String):
  case Posix2017 extends TargetId("posix-2017", "#!/bin/sh")
  case Bash32    extends TargetId("bash-3.2+",  "#!/usr/bin/env bash")
  case Bash44    extends TargetId("bash-4.4+",  "#!/usr/bin/env bash")

final case class CapEntry private[emitsh] (
    id: String,
    startupCheck: Option[Ast.AndOr] = None,
)

final class CapSpec[C <: Capability] private[emitsh] (
    private[emitsh] val entries: Set[CapEntry] // Union keeps every startupCheck, in any order of `&`
):
  def ids: Vector[String] = entries.map(_.id).toVector.sorted // Each id once
  def &[C2 <: Capability](other: CapSpec[C2]): CapSpec[C & C2] =
    new CapSpec[C & C2](entries ++ other.entries)

object Caps:
  val none: CapSpec[Capability] = new CapSpec(Set.empty)
  val mktemp: CapSpec[Mktemp]   = new CapSpec(Set(CapEntry("mktemp")))

final class Target[T <: ShellTarget, C <: Capability] private[emitsh] (
    val targetId: TargetId,
    val caps: CapSpec[C],
):
  def withCaps[C2 <: Capability](extra: CapSpec[C2]): Target[T, C & C2] =
    new Target[T, C & C2](targetId, caps & extra)
  def script(using Outermost)(body: Builder[T, C] ?=> Unit): Script[T, C] = ...
  inline def library(inline exports: ShFn[T, C, ?, ?]*): Library[T, C] =
    checkedLibrary(TypeMacro.checkLibraryExports[T, C](exports))
  def checkedLibrary(exports: Checked[TypeMacro.LibraryExports, Seq[ShFn[T, C, ?, ?]]]): Library[T, C] = ...

// @implicitNotFound tells the author to define the script outside the enclosing one
type Outermost = NotGiven[Builder[ShellTarget, Capability]]

object Target:
  val Posix2017: Target[Posix2017, Capability] = new Target(TargetId.Posix2017, Caps.none)
  val Bash32:    Target[Bash32, Capability]    = new Target(TargetId.Bash32, Caps.none)
```

`CapSpec` entries form a set, so `&` is commutative and loses nothing: when two
libraries declare one `id` with different `startupCheck`s, both checks stay and
both must pass, while the header lists the `id` once. Because a set has no
order, Stage 4 emits the checks sorted by `id` and rendered text (`CR-6`).

### 3.2 Covariant `Builder[+T, +C]` & Parameter-List Inference Rule

`Builder` is **covariant** in both `T` and `C`:

```scala
@scala.annotation.implicitNotFound(
  "This construct or library requires target ${T} with capabilities ${C}, " +
    "which the enclosing block does not provide. Choose a target that includes " +
    "it or opt in with withCaps; a target is never widened silently."
) // PR-3..PR-5
final class Builder[+T <: ShellTarget, +C <: Capability] private[emitsh] (
    private[emitsh] val targetId: TargetId,
    private[emitsh] val caps: CapSpec[?],
    private[emitsh] val rootScopeId: ScopeId, // Enclosing Script or ShFn root (Stage 2 hygiene)
    private[emitsh] val scopeId: ScopeId,     // Current lexical block (Stage 3 scope checks)
    private[emitsh] val fnContext: Option[String],
)
```

Because `Builder[+T, +C]` is covariant:
- `Builder[Bash32, Mktemp & Timeout]` is a subtype of
  `Builder[Posix2017, Capability]`, `Builder[Posix2017, Mktemp]`, and
  `Builder[Bash32, Capability]`.
- `Builder[Posix2017, Capability]` is **not** a subtype of
  `Builder[Bash32, Capability]` (blocks Bash constructs and Bash libraries in
  POSIX scripts, `PR-3`/`PR-4`) and **not** a subtype of
  `Builder[Posix2017, Mktemp]` (blocks `mktempDir` without opt-in, `PR-5`).
- Operations declare their exact minimum requirements cleanly with no wildcards:
  - POSIX operation: `(using Builder[Posix2017, Capability])`
  - Bash 3.2+ operation: `(using Builder[Bash32, Capability])`
  - `mktemp` helper: `(using Builder[Posix2017, Mktemp])`
  - Calling a `ShFn[ReqT, ReqC, ...]`: `(using Builder[ReqT, ReqC])`

> **Critical Scala 3.3 LTS Inference Rule for Block Combinators:**
> Any combinator that opens a child block (`when`, `loopWhile`, `forEach`,
> `forEachFile`, `subshell`, `group`, `matchOn`, `onTrap`) **must place `(using b: Builder[T, C])`
> in a parameter list *before* `(body: Builder[T, C] ?=> Unit)`**:
>
> ```scala
> final class WhenBranch[T <: ShellTarget, C <: Capability] private[emitsh] (...):
>   def elif(cond: => Cond)(body: Builder[T, C] ?=> Unit): WhenBranch[T, C]
>   def otherwise(body: Builder[T, C] ?=> Unit): Unit
>
> def when[T <: ShellTarget, C <: Capability](cond: => Cond, redirects: RedirectSpec*)(using
>     b: Builder[T, C]
> )(body: Builder[T, C] ?=> Unit): WhenBranch[T, C]
> ```
>
> Placing `using b` first fixes `T` and `C` to the enclosing scope's exact
> target and capabilities before `body` is typechecked, while remaining
> completely invisible at call sites (`when(isDir(p)): ...`). This ordering
> preserves covariant `Builder[+T, +C]` inference, capability intersections,
> nested block combinators, and `@implicitNotFound` refusal diagnostics on
> Scala 3.3 LTS and newer.

> **Units Never Nest:** Every method that opens a unit or a function body
> (`script`, and `shFn*` likewise) requires `Outermost` evidence that no
> `Builder` is in scope. Inside another block, contextual lookup would fall back
> to the outer `Builder` for any operation the inner target refuses, and emit it
> into the outer unit silently.
>
> **Only the Open Block Writes:** A helper defined inside a script without a
> `Builder` of its own holds the one it was defined with, and no type tells from
> which block it is called: `orElse fail("...")` would write `exit 1` before the
> assignment. So a `Builder` accepts statements only while its block is the one
> being written. While a nested block runs, `emit` and `block` on every enclosing
> `Builder` throw, and so do they after its script or block is complete, where a
> statement would be lost. The message says to give the helper
> `(using Builder[...])`. Every method that opens a block does it through
> `Builder.block`, which also reopens the parent when the body throws.
>
> **Null Builders:** Scala lets a caller pass `null` as a `Builder`, which no type
> can refuse. Statement operations fail on it when they emit; gated operations
> that only return a value (Section 5.2, `emitsh.bash32.*`) must dereference
> their `Builder` so they fail as well.

### 3.3 Open Phantom Type Hierarchy (`SR-1`, `SR-2`, `SR-11`)

```scala
package emitsh.types

trait Str                         // Open! External libs write: trait GitSha extends Str
sealed trait Num     extends Str
sealed trait NonZero extends Num  // Divisor for `/` and `%` (FR-3)
sealed trait Path    extends Str
sealed trait Silent  extends Str

// Single-word shell expression (covariant)
sealed trait Expr[+A <: Str]

// Fallible capture - NOT a subtype of Expr[A] (SR-7)
final class Capture[+A <: Str] private[emitsh] (
    private[emitsh] val commands: Ast.AndOr,
    status: Ast.PipeStatus, // Every, until one of the two opt-outs below changes it (Section 4)
):
  infix def orElse[T <: ShellTarget, C <: Capability](using
      Builder[T, C]
  )(fallback: Builder[T, C] ?=> Unit): WithFallback[A] = ... // Supports infix `capture(...) orElse exit(1)`
  def unsafeInline: Expr[A] = ... // Opt-out: inside a word or argument the shell may ignore the exit status
  def unsafeLastStatus: Capture[A] = ... // Opt-out: of a pipe only the last command counts (ES023)

// Result of Capture.orElse: define and := emit `name=$(...) || fallback` (SR-7)
final class WithFallback[+A <: Str] private[emitsh] (
    private[emitsh] val capture: Capture[A],
    private[emitsh] val fallback: List[Ast.Stmt],
)

// Pending runtime validation of a text as a canonical base-10 integer (FR-3, SR-10)
final class NumCheck private[emitsh] (
    private[emitsh] val source: Ast.Word,
    private[emitsh] val trim: Boolean,
):
  infix def orElse[T <: ShellTarget, C <: Capability](using
      Builder[T, C]
  )(fallback: Builder[T, C] ?=> Unit): CheckedNum = ...   // Must terminate (Stage 3)
  infix def orDefault[T <: ShellTarget, C <: Capability](using
      Builder[T, C]
  )(fallback: Builder[T, C] ?=> NumArg): CheckedNum = ...

// Result of NumCheck.orElse or NumCheck.orDefault: accepted by define and := for Var[Num]
final class CheckedNum private[emitsh] (
    private[emitsh] val source: Ast.Word,
    private[emitsh] val trim: Boolean,
    private[emitsh] val onInvalid: Ast.NumFallback,
)

// Covariant supertype for read-only parameter expansions (${v:-w}, ${1:-w}, ${#v}) (SR-2, FR-4)
sealed trait ParamRef[+A <: Str] extends Expr[A]:
  def name: String

// Read-only positional parameter ($1..$N) inside scripts and ShFn bodies (FR-2)
final class PositionalParam[+A <: Str] private[emitsh] (
    val index: Int,
    private[emitsh] val ownerScopeId: Option[ScopeId] = None, // Some = typed parameter of that ShFn
) extends ParamRef[A]:
  def name: String = index.toString

// Local initialized variable - INVARIANT in A, private constructor (SR-2, SR-3)
final class Var[A <: Str] private[emitsh] (
    val name: String,
    private[emitsh] val ownerScopeId: ScopeId,
) extends ParamRef[A]

// Explicit external environment variable - INVARIANT in A, valid in `unset` (SR-4, FR-16)
final class EnvVar[A <: Str] private[emitsh] (
    val name: String
) extends ParamRef[A]

// Bash 3.2+ typed indexed array - INVARIANT in A (FR-18)
final class ArrayVar[A <: Str] private[emitsh] (
    val name: String,
    private[emitsh] val ownerScopeId: ScopeId,
):
  def apply(index: NumArg)(using Builder[Bash32, Capability]): Expr[A] = ...
  def length(using Builder[Bash32, Capability]): Expr[Num] = ...
  def all(using Builder[Bash32, Capability]): Spread[A] = ...
  def append[V](items: V*)(using Elements[V, A], Builder[Bash32, Capability]): Unit = ... // Expr, Spread, literals
  def update[V](index: NumArg, value: V)(using WordOf[V, A], Builder[Bash32, Capability]): Unit = ...

// Multi-word expansion ("$@", "${arr[@]}") - NOT a subtype of Expr[A]! (SR-11)
sealed trait Spread[+A <: Str]

// Word-preserving forwarding of all positional arguments: "$@" (FR-2, SR-11)
val allArgs: Spread[Str] = ...
```

`Expr`, `Spread`, `Capture`, `WithFallback`, `NumCheck`, `CheckedNum`, `ArrayVar`,
and `AndOr` mix in `NoText`, whose
`toString` throws and names `str"..."`. Scala turns any value into a text, so
`s"--x=$v"` and `"--x=" + v` compile, and would otherwise write the address of a
Scala object into the script, another one at every run (`CR-6`).

**Local Authoring Union Types (Least Power - No Global `Conversion`s):**

```scala
type Arg     = Expr[Str] | String | Int
type WordArg = Arg | Spread[Str]
type NumArg  = Expr[Num] | Int
```

- Single-word slots (`define`, `:=`, `Cond`, `matchOn`, `str"..."`, redirection
  paths) accept `Expr[A]` / `Arg` / `NumArg` and **reject `Spread`** at compile
  time (`SR-11`).
- `define` and `:=` take their value through `Assignable[V, A]` evidence, which
  accepts `Expr[A]`, `Capture[A]`, `Capture[A] orElse ...`, `CheckedNum` (for
  `Var[Num]`), any `NumArg` for `Var[Num]`, and any `Arg` for `Var[Str]`. The
  last two are unions, so `if c then 5 else argCount` fits; they have lower
  priority, so an `Expr[Path]` still makes a `Var[Path]`. One method with evidence lets `@implicitNotFound` say what fits;
  overloads would report only that none does. A `NumCheck` without a fallback
  has a given that aborts with the advice to attach `orElse` or `orDefault`.
- The companions of `Capture`, `WithFallback`, `NumCheck`, and `CheckedNum` hold
  an `inline given Conversion[..., Expr[Nothing]]` whose body is
  `scala.compiletime.error`. It converts nothing: where one of them stands for a
  word, the author reads which two lines to write in place of a type mismatch.
- `parseNum(value: Expr[Str] | Capture[Str], trim: Boolean = false): NumCheck`
  is the only way from text to `Expr[Num]`, because Bash (also as `sh`) runs the
  commands in a text such as `n[$(id)]` when it calculates with it.
- `/` and `%` take `Int | Expr[NonZero]`. `unsafeNonZero(n: Expr[Num]):
  Expr[NonZero]` is the only way to a `NonZero`, and the author answers for a
  check before it: plain Bash does not stop at a division by zero, even under
  `set -e`, but skips the command and leaves a variable as it was.
- Multi-word slots (`cmd`, `ShFn` variadic calls, `forEach`, `setArgs`) accept
  `WordArg` or `Spread[A]`.

### 3.4 Typed Command Pipeline & Redirection Effects (`SR-6`, `FR-8`)

```scala
sealed trait AndOr[+A <: Str]:
  private[emitsh] def ast: Ast.AndOr
  // Never applicable: @implicitNotFound on PipeOfLists says to write `(ls | grep) && pwd`,
  // because Scala binds && tighter than | and reads `ls | grep && pwd` as `ls | (grep && pwd)`
  def |(next: AndOr[?])(using PipeOfLists): Nothing

sealed trait Pipeline[+A <: Str] extends AndOr[A]:
  def |[B <: Str](next: Pipeline[B]): Pipeline[B]

// Public redirection value for custom FDs 0..9 and compound statements (FR-8, FR-20).
final class RedirectSpec private[emitsh] (private[emitsh] val node: Ast.Redirect)

// Single simple command (Command, FnCall, ExternFnCall, ReadCmd); whole pipes redirect via group.
// `node` is any AST command that carries its own redirects (Ast.Redirectable, Section 4).
sealed trait SingleCmd[+A <: Str] extends Pipeline[A]:
  private[emitsh] def node: Ast.Pipeline & Ast.Redirectable
  def redirectStdout(path: Expr[Path]): SilencedCmd         // >  narrows to Silent (FR-8)
  def appendStdout(path: Expr[Path]): SilencedCmd           // >> narrows to Silent (FR-8)
  def redirectAllTo(path: Expr[Path], append: Boolean = false): SilencedCmd // >"$p" 2>&1
  def discardAll: SilencedCmd                               // >/dev/null 2>&1
  def stdoutToStderr: SilencedCmd                           // 1>&2 narrows to Silent (FR-8)
  def closeStdout: SilencedCmd                              // 1>&- narrows to Silent (FR-8)
  def stderrToStdout: MergedCmd                             // 2>&1 widens to Str (FR-8)
  def redirectStderr(path: Expr[Path]): SingleCmd[A]        // 2> preserves A
  def stdinFrom(path: Expr[Path]): SingleCmd[A]             // <  preserves A
  def redirectFd(r: RedirectSpec): MergedCmd                // custom FDs 0..9 widen to Str (FR-8)
  def hereDoc(hd: HereDoc): SingleCmd[A]                    // <<'EOF' / <<EOF preserves A
  def hereString(s: Arg)(using Builder[Bash32, Capability]): SingleCmd[A] // <<< (FR-20)
  def stdinFromProcess(p: AndOr[?])(using Builder[Bash32, Capability]): SingleCmd[A] // < <(p)
  def stdoutToProcess(p: AndOr[?])(using Builder[Bash32, Capability]): MergedCmd    // > >(p); what p prints comes out here

// FD 1 already redirected away from caller stdout: trailing 2>&1 (>file 2>&1) stays Silent.
final class SilencedCmd private[emitsh] (
    private[emitsh] val node: Ast.Pipeline & Ast.Redirectable
) extends Pipeline[Silent]:
  def redirectStdout(path: Expr[Path]): SilencedCmd
  def appendStdout(path: Expr[Path]): SilencedCmd
  def stdoutToStderr: SilencedCmd
  def closeStdout: SilencedCmd
  def stderrToStdout: SilencedCmd
  def redirectStderr(path: Expr[Path]): SilencedCmd
  def stdinFrom(path: Expr[Path]): SilencedCmd
  def redirectFd(r: RedirectSpec): MergedCmd
  def hereDoc(hd: HereDoc): SilencedCmd
  def hereString(s: Arg)(using Builder[Bash32, Capability]): SilencedCmd
  def stdinFromProcess(p: AndOr[?])(using Builder[Bash32, Capability]): SilencedCmd
  def stdoutToProcess(p: AndOr[?])(using Builder[Bash32, Capability]): MergedCmd

// FD 2 or a custom FD may alias caller stdout (2>&1): later >file stays Str, never Silent.
final class MergedCmd private[emitsh] (
    private[emitsh] val node: Ast.Pipeline & Ast.Redirectable
) extends Pipeline[Str]:
  def redirectStdout(path: Expr[Path]): MergedCmd
  def appendStdout(path: Expr[Path]): MergedCmd
  def stdoutToStderr: MergedCmd
  def closeStdout: MergedCmd
  def redirectStderr(path: Expr[Path]): MergedCmd
  def stdinFrom(path: Expr[Path]): MergedCmd
  def redirectFd(r: RedirectSpec): MergedCmd
  def hereDoc(hd: HereDoc): MergedCmd
  def hereString(s: Arg)(using Builder[Bash32, Capability]): MergedCmd
  def stdinFromProcess(p: AndOr[?])(using Builder[Bash32, Capability]): MergedCmd
  def stdoutToProcess(p: AndOr[?])(using Builder[Bash32, Capability]): MergedCmd

final class Command[+A <: Str] private[emitsh] (
    private[emitsh] val node: Ast.Pipeline.Cmd
) extends SingleCmd[A]:
  inline def withEnv(inline name: String, value: Arg): Command[A] // checkCommandEnvName validates `name`
```

A `Command` refuses, with an exception where it is built, what no quoting can
express:

- a literal program name that starts with `%`, which Bash takes for a job;
- a `withEnv` value that reads a name set earlier on the same command: `dash`,
  `busybox`, and `bash 5.2` read the new value, `bash 3.2.57` the old one;
- a `withEnv` value with a capture after an earlier name, because the captured
  programs would run with that name set, in every shell;
- a here-document that reads a name which `withEnv` sets on the same command, or
  `IFS` on `readLine`: `bash 3.2.57` expands it with the new value, and the other
  shells with the old one. A file name reads the old value in every shell;
- a capture in any redirection of a command with a `withEnv`, because
  `bash 3.2.57` runs the captured programs with that name set. `withEnv` exists on
  `Command` alone, so it always comes before the redirections;
- `withEnv` on `builtin`, for which `bash --posix` keeps the value.

`&&` and `||` preserve `Silent` via two focused extensions (`SR-6`):

```scala
extension (left: AndOr[Silent])
  @scala.annotation.targetName("silentAndThen")
  def &&[B <: Str](right: AndOr[B]): AndOr[B] = ...

extension [A <: Str](left: AndOr[A])
  def &&(right: AndOr[?]): AndOr[Str] = ...
  def ||(right: AndOr[?]): AndOr[Str] = ...
```

---

## 4. Core AST Model (`private[emitsh]`)

The AST is completely untyped with respect to phantom types (`Str`/`Path`/`Num`
are erased after typechecking) and stores explicit structural metadata for the
4-stage compiler:

```scala
package emitsh.ast

// Fresh per Script, ShFn, and child block (if/while/for/subshell/group);
// the definitions in the body of an FnDef say which of them Stage 2 hygiene renames.
final case class ScopeId(value: Long)

enum ArithExpr:
  case Lit(value: String)
  case VarRef(name: String, ownerScopeId: ScopeId)            // Always a local Var[Num]; EnvVar[Num] is refused
  case SpecialParam(symbol: String, ownerScopeId: Option[ScopeId]) // "#", "$", or ShFn Num param "1".."N"
  case Expand(part: ParamExpand | ArrayElem | ArrayLen | RawExpr) // (${#v}), (${v:-0}), (${arr[i]}), (${#arr[@]}), raw code
  case BinOp(left: ArithExpr, op: String, right: ArithExpr)

enum ParamOp:
  case Default(colon: Boolean, word: Word)                    // :- / -
  case Alt(word: Word)                                        // :+
  case OrFail(msg: Word)                                      // :? (exits shell on unset/empty)
  case AssignDefault(word: Word)                              // := (mutates target Var)
  case Strip(prefix: Boolean, longest: Boolean, pat: CasePattern) // #, ##, %, %%
  case Length                                                 // ${#v}

enum WordPart:
  case Lit(value: String)
  case AnsiC(rawEscaped: String)                              // Bash 3.2+ $'...' (FR-20)
  case VarRef(name: String, ownerScopeId: Option[ScopeId])    // Some = local Var, None = EnvVar
  case SpecialParam(symbol: String, ownerScopeId: Option[ScopeId]) // "0", "1".., "#", "$"; Some = typed param of that ShFn
  case ParamExpand(target: VarRef | SpecialParam, op: ParamOp) // FR-2/FR-4 (${v:-w}, ${1:-w}, ${#v})
  case ArrayElem(name: String, ownerScopeId: ScopeId, index: ArithExpr) // Bash 3.2+ ${arr[i]}; Bash runs the commands in a text index
  case ArrayLen(name: String, ownerScopeId: ScopeId)             // Bash 3.2+ ${#arr[@]}
  case BashSource0                                               // Bash 3.2+ ${BASH_SOURCE[0]}
  case Capture(andOr: AndOr, status: PipeStatus)              // $(...); Every, Last (unsafeLastStatus), Unasked (unsafeInline)
  case Arith(expr: ArithExpr)                                 // $((...))
  case FnName(fn: FnDef)                                      // ShFn.name: a text that links the function
  case RawExpr(snippet: String)                               // IR-3 opt-out

final case class Word(parts: List[WordPart])                  // Word.lit throws on a NUL and on half a surrogate pair

enum ArgItem:
  case Single(word: Word)
  case AllPositional                                          // "$@" (FR-2)
  case AllArray(name: String, ownerScopeId: ScopeId)          // ${arr[@]+"${arr[@]}"} (FR-18)

final case class Files(folder: Word, pattern: CasePattern)    // "${dir:?}"/*.log, the only item of its ForIn (FR-31)

enum Fd:
  case Stdin, Stdout, Stderr
  case Custom(num: Int)                                       // 0..9

enum Redirect:
  case ToFile(fd: Fd, path: Word, append: Boolean)
  case FromFile(fd: Fd, path: Word)
  case Dup(from: Fd, to: Fd, isInput: Boolean = false)        // >& or <& (FR-8)
  case Close(fd: Fd)
  case HereDoc(fd: Fd, delimiter: String, body: Either[String, Word])
  case HereString(fd: Fd, word: Word)                         // Bash 3.2+ <<<
  case ProcSubIn(fd: Fd, andOr: AndOr)                        // Bash 3.2+ < <(...)
  case ProcSubOut(fd: Fd, andOr: AndOr)                       // Bash 3.2+ > >(...)

// Shared by Cmd, ReadInto, CallFn and CallExternFn. `redirected` appends, because the shell applies
// redirects left to right (FR-8).
sealed trait Redirectable:
  this: Pipeline =>
  def redirects: List[Redirect]
  def redirected(next: Redirect): Pipeline & Redirectable

enum Pipeline:
  case Cmd(env: List[(String, Word)], program: Word, args: List[ArgItem], redirects: List[Redirect])
  case ReadInto(
      target: String,
      ownerScopeId: ScopeId,
      rawMode: Boolean,
      nulDelimited: Boolean,
      redirects: List[Redirect],
  )
  case CallFn(fn: FnDef, args: List[ArgItem], redirects: List[Redirect])
  case CallExternFn(name: String, args: List[ArgItem], redirects: List[Redirect])
  case Pipe(left: Pipeline, right: Pipeline)

enum AndOr:
  case Single(p: Pipeline)
  case And(left: AndOr, right: AndOr)
  case Or(left: AndOr, right: AndOr)

enum CasePattern:
  case Glob(pattern: String)                                  // * ? [...] kept active (FR-12)
  case Literal(value: String)                                 // fully quoted (FR-12)

enum Cond:
  case FileTest(flag: String, path: Word)                     // -d, -f, -e, -r, -w, -x, -s, -L
  case StrTest(flag: String, word: Word)                      // -z, -n
  case StrCmp(left: Word, eq: Boolean, right: Word)           // = / !=
  case NumCmp(left: Word, op: NumOp, right: Word)             // -eq, -ne, -lt, -le, -gt, -ge
  case Succeeds(andOr: AndOr)
  case BashGlobMatch(value: Word, pattern: CasePattern)       // [[ "$a" == pat ]]; Not renders !=
  case BashRegexMatch(value: Word, regex: WordPart.VarRef | WordPart.SpecialParam) // [[ "$a" =~ $re ]]
  case Not(inner: Cond)
  case And(left: Cond, right: Cond)
  case Or(left: Cond, right: Cond)

enum NumFallback:
  case Abort(body: List[Stmt])                                // orElse: must terminate (Stage 3)
  case Default(prelude: List[Stmt], value: Word)              // orDefault: a trusted number

enum AssignRhs:
  case WordRhs(word: Word, fallback: List[Stmt])
  case ParseNumRhs(source: Word, trim: Boolean, onInvalid: NumFallback)

enum Stmt:
  case Run(andOr: AndOr)
  case Assign(name: String, scopeId: ScopeId, value: AssignRhs, isNumber: Boolean)
  case Reassign(name: String, ownerScopeId: Option[ScopeId], value: AssignRhs) // None = EnvVar
  case SaveLastStatus(name: String, scopeId: ScopeId, isDecl: Boolean) // name=$? (FR-2)
  case ArrayDecl(name: String, scopeId: ScopeId, items: List[ArgItem], isNumber: Boolean)
  case ArrayAppend(name: String, ownerScopeId: ScopeId, items: List[ArgItem])
  case ArraySet(name: String, ownerScopeId: ScopeId, index: ArithExpr, value: Word)
  case ExportVar(name: String, ownerScopeId: Option[ScopeId]) // Always split from assignment (FR-16)
  case UnsetEnv(name: String)                                 // Restricted to EnvVar (FR-16)
  case If(branches: List[(Cond, List[Stmt])], elseBody: List[Stmt], redirects: List[Redirect])
  case While(cond: Cond, body: List[Stmt], redirects: List[Redirect])
  case Until(cond: Cond, body: List[Stmt], redirects: List[Redirect])
  case ForIn(varName: String, scopeId: ScopeId, items: List[ArgItem | Files], body: List[Stmt], redirects: List[Redirect], isNumber: Boolean)
  case Match(scrutinee: Word, branches: List[(List[CasePattern], List[Stmt])], redirects: List[Redirect])
  case Subshell(body: List[Stmt], redirects: List[Redirect])
  case Group(body: List[Stmt], redirects: List[Redirect])
  case Background(andOr: AndOr, pidVar: String, scopeId: ScopeId) // FR-14 & FR-2 safe $!
  case Wait(pids: List[Word])
  case Shift(count: Option[Word])
  case SetPositional(args: List[ArgItem])                     // set -- ... (FR-13)
  case ExecRedirects(redirects: List[Redirect])               // exec 3>&1 (FR-8)
  case Source(path: Word)                                     // . "$dir/lib.sh" (IR-2)
  case Trap(action: List[Stmt], signals: List[Signal])        // FR-15
  case ResetTrap(signals: List[Signal])                       // trap - SIGNAL
  case TempDir(prefix: String, name: String, scopeId: ScopeId) // FR-28 / AR-8
  case Break(levels: Option[Int])
  case Continue(levels: Option[Int])
  case Exit(code: Either[Int, Word])                          // Left = checked host Int (SR-9)
  case Return(code: Either[Int, Word])
  case RawSh(snippet: String, calls: List[WordPart])          // IR-3 opt-out; calls = FnName of what it calls
```

### Compilation Units (`AR-3`, `CR-5`)

```scala
final case class FnId(value: Long)

// Lazy body lets a recursive function reference itself before construction finishes and avoids cyclic equality overflow.
final class FnDef private[emitsh] (
    val id: FnId,
    val name: String,             // Already includes Namespace prefix if any
    val targetId: TargetId,
    val caps: CapSpec[?],
    val scopeId: ScopeId,
    val fixedArity: Int,          // Fixed params before variadic "$@" (AR-2)
    val takesMore: Boolean,       // Whether any number of texts may follow them
    val numParams: Set[Int],      // Which fixed params are a Num, refused on library export (AR-2)
    build: () => List[Stmt],
):
  lazy val body: List[Stmt] = build()      // Its variables and scopes come from ast.Tree.definitions
  def hasNumParam: Boolean = numParams.nonEmpty
  def capIds: Vector[String] = caps.ids

// Public unit handles (private[emitsh] constructors) re-exported by package emitsh.
sealed trait CompilationUnit[T <: ShellTarget, C <: Capability]:
  def targetId: TargetId
  def caps: CapSpec[?]
  def capIds: Vector[String] = caps.ids

final class Script[T <: ShellTarget, C <: Capability] private[emitsh] (
    val targetId: TargetId,
    val caps: CapSpec[?],
    private[emitsh] val rootScopeId: ScopeId,
    private[emitsh] val main: List[Stmt],
    private[emitsh] val extraFns: List[FnDef] = Nil, // Emitted when deadCodeElimination = Some(false) (CR-5)
) extends CompilationUnit[T, C]:
  def withExtraFns(fns: ShFn[T, C, ?, ?]*): Script[T, C] =
    new Script(targetId, caps, rootScopeId, main, extraFns ++ fns.map(_.fnDef))

final class Library[T <: ShellTarget, C <: Capability] private[emitsh] (
    val targetId: TargetId,
    val caps: CapSpec[?],
    private[emitsh] val exports: List[FnDef],        // Explicit AR-3 roots for Sourceable Library Mode
) extends CompilationUnit[T, C]
```

---

## 5. Public Authoring & Extension API

### 5.1 Explicit Target Entrypoints (`PR-1`, `PR-5`)

There is no bare `script:` entrypoint without a target. Authors always choose
their target explicitly:

```scala
// Standalone scripts
val posixLauncher: Script[Posix2017, Capability] =
  Target.Posix2017.script:
    val scriptDir = define("scriptDir", capture(dirname(scriptPath)) orElse exit(1))
    val baseDir = define("baseDir", capture(cd(scriptDir) && pwd()) orElse exit(1))
    run(cmd("claude", str"--add-dir=${baseDir / "sub"}", allArgs))

val withTemp: Script[Posix2017, Mktemp] =
  Target.Posix2017.withCaps(Caps.mktemp).script:
    val tmp = mktempDir("work")
    run(cmd("printf", "%s\n", tmp))

val bashTool: Script[Bash32, Capability] =
  Target.Bash32.script:
    val items = defineArray[Str]("items", "alpha", "beta gamma")
    run(cmd("printf", "%s\n", items.all))

// Sourceable library (emits only exported ShFns + transitive helpers, no shebang/set)
val myLib: Library[Posix2017, Capability] =
  Target.Posix2017.library(git.ensureClean, git.revParseHeadFn)
```

- A bare `inline def script(...)` stub exists solely to abort compilation via
  `scala.compiletime.error` with a `PR-1` message naming `Target.Posix2017` and
  `Target.Bash32`. Typing the body with `Builder[Nothing, Nothing]` satisfies
  all target and capability requirements via covariance so well-typed bodies
  report only `PR-1`, while type errors or unknown names in the body fail
  typechecking before `scala.compiletime.error` fires.
- A script is defined outside any other unit (`Outermost`, Section 3.1), so an
  operation can never reach the `Builder` of an enclosing script.
- `Target[T, C].library(exports: ShFn[T, C, ?, ?]*)` accepts only functions
  whose target and capability requirements are satisfied by `T` and `C` via
  contravariance (`PR-4`, `PR-5`) and whose parameters contain no `Num`
  (`AR-2`, `SR-10`, checked at compile time by `TypeMacro.checkLibraryExports`
  and in Stage 3 via `FnDef.hasNumParam`). Exporting a `Bash32` function or a
  function taking `Num` from a `Posix2017` library fails before execution.
- `Script[T, C].withExtraFns(fns: ShFn[T, C, ?, ?]*): Script[T, C]` attaches
  extra `ShFn`s (enforcing `PR-4` and `PR-5` via contravariance); they are
  emitted when `deadCodeElimination = Some(false)` (`CR-5`).

### 5.2 Contextual `Namespace` & `ShFn` Definitions (`AR-2`, `AR-5`)

`ShFn[-ReqT <: ShellTarget, -ReqC <: Capability, Args, +Out <: Str]` is
contravariant in `ReqT` and `ReqC`, so a stricter-target function is a subtype
of a wider-target one. Calling it requires `(using Builder[ReqT, ReqC])`,
enforcing `PR-4` and `PR-5` at every call site
and library export. Optional contextual `Namespace` (`AR-5`, defaulting to
`Namespace.none` via `object Namespace` companion implicit scope so
`import emitsh.*` suffices without `import emitsh.given`) prefixes function
names automatically without duplicating targets:

```scala
final class ShFn[-ReqT <: ShellTarget, -ReqC <: Capability, Args, +Out <: Str] private[emitsh] (
    private[emitsh] val fnDef: Ast.FnDef
) // apply, an extension for each shape of Args, requires (using Builder[ReqT, ReqC]) and returns SingleCmd[Out]

object git:
  given Namespace = Namespace("git") // Compile-time validated [A-Za-z_][A-Za-z0-9_]*

  // Library targets POSIX.1-2017 -> composes into POSIX.1-2017, Bash 3.2+, and Bash 4.4+
  val ensureClean: ShFn[Posix2017, Capability, Unit, Silent] =
    Target.Posix2017.shFn0[Silent]("ensure_clean"):
      when(!succeeds(cmd("git", "diff", "--quiet"))):
        run(printf("%s\n", "Working tree is dirty").stdoutToStderr)
        exit(1)

// Unnamespaced helper for a local script (uses Namespace.none)
val resolveDir = Target.Posix2017.shFn1[Path, Path]("resolve_dir"): inputPath =>
  val dir = define("dir", capture(dirname(inputPath)) orElse exit(1))
  run(cd(dir) && pwd())
```

- `Target[T, C].shFn0`..`shFn3`, `shFnVarargs`, `shFnVarargs1`, and
  `shFnVarargs2` validate `Out` with
  `TypeMacro.checkClaimable[Out]` (refusing `Num`) and bind typed `$1..$N` (and
  `allArgs: Spread[Str]`) inside a lazy `FnDef` (recording `numParams` and
  supporting `lazy val` recursion). `Args` is `Unit`, a tuple of up to three
  types, or `AndMore[Fixed]`, a top-level type, because Scala finds no `apply` for a
  written type that names a member of the companion. Fixed `Num` parameters are allowed for
  `emitsh` callers and refused on `Target.library` export (`AR-2`). Variadic functions with `N > 0` fixed parameters bind `$1..$N` to
  hygienic locals (`_${fnName}_1`) and emit `shift N` before the body so `allArgs` forwards only
  the variadic tail (`AR-2`).
- A body is evaluated when a unit that calls the function is compiled, and once.
  A function is defined outside any other unit or body (`Outermost`), as a
  script is.
- A typed parameter is `$1`, so it knows its function, and Stage 3 refuses it
  elsewhere (`CrossScopeVarLeak`). For the same reason `arg(i)` beyond the
  parameters, `argCount`, and `allArgs` are refused in a function without them:
  they would look like the arguments of the script. `shift`, `setArgs`, and
  `cmd("shift")` are refused where they would move a typed parameter
  (`InvalidControlFlow`), because any text could take the place of a `Num`.
- `ShFn.name` is an `Expr[Str]` and no text of Scala, so a word that holds it brings
  the function into the unit: `cmd("trap", cleanup.name, "EXIT")`. A function with a
  `Num` parameter is refused there (`ExportedNumParam`), because the command could
  call it with any text.
- `Target[T, C].externShFn0..N` and `externShFnVarargs` (`IR-2`) validate `Out`
  with `TypeMacro.checkClaimable[Out]` (refusing `Num`) and construct a
  distinct `ExternShFn[-ReqT, -ReqC, Args, +Out]` backed by
  `Ast.Pipeline.CallExternFn`. It ignores `Namespace` (keeping legacy names
  exact), cannot be passed to `Target.library`, and returns `SingleCmd[Out]`
  when called with `(using Builder[ReqT, ReqC])`. A missing function fails with
  status 127 in every shell, also in a condition, where that counts as "no".
- `source(file: Expr[Path])` (`IR-2`) writes a slash into every path, because the
  shell looks for a name without one in `PATH`: `path("lib.sh")` becomes
  `./lib.sh`, which also takes the option from a leading dash. A lone variable or
  argument is asked when the script runs (Section 7.4). A path that is empty or
  ends with a slash is refused (`dash` and `busybox` read a folder as an empty
  file), and so is any other word whose folder is not written.
- Every `emitsh.bash32.*` constructor (`defineArray`, `ansiC`, `bashSource0`,
  `matchesGlob`, `matchesRegex`, `readNul`, `whileReadNul`, `hereString`,
  `procSubIn`, `procSubOut`) requires `(using Builder[Bash32, Capability])` so
  `scalac` rejects Bash 3.2+ expressions and conditions in `POSIX.1-2017`
  blocks (`PR-3`).

### 5.3 Safe Public Extension Factories (`AR-6`, `FR-29`)

External libraries (`emitsh-git`, `emitsh-ip`, `emitsh-claude`) live in
their own repositories and use `emitsh.ext.*`:

```scala
package emitsh.ext

inline def typedCmd[A <: Str](program: String | Expr[Path], args: WordArg*): Command[A] =
  checkedTypedCmd(TypeMacro.checkClaimable[A]("typedCmd"), program, args*)
def silentCmd(program: String, args: WordArg*): Command[Silent]
def silentCmd(program: Expr[Path], args: WordArg*): Command[Silent]

// Validator macro requires a concrete open user subtype of Str (AR-6)
inline def typedLit[A <: Str](value: String): Expr[A] = ...

// Declare a custom host utility capability with optional startup probe (FR-29)
inline def declareCapability[C <: Capability](
    inline id: String,
    startupCheck: Option[AndOr[?]] = None,
): CapSpec[C] = ...
```

Direct `cmd(...)` calls remain an untyped escape hatch and do not enforce
capability declarations; capability gating applies to typed wrappers (`NFR-5`).
The stdout type of `typedCmd` is the author's unverified claim, except that
`TypeMacro.checkClaimable[A]` rejects `Num`, a missing type (inferred as
`Nothing`, which is also `<: Silent` and would break `SR-6`), and abstract type
parameters, so a generic helper that forwards its own must be `inline`. One
method takes both kinds of program, because an overloaded call with a refused
type would report the overloads in place of the reason.

### 5.4 Explicit Opt-Outs (`IR-3`, `FR-30`)

- `unsafeRawSh(snippet: String, calls: ShFn[?, ?, ?, ?]*)(using Builder[Posix2017, Capability]): Unit`
  and `unsafeRawExpr[A <: Str](snippet: String): Expr[A]` emit raw target code
  accompanied by `# emitsh:raw` by default (configurable in `CompileConfig`).
  Raw snippets bypass `PR-3` target-boundary checks by construction (`IR-3`,
  `NFR-5`). `calls` names the functions of the unit that only the raw code calls,
  so that Stage 1 links them.
- `ast.RawShell` reads a snippet as far as is needed to know that it ends where it
  seems to end. An open quote, here-document, `$(`, `if`, or `{`, a backslash at the
  end, or a `fi` too many would take in the lines after it, and throws when the
  script is built; so does a snippet without a command. A raw expression must be a
  part of one word: an unquoted blank or operator, and a `#` at its start, are
  refused. It cannot stand in a here-document or in the word of a parameter
  expansion, where quotes mean something else.
- The shells of the targets do not agree on where every text ends: `$'a\'b'` is over
  in Bash and open in dash, and a joined line can hide the end of a here-document.
  `RawShell` fails closed: what it cannot read with certainty for all of them is
  refused, and the message says how to write it more simply. Code that needs such
  forms belongs in a file, for `source`.
- `RawShell` also lists the simple commands, assignments, and function definitions
  that it sees, for the checks of Section 7.3. An `alias` is refused, because it
  changes the lines that come after it. What `eval` or a sourced file hides from
  these checks is a limit (`docs/refusals.md`).
- `unsafeRawExpr[Num]` is allowed, because nothing about raw code is checked and its
  name says so. The type must be written out: a missing one would be `Nothing`,
  which fits every place.
- `readLine(v: Var[Str]): SingleCmd[Silent]` emits `IFS= read -r v` by default,
  `readLineRaw(v: Var[Str]): SingleCmd[Silent]` opts out to `read v` (`FR-30`),
  and `readNul(v: Var[Str])(using Builder[Bash32, Capability]): SingleCmd[Silent]`
  emits `IFS= read -r -d '' v` (`FR-21`). All three require an existing `Var[Str]`
  and work inside `loopWhile(succeeds(...))` under `set -e` (pipeline use is
  rejected in Stage 3; see Section 7.3). Statement helpers `defineRead("line")` /
  `defineReadRaw` / `defineReadNul` (returning `Var[Str]`) and
  `whileRead("line", redirects*) { line => ... }` / `whileReadRaw` /
  `whileReadNul` lower to a pre-initialized `Stmt.Assign(..., Lit(""))` before
  the read or `Stmt.While` loop, so Bash 3.2+ functions emit `local line` once
  before the loop (`SR-3`, `FR-22`). `read` fails at a last line without a newline
  although it has read it, so `whileRead` and `whileReadRaw` emit
  `while IFS= read -r line || [ -n "$line" ]; do`, and `defineRead*` emits
  `IFS= read -r line || [ -n "$line" ]`, which fails only where there is no line.
  At the end of the input every shell empties the variable, so the loop ends
  whatever the body gave it. `readLine` is the bare `read`: its author sees the
  status, and the variable holds the line. When the input cannot be read at all,
  Bash prints an error and keeps the old text, so a loop whose body closes its own
  input does not end there.
  `defineReadNul` and `whileReadNul` take a last record without a NUL in the same way.

- `Capture[A].unsafeInline: Expr[A]` opts out of `SR-7` to embed `$(...)` inside
  a word, argument, or nested capture; the output stays quoted and
  target-checked, but its exit status may be ignored by the shell. That covers a
  pipe in it, so it needs no `unsafeLastStatus`.
- `Capture[A].unsafeLastStatus: Capture[A]` opts out of `HiddenPipeFailure`
  (Section 7.3): of a pipe in the capture only the last command counts.
- `unsafeNonZero(n: Expr[Num]): Expr[NonZero]` opts out of the divisor rule of
  `FR-3` after a check by the author. It writes nothing into the script.

### 5.5 Core Builtins & Remaining DSL Surface (`AR-7`, `FR-4`, `FR-10`–`FR-16`, `FR-28`)

- **Core builtins (`AR-7`, `SR-10`):** `cd(p: Expr[Path]): Command[Silent]`
  (emits `CDPATH='' cd --`), `pwd(): Command[Path]` (emits `pwd -P`), `trueCmd`,
  `falseCmd`, `commandCheck(name)` (refuses a path, where `command -v` in `dash`
  and `busybox` finds any file or directory), `dirname(p): Command[Path]` and
  `basename(p): Command[Str]` (both emit `--`), and `printf` / `echo` (output
  helpers lower to `printf`, never shell `echo`).
- **Portable temp directory (`FR-28`):** `mktempDir(prefix: String)(using
  Builder[Posix2017, Mktemp]): Var[Path]` takes a `prefix` of ASCII letters,
  digits, `.`, `_` and `-`, because Stage 4 writes it into a `case` pattern as
  well, and emits one `Stmt.TempDir`. The variable is `tmp_<prefix>`, with `_`
  for each `.` and `-`. One node, and not an assignment with a separate mark, so
  that Stage 4 can remember the folder in the very command that makes it: a
  signal between two commands would leave the folder behind.
- **Parameter expansions (`FR-4`, `SR-7`):** Read-only methods on `ParamRef[+A]`
  (`orDefault`, `orDefaultUnset`, `orFail` preserving `A`; `alt`, `stripPrefix`,
  `stripLongestPrefix`, `stripSuffix`, `stripLongestSuffix` returning
  `Expr[Str]`, so an empty text or leading zeros cannot pass for a `Num`;
  `length` returning `Expr[Num]`; the name `orElse` stays exclusive to
  `Capture[A]` and `NumCheck` per `SR-7`) plus type-safe `assignDefault` on
  invariant `Var[A]` and `EnvVar[A]`. The word of a method that keeps `A` needs
  `WordOf[V, A]` evidence, which has no given for a `Capture`: the shell ignores
  one that fails there. A pattern is a `Pattern`, made by `glob` or `lit`.
  `glob` refuses, when the script is built, what the shells read differently:
  `[^...]`, a `[` without its `]`, and collating symbols or unknown classes.
- **Exit status (`FR-2`):** `defineLastStatus("name"): Var[Num]` and
  `saveLastStatus(v: Var[Num])` are statements, because every command overwrites
  `$?` and an `Expr` is evaluated where it is used. `lastStatus` exists only to
  abort with that advice. In the fallback of `parseNum`, `$?` is `0`: the
  assignments before the check have replaced the status of a failed capture.
- **Conditions (`FR-10`, `SR-8`):** `isDir`, `isFile`, `exists`, `isReadable`,
  `isWritable`, `isExecutable`, `isNonEmptyFile`, `isSymlink`, `isEmpty`,
  `nonEmpty`, `===` and `!==` (`-eq` and `-ne` when both sides are numbers),
  `<`, `<=`, `>`, `>=` on numbers, and `succeeds(andOr)`, joined by `&&`, `||`, `!`.
  Conversions that never compile explain a `Boolean` and an `AndOr` in the place
  of a `Cond`. Scala reads `!==` as an assignment operator, after `&&` and `||`,
  so beside them it needs parentheses; without them the types never fit.
- **Control flow, compound redirects & env (`FR-8`, `FR-10`–`FR-16`, `FR-20`, `FR-31`):**
  `when(...).elif(...).otherwise(...)`, `loopWhile`, `loopUntil`, `forEach`, `forEachFile`,
  `matchOn(x)(caseOf(glob("-*"), lit("*")) { ... })` (raw tuples are forbidden
  because a context-function body inside a Scala tuple literal evaluates eagerly
  in the enclosing block and silently emits empty arms), `subshell`, `group`,
  and `execRedirects` accept `RedirectSpec` values (files, heredocs, custom FDs
  `0..9`, and `Bash32`-gated `hereString`, `procSubIn`, `procSubOut` for
  `done < <(...)` loops); `breakLoop`, `continueLoop`; `shift`, `setArgs`;
  `background("job", andOr)` returning a typed `Var[Num]` PID handle (`FR-2`),
  `waitFor`; `onTrap(first, more*)(body)` / `resetTrap` for `Signal` (`EXIT`, `INT`, `TERM`,
  `HUP`, `QUIT`); `EnvVar.:=`, `exportVar` (on `EnvVar[A]` and script-level
  `Var[A]`), `unsetEnv(e: EnvVar[A])`, `exit`, `returnCode`. The redirections of
  a compound statement stand in its first parameter list, and those of `forEach`
  among the items: `Items[V, A]` evidence gives the variable the type that all
  items share. `elif` and `otherwise` replace the last statement of the block,
  and throw if another one was written after the `when`. A condition is a by-name
  parameter, so that `Builder.ask` can throw for a statement written in it, as in
  `loopWhile(define(...) !== "ready")`: it would run once, before the loop. A loop
  throws if it goes on while a `readLine` with an input of its own gets a line,
  because the shell opens that input again at every turn; `loopUntil` may wait
  for a file that way. `Redirect` holds the
  constructors of `RedirectSpec`.
- **Loops over files (`FR-31`):** `forEachFile("file", dir, glob("*.log")) { file => ... }`
  gives a `Var[Path]`. It builds a `ForIn` whose one item is a `Files`, so every check
  and pass that knows a loop knows this one, and a `Files` cannot stand among the
  arguments of a command, where nothing would leave out an unmatched pattern. The
  constructor throws for a pattern with a slash or without a wildcard. With an empty
  folder, `""/*` would be the files of `/`. So a folder that starts with a variable or an
  argument becomes `${dir:?}` there, an `OrFail` that the later stages know, a default is
  treated in the same way, and a start whose emptiness no shell can be asked about (a
  capture, an array element, a `RawExpr`) throws. A run of `*` in the pattern becomes one,
  because Bash goes into subfolders for `**` when `globstar` is on.
- **Here-documents (`FR-9`):** the constructors refuse what `bash 3.2.57` reads
  differently from the other shells, and advise a variable, whose value no shell
  looks into: `U+0001` in the text of an expanded one, a double quote in a default
  or message inside it, and in a capture any quote, parenthesis, backtick, or
  backslash in the text, because that shell searches for the end of `$(...)`
  without knowing here-documents.

---

## 6. Compile-Time Guardrails (Validator Macros Only)

Every macro in `emitsh-core` lives in `emitsh.macros`, inspects only literal
arguments or a single type argument, and either aborts compilation with an
actionable remediation hint or returns an `opaque` validated token (avoiding
`@publicInBinary`, which Scala 3.3 LTS lacks) that carries the validated
expression:

```scala
opaque type Checked[Rule, V] = V // e.g. Checked[IdentMacro.VarName, String]; invariant in Rule

object Checked:
  private[macros] def certify[Rule, V](value: Expr[V]): Expr[Checked[Rule, V]]
  extension [Rule, V](checked: Checked[Rule, V])
    private[emitsh] def proven: V // Throws on null
```

`proven` is the only way from a token to its value, and it refuses `null`,
because a self-referential `val t: Checked[...] = t` typechecks without any
macro having run. No consumer can therefore use a value and forget the check.
`Rule` names the type a proof is about where there is one (`CapId[C]`,
`CustomStr[A]`), so a token for one type cannot serve another.

| Macro | Call Sites | Compile-Time Rule Enforced | Req ID |
| :--- | :--- | :--- | :--- |
| `IdentMacro.checkVarName[T]` | `define`, `defineArray`, `forEach`, `forEachFile`, `defineRead*`, `defineLastStatus` | Literal matching `[A-Za-z_][A-Za-z0-9_]*`; reserves `_emitsh_*`; rejects `PPID`, `UID`, `EUID`, `BASH_VERSINFO`, `BASHOPTS`, and `SHELLOPTS` on both `POSIX.1-2017` and `Bash 3.2+` (none are read-only in `dash`/`busybox`, five are read-only in `bash 3.2.57` including `--posix`, all six are read-only in `bash 5.2`, and `BASH_VERSION`/`SHLVL`/`IFS` remain writable across those shells; refusing all six protects `macOS sh`/`bash --posix` and Bash composition). Also rejects names the shell sets for its own use, on which a script's assignment cannot be relied: `_`, `OPTIND`, `PWD`, `OLDPWD`, `RANDOM`, `SRANDOM`, `SECONDS`, `LINENO`, `LINES`, `COLUMNS`, `EPOCHSECONDS`, `EPOCHREALTIME`, `HISTCMD`, `BASHPID`, `BASH_COMMAND`, `BASH_SUBSHELL`, `BASH_REMATCH`, `BASH_SOURCE`, `BASH_LINENO`, `BASH_ARGC`, `BASH_ARGV`, `FUNCNAME`, `GROUPS`, `DIRSTACK`, and `PIPESTATUS`. | `SR-5` |
| `IdentMacro.checkEnvVarName` | `envVar` | Literal matching `[A-Za-z_][A-Za-z0-9_]*`; reserves `_emitsh_*`. Read-only shell variables stay readable. | `SR-4`, `SR-5` |
| `IdentMacro.checkCommandEnvName` | `withEnv` | Literal matching `[A-Za-z_][A-Za-z0-9_]*`; reserves `_emitsh_*`; rejects only what `NAME=value cmd` cannot do in every shell of the targets: the six read-only names above, on which Bash fails, and `_`, `BASH_ARGC`, `BASH_ARGV`, `BASH_LINENO`, `BASH_SOURCE`, `FUNCNAME`, and `GROUPS`, whose value Bash does not pass to the command. `PWD`, `IFS`, `RANDOM`, and the like are legal, because the value is for the command and not for the script. | `SR-5`, `FR-6` |
| `IdentMacro.checkFnName[T]` | `shFn*`, `externShFn*` | Literal matching `[A-Za-z_][A-Za-z0-9_]*`; reserves `_emitsh_*`; rejects shell reserved words (`if`, `then`, `else`, `elif`, `fi`, `do`, `done`, `case`, `esac`, `while`, `until`, `for`, `in`, `function`, `select`, `time`, `[[`, `]]`, and `coproc`, reserved since Bash 4.0), POSIX special builtins (`break`, `continue`, `eval`, `exec`, `exit`, `export`, `readonly`, `return`, `set`, `shift`, `times`, `trap`, `unset`, `:`, `.`), Bash declaration builtins (`local`, `declare`, `typeset`), and `source`, which `bash --posix` runs instead of a function. Rejects `emitsh` and `emitsh_*`, whose hygienic locals (`_${fnName}_${varName}`) would start with `_emitsh_`. Rejects every command that `emitsh` writes into scripts (`cd`, `printf`, `pwd`, `mktemp`, and the rest of `ast.OwnCommand`), because the function would run in its place; the DSL and the renderer take the names of commands from that `enum` only. The name is judged without its `Namespace`. Rejects `command_not_found_handle`, which Bash 4.0+ calls for every command that it does not find; Stage 3 checks it again with the `Namespace`. | `SR-5` |
| `IdentMacro.checkNamespace` | `Namespace(prefix)` | Literal matching `[A-Za-z_][A-Za-z0-9_]*`; reserves `_emitsh_*`, and rejects `_emitsh`, `emitsh`, and `emitsh_*`, which would put a function or its hygienic locals under `_emitsh_*`. | `SR-5`, `AR-5` |
| `IdentMacro.checkCapId` | `declareCapability[C]` | Literal `id` matching `[a-z0-9][a-z0-9._-]*` (clean, greppable header token); rejects the ids of core capabilities (`mktemp`), pointing to `Caps`; rejects `C =:= Capability`, `C <:< Mktemp`, and any `C` that is not one concrete type (same rule as `checkCustomStr`), so external libraries cannot forge core capability types, directly or through a generic helper. | `PR-2`, `FR-29` |
| `LiteralMacro.checkExitCode` | `exit(code: Int)`, `returnCode(code: Int)` | When `code` is a compile-time literal, enforces `0 <= code <= 255`. (Non-literal runtime `Int` values are stored in `Left(code)` and validated in Stage 3.) | `SR-9` |
| `LiteralMacro.checkDivisor` | `/` and `%` | Accepts a static type `<:< Int \| Expr[NonZero]`. Rejects a compile-time literal `0`, and any other `Expr[Num]` with the advice to check it and write `unsafeNonZero(n)`. Non-literal host `Int` values are checked in Stage 3 (`DivisionByZero`). | `SR-9`, `FR-3` |
| `LiteralMacro.checkHereDoc` | `hereDocLiteral(delim, body)`, `hereDocExpanded(delim, expr)` | Requires a literal `delim` matching `[A-Za-z_][A-Za-z0-9_]*`, and for literal bodies rejects standalone `delim` lines (split at newlines only, as the shell does). Non-literal bodies are checked in Stage 3. | `SR-9`, `FR-9` |
| `LiteralMacro.checkAnsiC` | `ansiC(escaped)` | Validates literal `$'...'` escape sequences and rejects NUL escapes (`\0`, `\400`, `\x00`, `\c@`) that shell words cannot hold. Accepts only escapes that `bash 3.2.57` and `bash 5.2` read alike: rejects every `\u` and `\U` (Bash 4.2+, left as literal text by `bash 3.2.57`), `\c?`, `\c\`, and unknown escapes. | `FR-20` |
| `TypeMacro.checkCustomStr[A](value)` | `typedLit[A](value)` | Inspects `TypeRepr.of[A].dealias`: requires a concrete class, trait, or external opaque type `<:< Str` that is not `=:= Str` and not `<:< Num`, `Path`, or `Silent`, rejecting abstract type parameters, type members, unions, intersections, singleton types (`x.type`, `this.type`, whose value may have further types), `Nothing`, and `Any`. Opaque types are judged by their definition, because their defining scope can convert between the two (`opaque type Fake <: Str = Num`); inside that scope an `opaque type Tag <: Str = Str` is `Str` and is rejected. | `SR-1`, `AR-6` |
| `TypeMacro.checkClaimable[A]` | `typedCmd`, `shFn*` (`Out`), `externShFn*` (`Out`) | Requires one concrete type by the same rule as `checkCustomStr` (rejecting `Nothing`, abstract types, unions, intersections, and singletons, and judging opaque types by their definition) and refuses any type `<:< Num`. Allows `Str`, `Path`, `Silent`, and concrete user-defined `Str` subtypes. The token names `A`, so a proof for `Str` does not serve `Num`. | `SR-10`, `AR-2`, `AR-6`, `IR-2` |
| `TypeMacro.checkRaw[A]` | `unsafeRawExpr` | As `checkClaimable`, but allows `Num` and refuses `Silent`. | `IR-3` |
| `TypeMacro.checkReadable[A]` | `arg`, `envVar` | As `checkClaimable`, and refuses `Silent` too, which no value from outside can be. | `SR-4`, `SR-10`, `FR-2` |
| `TypeMacro.kindOf[A]` | `define`, `forEach` | Refuses nothing. Records whether `A` is `<:< Num`, judging an opaque type by its definition; a type that is not one concrete type counts as a number. | `SR-10` |
| `TypeMacro.checkLibraryExports` | `Target.library` | Inspects each argument's `ShFn` `Args` type and rejects any exported function that has a `Num` parameter, advising the author to accept `Str` and validate with `parseNum`. Stage 3 (`ExportedNumParam`) backs this up for splatted sequences. | `AR-2`, `SR-10` |

---

## 7. Four-Stage Non-Short-Circuiting Compiler Pipeline

### 7.1 Public Entrypoint & Zero-Dependency Error Model (`CR-1`, `CR-2`)

```scala
package emitsh.compiler

final case class Nel[+A](head: A, tail: List[A]):
  def toList: List[A] = head :: tail

enum ErrorCode(val id: String):
  case DuplicateFnName         extends ErrorCode("ES001")
  case HeredocCollision        extends ErrorCode("ES002")
  case UnreachableStmt         extends ErrorCode("ES003")
  case InvalidControlFlow      extends ErrorCode("ES004")
  case RecursivePosixLocals    extends ErrorCode("ES005")
  case HygieneCollision        extends ErrorCode("ES006")
  case CrossScopeVarLeak       extends ErrorCode("ES007")
  case InvalidExitCode         extends ErrorCode("ES008")
  case TrapConflict            extends ErrorCode("ES009")
  case TargetBoundaryViolation extends ErrorCode("ES010")
  case SplitLocalViolation     extends ErrorCode("ES011")
  case TempDirWithoutCleanup   extends ErrorCode("ES012")
  case UnusedPureVar           extends ErrorCode("ES013")
  case DuplicateLocalVar       extends ErrorCode("ES014")
  case RepeatedPosixTempDir    extends ErrorCode("ES015")
  case SubshellTempDir         extends ErrorCode("ES016")
  case ReadInPipeline          extends ErrorCode("ES017")
  case InvalidRedirectFd       extends ErrorCode("ES018")
  case DivisionByZero          extends ErrorCode("ES019")
  case NonTerminatingFallback  extends ErrorCode("ES020")
  case ExportedNumParam        extends ErrorCode("ES021")
  case UncheckedNumRead        extends ErrorCode("ES022")
  case HiddenPipeFailure       extends ErrorCode("ES023")

enum AuditRule(val code: ErrorCode):
  case TempDirWithoutCleanup extends AuditRule(ErrorCode.TempDirWithoutCleanup)

final case class ScriptError(
    code: ErrorCode,
    message: String,
    context: String,    // e.g. "fn:resolve_dir", "script:main", "var:tmpDir"
    hint: String,       // Concrete remediation for humans and coding agents
)

object EmitSh:
  def compile[T <: ShellTarget, C <: Capability](
      unit: CompilationUnit[T, C],
      config: CompileConfig = CompileConfig.default,
  ): Either[Nel[ScriptError], String]
```

Internally, `EmitSh.compile` allocates one local `val errors = ListBuffer.empty[ScriptError]`
and passes it through Stages 1 and 3 **without short-circuiting** (`CR-1`,
`CR-2`); Stage 2 refuses nothing. Stage 4 (`Render`) runs only if
`errors.isEmpty`. Lists of commands
render in a loop; an expression nested so deeply that a stage overflows the stack
throws an exception that says to split it with `define`:

```text
CompilationUnit[T, C] + CompileConfig
  │
  ▼  Stage 1: Link & Hoist (Link.scala)
     - Discover ShFn graph transitively from AR-3 roots (main, library exports,
       Script.extraFns when deadCodeElimination = Some(false) per CR-5, plus
       active CapEntry.startupCheck trees when emitCapabilityGuard = true)
     - Deduplicate FnDefs by FnId, or by matching (targetId, capIds, parameters)
       and cycle-safe structural equality under an owned-ScopeId bijection
       (preserving external ScopeIds so SR-3 leaks are never erased)
     - Record DuplicateFnName on conflicting bodies (keep first to continue analysis),
       and on a `def` that calls itself, which makes a new function at every call
       (of the functions below a repeated name, one per name and depth is followed)
     - Topological sort (helpers before callers; deterministic lexical tie-break & cycle order)
  │
  ▼  Stage 2: Hygiene (Transform.scala)
     - POSIX.1-2017 fns (even inside Bash scripts): prefix locals as _${fnName}_${varName} (AR-4)
     - Bash 3.2+ fns: keep the names; Stage 4 splits `local` for them (FR-22)
     - List the TempDir nodes in the order in which the script makes the folders (AR-8);
       Stage 4 writes the cleanup and its traps from that list
  │
  ▼  Between Stages 2 and 3: DCE Planning (UnusedVars.of)
     - List unused side-effect-free Assigns with zero reads or writes
       (Reassign/ReadInto/ExportVar) and no Capture/RawExpr/
       AssignDefault/OrFail; nothing is left out yet, so Stage 3 checks them too
  │
  ▼  Stage 3: Static Verification & Audits (Verify.scala)
     - Accumulate ALL CR-3 invariants + SR-2 duplicate local check + SR-3 cross-scope check
       + SR-9 runtime int check + AR-8 trap conflict check + CR-4 audits into `errors`
  │
  ├── errors.nonEmpty ──► Left(Nel(errors.head, errors.tail.toList))
  │
  ▼  errors.isEmpty ──► DCE (UnusedVars.without): leave out the listed Assigns
  │
  ▼  Stage 4: Target Renderer (Render.scala, Startup.scala)
     - Emit header (shebang, PR-2 contract comment, protective `set`, optional guards)
     - Render hoisted functions, cleanup helper, and main body deterministically (CR-6)
  │
  ▼  Right(renderedShell: String)
```

### 7.2 Stage 2 Details: Hygiene & Trap Composition (`AR-4`, `AR-8`, `FR-28`)

1. **Variable Hygiene (`AR-4`):**
   - Every `FnDef` with `targetId == Posix2017` (including POSIX library
     functions imported into a `Bash 3.2+` script) rewrites every
     `WordPart.VarRef`, `ArithExpr.VarRef`, `ParamExpand` target and `ParamOp`
     operand, `Assign`, `Reassign`, `SaveLastStatus`, `ForIn`, `ReadInto`, `Background.pidVar`,
     and `TempDir` whose `ownerScopeId` is one of the function from `v`
     to `_${fn.name}_${v}`. `ExportVar` is rewritten as well, but exporting a
     `Posix2017` function-local `Var` is rejected in Stage 3 (`HygieneCollision`)
     so no script exports a mangled `_fn_VAR` name.
   - Every `FnDef` with `targetId == Bash32` retains clean local names. That its
     variables are local is a property of the function (`Transform.hasLocal`) and no
     flag of each statement, so no statement can lack it. Stage 4 emits `local v` (or
     `local -a arr`) on its own line before each `Assign`, `ArrayDecl`, `ForIn`,
     `Background`, and `TempDir` (never `local v=$(cmd)`, guaranteeing `FR-22` /
     SC2155 safety). `SaveLastStatus` with `isDecl = true` renders as `local v=$?` on
     one line, because a `local v` before it would set `$?` to `0` (`FR-22`).
     The `local i` of a `ForIn` whose body starts with `$?` stands at the start of the
     function for the same reason. A function that also begins with the status of the
     command before its call is refused then (`SplitLocalViolation`): that `local` would
     lose it.
     `ReadInto` declares nothing, because `defineRead*` and `whileRead*` declare via a
     preceding `Assign`.
   - Bash looks for a name in the running function, then in its callers. A local
     that a called function, a trap, or a program that gets an exported variable
     would find in place of the one meant is refused in Stage 3 (`HygieneCollision`).
   - `AssignRhs.ParseNumRhs` participates in both passes: POSIX.1-2017 functions
     prefix the target variable and any owned `VarRef` inside `source` and
     `onInvalid`, and Bash 3.2+ functions emit `local v` before the assignment of
     `source`. DCE treats it as effectful and never drops it.
2. **Trap Composition (`AR-8`, `FR-28`):**
   - `mktempDir(prefix)` always emits `mktemp -d "${TMPDIR:-/tmp}/${prefix}.XXXXXX"`
     (`FR-28`, never bare `mktemp -d`, `-t`, `--suffix`, or non-trailing `X`
     runs) after hygiene has renamed variables.
   - In **Standalone Mode**, if one or more `TempDir` nodes exist, the script
     remembers each folder in a variable of its own, `_emitsh_tmp_<n>`, apart from
     the one of the author, who may give that another value. `mktemp` assigns it
     directly, and the next command puts `$PWD` in front of a relative path, from a
     relative `TMPDIR`, because the script may `cd` before it ends. A signal between
     the two still finds the folder, since nothing has left the current one. The same
     command ends the script with status 1 if `mktemp` has succeeded with an answer
     that the cleanup would not remove, such as none: the script would write its
     files somewhere else. Then:
     - On `POSIX.1-2017`: pre-initialize each `_emitsh_tmp_<n>` to `''` at startup
       (preventing `set -u` failure if `INT` fires early) and synthesize
       `_emitsh_cleanup()`, which removes them in **reverse order**, each with
       `case $_v in */prefix.??????) rm -rf -- "$_v" || : ;; esac`. A value that
       is empty, or not of the form that `mktemp` makes is not removed,
       and a failing `rm` changes no exit status. The cleanup starts with
       `trap '' HUP INT TERM`: a second signal cannot stop it half way, nor run it
       twice, so it needs no flag. (Without this `bash 3.2.57` leaves the folder.)
       If the script changes `PATH`, the cleanup first gives it back the value from
       the start, or it might not find `rm`. A script that makes `PATH` readonly is
       refused beside a `TempDir` (`TrapConflict`).
     - On `Bash 3.2+`: initialize `_emitsh_tmpdirs=()`, append each created
       dir via `_emitsh_tmpdirs+=("$(mktemp -d ...)")`, so that no signal finds a
       folder that is not in the list, take the last element for the variable of the
       author, and iterate in `_emitsh_cleanup()` from
       `_emitsh_i=${#_emitsh_tmpdirs[@]}` while `[ "$_emitsh_i" -gt 0 ]` (a clean `i`
       could be readonly in the script, and `local i` would then fail), because
       `${#_emitsh_tmpdirs[@]}` evaluates to `0` safely under `set -u` on Bash
       3.2 through 5.2 (never `[ -n "${arr[@]+x}" ]`, where an empty array
       expands to zero words and leaves `[ -n ]`, which evaluates to true). Folders
       can then be made in loops and in functions, but not in a trap
       (`RepeatedPosixTempDir`): it can run between the append and the line that
       takes the last element.
     - Register four traps so that `HUP`/`INT`/`TERM` exit with status
       129/130/143, run cleanup once, and never resume script execution across
       `dash`, `busybox ash`, and `bash 3.2.57` (per POSIX, a signal sent only to
       the shell process runs the trap once the current foreground command
       completes, whereas a process-group signal interrupts both immediately).
       `HUP` is among them because `dash` and `busybox ash` do not run the `EXIT`
       trap when a signal ends them, and a closed terminal is no rare end. `QUIT`
       is left to the author: it is sent to look at what a program leaves behind.
       ```sh
       _emitsh_on_signal() {
         _emitsh_cleanup
         trap - "$1" EXIT
         kill -s "$1" "$$"
         exit "$2"
       }
       trap _emitsh_cleanup EXIT
       trap '_emitsh_on_signal HUP 129' HUP
       trap '_emitsh_on_signal INT 130' INT
       trap '_emitsh_on_signal TERM 143' TERM
       ```
       The `exit` matters for process 1 of a container, which the kernel protects
       from its own `kill`: without it the script would go on.
     - `bash 3.2.57` ends with status 0 at a variable that is not set, or at
       `${x:?}`, if there is a trap for `EXIT`, and `$?` in the trap is 0 as well. A
       script that can meet one (`Startup.marksEnd`) therefore notes its status in
       `_emitsh_ended` where it ends by itself: in its last line, and in
       `_emitsh_exit`, which takes the place of an `exit` whose status can be 0. The
       trap turns a 0 without a note into 1. A script with `eval`, `.`, or a raw
       `exit` gets no note, because these can end it in a way that Stage 4 does not see.
     - Across all targets, `TempDir` reachable inside a subshell
       boundary (`Capture`, `Subshell`, `Background`, `Pipe`, `ProcSubIn`,
       `ProcSubOut`, directly or transitively via `CallFn`) fails Stage 3 with
       `SubshellTempDir`, because subshells reset `EXIT` traps and drop parent
       variable/array updates.
     - Under `POSIX.1-2017`, `TempDir` inside a `While`/`Until`/`ForIn`
       loop or a `Trap` (directly or transitively via `CallFn`), inside a `ShFn`
       called more than once, or inside one whose name a command gets, emits
       non-suppressible `RepeatedPosixTempDir` in Stage 3
       advising caller-owned cleanup (no hidden array emulation shims, `PR-6`).
   - In **Sourceable Library Mode** (`CR-5`), any emitted `FnDef` (exported
     `ShFn` or transitive helper) containing `TempDir`, `Stmt.Trap`,
     `Stmt.ResetTrap`, or a `cmd("trap", ...)` that changes one fails Stage 3 with
     `TrapConflict`, because
     a sourced library must never install or overwrite its caller's traps
     (`AR-8`, recorded in `docs/refusals.md`).
   - Raw traps (`FR-15`) are `Stmt.Trap`, `Stmt.ResetTrap` and `cmd("trap", ...)`,
     which `ast.Invocation` reads, with `INT`, `SIGINT` and `2` as one signal. Two
     that set one signal, anywhere in the unit, or a set or reset of
     `EXIT`/`HUP`/`INT`/`TERM` beside a `TempDir`, emit `ErrorCode.TrapConflict` in
     Stage 3. A signal that only the running script knows counts as each of them.
   - The action of a `Stmt.Trap` runs between any two commands of the script, also
     inside a function and while `ParseNumRhs` checks a text. So Stage 3 refuses in
     it: `breakLoop`, `continueLoop`, `returnCode`, `shift` and `setArgs`
     (`InvalidControlFlow`), positional parameters (`CrossScopeVarLeak`), a variable
     that a `parseNum` can be checking at that moment (`UncheckedNumRead`), and, in
     an action that does not surely end the script, a call of a function with
     variables of its own, which the signal may have interrupted
     (`RecursivePosixLocals`).
   - A signal with a trap interrupts `wait` in every shell, which then gives the
     status of the signal and not that of the job; `read` in `dash` and
     `busybox ash`, which loses lines or gives one twice, and can look like the end
     of the input; and the opening of a named pipe, after which `busybox ash` and
     `bash 3.2.57` skip the statement with status 0. So a trap for a signal that
     does not surely end the script is refused in a unit with a `Wait`, a
     `ReadInto`, or a plain `wait` or `read` (`TrapConflict`). While the shell waits
     for a program, a capture, a pipe or a subshell, nothing is lost.
   - A trap in a function reads its variables by their hygienic names, which are
     there for the whole script. The local variables of a `Bash 3.2+` function end
     with the call, and the trap can run after it, so there Stage 3 refuses such a
     trap (`CrossScopeVarLeak`), and one whose raw code, or plain text for `eval`, has
     the name of such a variable. A trap anywhere can interrupt such a function, so
     code of these kinds that uses a variable of that name is refused as well
     (`HygieneCollision`); there a mere word does not count. Keeping those variables global would take from the author what `local`
     promises.
   - A status inside a trap is always written out, `|| exit "$?"` and
     `|| return "$?"`, in the functions that a trap can call as well: a bare `exit`
     there gives the status from before the trap in every shell, and so does a bare
     `return` in `bash 5.2`. A library function gets the same, because its caller may
     have it in a trap.

### 7.3 Stage 3 Verification Checklist (`CR-3`, `CR-4`, `SR-3`, `SR-9`)

Stage 3 gets the linked AST and the transformed one. Most checks walk the linked
AST, where a variable has the name that its author gave it. The checks of names in
the shell (item 6, class `Names` in `compiler/Verify.scala`) and `UnusedPureVar` use
the transformed one, which has the final names. It checks:

1. **Duplicate `ShFn` names** (recorded by Stage 1, `CR-3.1`).
2. **Dynamic heredoc delimiter collisions** across all literal and expanded
   heredocs (`CR-3.2`).
3. **Unreachable statements** after unconditional `Exit`, `Return`, `Break`, or
   `Continue` in the same statement list, once for each list (`CR-3.3`). A `Group`,
   and an `If` or a `Match` with a complete fallback, count as well if every way
   through them ends so and they have no redirection, which could fail and skip the
   body. `Tree.ends` says this for all checks that ask whether statements end.
4. **Misplaced control flow & FD bounds:** `Return` outside any `FnDef`;
   `Break`/`Continue` outside any `While`/`Until`/`ForIn` or with `levels`
   outside `1..loopDepth` (`CR-3.4`). `Subshell` and `Trap` boundaries reset
   enclosing loop and function depth for this check, and so does an `FnDef` for loops.
   `Fd.Custom(num)` outside `0..9` emits `InvalidRedirectFd`.
5. **Recursive `POSIX.1-2017` functions with locals:** detects both direct
   self-recursion and strongly connected mutual recursion cycles where any
   POSIX function in the cycle declares a local (`CR-3.5`). A `Bash 3.2+` function
   may: each call has variables of its own.
6. **Variable & post-hygiene collisions:** a shell knows a variable by its name
   alone, so two `Var`s of one name would let text into a `Var[Num]`
   (`SR-10`). Rejects a second declaration of a name within one script or
   function, in nested and sibling blocks too (`DuplicateLocalVar`, `SR-2`), and
   by the same code a read of `envVar("X")` after the script has declared its own
   `X`, in whatever block: it would give the script's value. Until then it reads
   the environment, so `define("PATH", str"/opt/bin:${envVar[Str]("PATH")}")` is
   accepted. A loop repeats its body, so there a declaration counts as before
   every read in the loop. `EnvVar.:=`, `assignDefault`, `exportVar`, and `unsetEnv`
   on an `EnvVar` change the same shell variable, and are refused for a declared
   name in either order. Also rejects `ExportVar` on a `Posix2017`
   function-local `ScopeId` (`HygieneCollision`), and verifies no top-level or
   foreign variable matches any synthesized `_${fnName}_${local}`
   or internal `_emitsh_*` symbol (`CR-3.6`). Two such names can be equal, as those
   of `a` with `b_c` and `a_b` with `c`. A literal program, or the operand of
   `command -v`, that is the name of a function of the unit is refused by the same
   code, because the function would run. An `EnvVar` in a function that has the
   name of a variable of the script is refused as `DuplicateLocalVar`, in either
   order: a text would get into the script's `Var[Num]`. A function and a variable
   may share a name, because every shell keeps the two apart.
   - A local whose name has no small letter or ends in `_proxy` is refused
     (`HygieneCollision`): the shell and other programs know such names, and would
     see nothing of `_${fnName}_PATH`. In a `Bash 3.2+` function the split `local PATH`
     would stand before `PATH=$(...)`, whose programs would not be found. The same rule
     keeps such names from DCE.
   - A builtin that changes a variable by the name in a literal argument (`read`,
     `unset`, `export`, `getopts`, `printf -v`, `declare`, and their like) is
     refused if that is a local of the function (`HygieneCollision`), whose name in
     the shell is another, or, in a function, a variable of the script
     (`DuplicateLocalVar`). In the script itself, `read`, `unset`, and `export` are
     refused for its variables, because `readLine`, `unsetEnv`, and `exportVar` do
     the same in a way that Stage 3 can follow. The others are refused there for a
     `Var[Num]`: `getopts ab n` puts a letter into `n`, which arithmetic takes for the
     name of a variable (`SR-10`). `Assign` and `ForIn` record `isNumber` for this,
     found by `TypeMacro.kindOf`, because Scala erases the type; a type that is not
     known there counts as a number.
   - A builtin that takes the name of a variable (`read`, `mapfile`, `printf -v`,
     `unset`, `declare`, `[ -v`, and their like) is refused if a part of that
     name is known only to the running script, or if it has an index that is no plain
     number (`UncheckedNumRead`): Bash calculates the index of `x[$(id)]`, and runs `id`.
     `Invocation.risk` finds the other ways of a text into a calculation, which are
     refused by the same code on every target, because `sh` can be Bash: `let` with more
     than a constant; `declare -i`, after which each value of the variable is calculated;
     a value from outside for `declare -a` or `readonly -a`, which Bash reads as code; and
     a word before another one, or a spread, where `test`, `printf`, or `wait` could take
     it for `-v` or `-p`.
   - Every check that knows a command by its name asks `ast.Invocation`, which looks
     through `command` and `builtin` with their options and joins the parts of a word.
7. **Defense-in-depth target, config & split-`local` audit:** in a `POSIX.1-2017`
   unit (including active `CapEntry.startupCheck` trees when
   `emitCapabilityGuard = true`), rejects any `Bash32`-only node (`AnsiC`,
   `ArrayElem`, `ArrayLen`, `BashSource0`, `AllArray`, `HereString`, `ProcSubIn`,
   `ProcSubOut`, `BashGlobMatch`, `BashRegexMatch`, `ArrayDecl`, `ArrayAppend`,
   `ArraySet`, `ReadInto` with `nulDelimited = true`), any out-of-tier hoisted
   `FnDef`, any undeclared capability, `ProtectiveOptions(pipefail = Some(true))`,
   or repeated POSIX `TempDir` sites (`RepeatedPosixTempDir`)
   (`PR-3`..`PR-6`). Exempts `RawSh` and `RawExpr` (`IR-3`). Also verifies zero
   combined `local` + capture assignments exist (`CR-3.7`, `FR-22`): Stage 4 writes
   none, so what is left to refuse is a `cmd("local", str"x=$(...)")` and its like.
   - A plain command that the target does not have is refused by the same code, as far
     as `Invocation.tooNewFor` knows it by its literal words: `local`, `declare`, `let`,
     `shopt`, and `set -o pipefail` for `POSIX.1-2017`, and `declare -A`, `mapfile`,
     `test -v`, `wait -n`, and their like for `Bash 3.2+`.
   - A unit that spreads an array and changes `IFS` is refused by the same code:
     with an empty `IFS`, Bash 3.2 to 4.3 join all elements of `${a[@]+"${a[@]}"}`
     into one word, and `"${a[@]}"` alone fails there for an empty array.
   - A unit with a `Files` loop that changes `IFS` or runs `set -f` is refused by the
     same code, because the loop would find nothing and say nothing: `set -f` turns
     patterns off, and Bash 3.2 loses a wildcard that is also a character of `IFS`. So
     is an option of `set` or `shopt -o` that only the running script knows. The checks
     about `Files` are in `compiler/FileLoops.scala`.
   - A `cd` in the body of a `Files` loop is refused (`InvalidControlFlow`) unless the
     folder is known to be absolute: the relative paths of the next files would lead
     nowhere, and `[ -e ]` would leave them out in silence. `Runs.shells` leaves out what
     runs in a copy of the shell, and calls are followed. A folder is absolute if it is
     written so, or is a variable whose every value is so: a text, `pwd`, `cd ... && pwd`,
     a `TempDir`, or the variable of a loop over such paths. Foreign code counts only
     as far as its text shows a `cd`, because many loops call an old function that has none.
8. **Cross-scope `Var` / `ArrayVar` leakage (`SR-3`):** explicitly designated as
   a Stage 3 static verification check (`REQUIREMENTS.md` Section 3), run on
   pre-DCE statements so dead assignments cannot hide leaks. Verifies that the
   declaration behind every `VarRef(_, Some(owner))`, `Reassign`, `ReadInto`,
   `SaveLastStatus`, and `Array*` comes earlier in the same block or in an
   enclosing one (`CrossScopeVarLeak`). A block may not run, and a variable of
   another script or unrelated `ShFn` is not there at all; in both cases the
   shell would read the environment.
9. **Non-literal host integers (`SR-9`, `FR-3`):** rejects `Exit(Left(n))` or
   `Return(Left(n))` outside `0..255`, and a divisor `Lit("0")`
   (`DivisionByZero`).
10. **Configurable audits (`CR-4`):**
    - `TempDirWithoutCleanup` (fails by default if a raw `cmd("mktemp", ...)`
      appears without a `TempDir` and without an `EXIT` trap that does something, in
      the shell that runs it or one around it, or an `exec` with a program would
      replace the shell before it removes a `TempDir`; suppressible via
      `AuditRule.TempDirWithoutCleanup` in `CompileConfig.suppressedAudits`).
    - `UnusedPureVar` (checked pre-DCE; configurable error/off via
      `failOnUnusedPureVars` in `CompileConfig`). It names what DCE leaves out
      (`compiler/UnusedVars.scala`): an `Assign` whose variable nothing reads,
      changes, or exports, except in another such `Assign`. One stays if its value
      does more than give a value (a capture, an assignment by default, a division,
      or a parameter that `set -u` may stop at); if it is the last of its list or
      stands before a `SaveLastStatus`, a bare `exit` or `return`, or a group,
      subshell, match, or `for` that starts with one (but no `for` over `Files`, whose test
      of the file comes first), because it sets `$?`; if its name has no
      small letter or ends in `_proxy`, because programs know such names; or if its
      name occurs in a text of the script. With `eval`, `.`, `source`, `trap`, or
      `set` in the script, a `Source`, `RawSh`, `RawExpr`, or `CallExternFn`, all stay.
11. **Subshell state-loss guards (`FR-28`, `FR-30`):** rejects `Pipeline.ReadInto`
    anywhere inside `Pipeline.Pipe`, `Capture`, `Background`, `ProcSubIn`, or `ProcSubOut` (`ReadInPipeline`,
    because these run in subshells and discard the assignment in the current
    shell; redirect
    `whileRead*` with `< file` or `< <(...)` instead), and rejects
    `TempDir` reachable inside any subshell boundary
    (`SubshellTempDir`, Section 7.2). A `Wait` in a `Subshell` for a `Background`
    outside of it is refused as well (`InvalidControlFlow`): only the shell that
    started a job can wait for it.
12. **Integer-parsing soundness & library boundaries (`SR-10`, `AR-2`):** while a
    `ParseNumRhs` checks a text, the target variable already holds it.
    - `NumFallback.Abort(body)` must terminate, or the text would be used as a
      number (`NonTerminatingFallback`): its last statement surely leaves, as in
      item 3. Nothing in either kind of fallback may divide by a
      run-time number: when it is zero, plain Bash leaves every compound statement
      around the division, the check included, and goes on after it. A call counts
      as what the function does, through all that it calls.
    - On `Stmt.Reassign`, a `Break` or `Continue` must not leave a loop that is
      nested inside the scope of the variable's `ownerScopeId`: the variable
      outlives that loop, and would keep the text (`NonTerminatingFallback`).
      On `Stmt.Assign` it may, because the variable ends with the loop body.
    - Nothing in `onInvalid` may read the target variable (`UncheckedNumRead`),
      as in `n := parseNum(x) orDefault n`: Bash would run the commands in the
      text, or the variable would keep it. The name decides, so `envVar` of that
      name counts as well. After another assignment in the same block the variable can be read again, as in
      `orElse { n := 0; exit(n) }`. A `Stmt.Trap` action that reads a
      variable which a `Reassign` parses into is refused by the same code,
      because the trap can run between the assignment and the check.
    - In `Library` mode, rejects any exported `FnDef` with `hasNumParam == true`
      (`ExportedNumParam`).
13. **Failures that a pipe hides (`SR-7`):** where the script has no `pipefail`, a
    pipe has the status of its last command, so in `d=$(cat f | tr a b) || exit 9`
    the fallback never runs when `cat` fails. Rejects every `Pipe` in the list of a
    `WordPart.Capture` if a command before its last one can fail
    (`HiddenPipeFailure`), unless the author has accepted that (`PipeStatus.Last` or `Unasked`). What cannot fail is
    `true`, and a `printf` whose format takes every value for a text, without a
    redirection and without a value at which the shell can stop: a parameter that
    may not be set, `${name:?...}`, or a division. So
    `capture(echo(text) | cmd("tr", "a", "b"))` compiles for a variable, and for
    `$1` it needs a `define` first. A function that the capture calls is looked
    into as well, with the functions that it calls, but not with what it takes into a
    capture of its own. A condition counts if its output reaches the capture: its
    status is an answer, but what it printed before a failure is in the value. A
    `Library` never counts on
    `pipefail`, which is an option of its caller.
    - With `PipeStatus.Last` in Bash, Stage 4 writes `$(set +o pipefail; a | b)`, or
      `pipefail` would make the failure of `a` count. The functions that the capture
      calls run without `pipefail` as well, so a pipe in a capture or a process
      substitution of theirs is checked as in a unit without it.
      `Unasked` keeps `pipefail`: where the status counts all the same, as in
      `x=$(...)`, a failure is better heard than hidden.
    - A pipe whose reader ends first fails under `pipefail` by the signal PIPE, with
      status 141 (`docs/refusals.md`). No rendering repairs that for a condition: to
      take 141 for a success would hide a command that ends so by itself, and where the
      caller ignores PIPE the writer fails with a status of its own choice.
    - Bash forgets the status of a process substitution, also under `pipefail`. So
      the list in a `ProcSubIn` or `ProcSubOut` has to end in `|| handler`, unless
      nothing in it can fail (`HiddenPipeFailure`). A handler is not reached if the
      copy of the shell ends before it: at a value that is not set, an `exit`, or an
      `exec`, also in a function that the list calls. These are refused unless the
      handler is `true`, with which the author accepts any end.

Checks 6, 8, 9, and 12 share one walk (`compiler/Statements.scala`) that follows the
statements in the order in which the shell reaches them. Its `State` holds the
visible declarations and the names whose value is unchecked, and what a nested block
changes in it ends with the block; the names declared so far stay. The main body and
each function get a walk of their own. The nodes inside a word come from `ast.Tree`,
which keeps its own worklist, so a list of many thousand commands cannot overflow
the stack.
14. **Code that `emitsh` has not written (`SR-10`, `IR-2`, `IR-3`):** `Source`,
    `RawSh`, `CallExternFn`, a `RawExpr` that assigns, a plain `eval`, `.`, or
    `source`, a builtin such as `export` with a `RawExpr` among its arguments, and a
    plain command with the name of a function that raw code defines run in the shell
    of the script and can give any variable any text.
    `compiler/Foreign.scala` follows the flow of the script: behind such code every
    `Var[Num]` and array of numbers of the running body is in doubt, and a read of
    it is refused (`UncheckedNumRead`) until it is assigned again.
    `n := parseNum(n) orElse exit(1)` is the check that makes a number of it, and
    Stage 4 writes no assignment of `n` to itself for it.
    - A call of a function that runs such code, through any other, counts as well.
      What runs in a subshell, a capture, a pipe, or a job changes nothing.
    - Such code can hold a `break` or a `continue`, and in Bash 3.2 that of a function
      reaches the loop of its caller. So the doubt goes to the end of the loop and to
      its next round as well, past any check that follows in the body: in a loop, the
      check stands at the start of the body.
    - The `Num` parameters of a function are in doubt after a file or raw code, which
      can move them with `set --`. A function from outside has arguments of its own.
    - A trap that goes on after such code is refused in a unit with numbers, and so is
      a trap that reads a number of a script which runs such code: it can come between
      any two statements. A trap that raw code or `cmd("trap", ...)` sets for a signal
      is refused there, unless its action is `exit`, or for `cmd` a function that
      surely ends or runs no such code.
    - `declare -i` and `declare -n` in raw code are refused, because they last for
      every later value of the variable.
    - In the fallback of a `parseNum` such code is refused outside of a subshell
      (`NonTerminatingFallback`): it can divide by zero, and plain Bash would leave
      the check.
    - No declaration says that raw code leaves a number alone. The check is one line,
      and a wrong declaration would run commands from a text.
    - By name: raw code is refused if it defines a function that the unit or
      `OwnCommand` has, holds `_emitsh_`, has the word `dir` in a function whose
      variable is `_f_dir` in the shell, or if a `CallExternFn` has the name of a
      function of the unit (`HygieneCollision`). The name of a function with a `Num`
      parameter is refused anywhere in raw code (`ExportedNumParam`): a shell takes a
      word for a name in too many places to tell them apart.
    - A `RawExpr` in the place of a program is refused (`HygieneCollision`), because
      it could be any word that the shell knows, such as `trap` or `if`.
    - `trap`, `shift`, `set --`, `mktemp`, `exec`, `IFS`, and `PATH` in raw code meet
      the same checks as in a `cmd(...)`.

### 7.4 Stage 4 Deterministic Rendering & `CompileConfig` (`CR-5`, `CR-6`)

```scala
final case class ProtectiveOptions(
    errexit: Boolean = true,               // -e
    nounset: Boolean = true,               // -u
    pipefail: Option[Boolean] = None,      // None => true on Bash32+, false on Posix2017
)

final case class CompileConfig(
    indentWidth: Int = 2,
    emitPortabilityHeader: Boolean = true, // PR-2: `# emitsh: target=posix-2017` or `... caps=mktemp,timeout`
    emitRawOptOutMarkers: Boolean = true,  // IR-3: `# emitsh:raw`
    protectiveOptions: ProtectiveOptions = ProtectiveOptions(),
    deadCodeElimination: Option[Boolean] = None, // None => true for Script, false for Library exports
    emitCommandGuard: Boolean = false,     // CR-5: opt-in `command -v` exit 127 check
    emitCapabilityGuard: Boolean = false,  // FR-29: opt-in startup capability probes
    suppressedAudits: Set[AuditRule] = Set.empty, // CR-4: safety audits only, never CR-3 or PR-6
    failOnUnusedPureVars: Boolean = false,
)
```

Key Stage 4 rendering invariants (`CR-6`):
- **Bare vs. Single-Quoted Literals:** Pure non-empty literals matching
  `[A-Za-z0-9_./:@%+,=-]+` render bare, except shell reserved words and strings
  containing `=` in command position, which render single-quoted (`export` and
  `local` are emitted only from structured AST statements, because quoting `=`
  does not stop assignment in `export 'a=b'`). Empty literals render as
  `''`; all other pure literals render single-quoted with `'` escaped as `'\''`.
- **Double-Quoted Words, `AnsiC`, Parameters & Expanded Heredocs:** Double
  quotes escape only `\`, `$`, `` ` ``, and `"`. `WordPart.AnsiC` renders as
  `$'...'` outside double quotes, closing and reopening adjacent `"..."`
  segments (`"$a"$'\t'"$b"`, because Bash treats `$'...'` as literal inside
  `"..."` and `<<EOF`); inside `<<EOF`, `AnsiC` decodes its escapes and
  applies `<<EOF` escaping. Expanded heredocs (`<<EOF`) escape only `\`, `$`,
  and `` ` `` (never `"`, because `\"` remains two literal characters inside an
  unquoted POSIX heredoc). `VarRef` uses 1-character lookahead (`${v}_x` before
  `[A-Za-z0-9_]`, else `$v`); a character outside ASCII also gets the braces,
  because whether its bytes are letters depends on the locale of the shell. `SpecialParam` renders `${n}` for `n >= 10` or
  for `"0".."9"` before `[0-9]` (ShellCheck SC1037), and renders
  single-character special symbols (`$#`, `$$`) bare, because
  following characters cannot extend them. The one exception is `${$}` before a
  literal `{`, `(`, or `[`: `bash 3.2.57` and `bash 5.2` read `$${` and `$$(`,
  and `3.2.57` also `$$[`, as the start of an expansion.
- **Assignment RHS Optimization:** Lone `VarRef`, `SpecialParam`, `Capture`, or
  `Arith` omits redundant outer quotes (`baseDir=$(...)`).
- **Environment of Special Builtins (`FR-6`):** `NAME=value` before a POSIX special
  builtin or `source` renders `NAME=value command eval ...`, because
  `dash`, `busybox`, or `bash --posix` would keep the value for the rest of the
  script. `command` takes that effect away in all pinned shells.
- **Zero-Arg `set -u` Safety:** `AllPositional` renders `"$@"` (`FR-2`), which every
  pinned shell takes without arguments, and which keeps them apart whatever `IFS`
  is: `bash 3.2.57` joins those of `${1+"$@"}` into one when `IFS` is empty;
  `AllArray(a)` renders `${a[@]+"${a[@]}"}` (`FR-18`).
  An element in arithmetic keeps its braces, `$((${a[i]} + 1))`: Bash counts a missing
  `a[i]` as 0 in silence, and stops at a missing `${a[i]}` under `set -u`.
- **Bash `[[ ... ]]` Quoting & Grouping (`FR-19`):** Glob RHS keeps globs
  active (including POSIX `[[:...:]]` classes) while quoting other
  metacharacters; regex `=~` accepts only a `ParamRef[Str]` and emits it
  unquoted (`$re` or `${1}`, avoiding syntax errors from unquoted spaces in
  inline regexes while keeping regex matching active). A `Cond` subtree
  composed purely of `BashGlobMatch`/`BashRegexMatch` with `And`/`Or`/`Not`
  renders as a single `[[ ... ]]` with explicit `( ... )` grouping for nested
  `&&`/`||` and `!` for `Not` to preserve precedence; any `Cond` containing
  `Succeeds` renders with external `&&`/`||`/`{ ...; }`.
- **Words of Parameter Expansions (`FR-4`):** A word that needs quotes gets
  double quotes of its own, `"${v:-"it's"}"`, because `bash` does not agree with
  the other shells on `}`, `'`, and `"` without them. A `{` stands outside of
  these, `"${v:-""{"a,b}"}"`: Bash looks for `{a,b}` before it looks at `${`, and
  takes the inner quotes for the end of the outer ones. A pattern is quoted with
  single quotes, which work inside double quotes there; one that starts with `%`
  always is. `##` and `%%` render as `#` and `%` for a pattern without `*`, which
  matches one length only, because `busybox` with `##` takes a part of the next
  character too when that has several bytes.
- **Compound Statements (`FR-14`, `SR-7`):** With `errexit`, `(exit "$?") || exit`
  follows a `Subshell`, because `bash 3.2.57` goes on after one that fails;
  `|| exit` after the parenthesis would turn `set -e` off inside. `Wait` renders
  one `wait` for each job, because `wait` with several gives only the last status.
- **Failures in Functions (`CR-5`, `SR-7`):** The shell ignores `set -e` in a
  function that is called in a condition or on the left of `&&` and `||`, plain
  Bash ignores it in a capture too, and a library cannot know the options of its
  caller. So each statement of a function that can fail ends with `|| return`, and
  with `|| exit` in a subshell inside it: a function succeeds only when all its
  statements do. The last statement needs none, because its status is that of the
  function, nor do an assignment without a capture and a list that ends in `|| true`.
- **Precedence Grouping:** Right-hand compound `AndOr` operands and nested
  `Cond` combinations (`And`/`Or`/`Not`) automatically wrap in `{ ...; }` to
  preserve Scala grouping and forbid `! ! cmd` (`FR-7`, `FR-10`).
- **Arithmetic, `case` Patterns & Trap Actions (`FR-3`, `FR-12`, `FR-15`):**
  Nested `ArithExpr.BinOp` nodes are parenthesized inside `$((...))` to
  preserve host Scala precedence. Every `ArithExpr.VarRef` is a local `Var[Num]`
  and renders as a bare name (`$((n + 1))`, ShellCheck SC2004). `CasePattern.Glob` keeps `*`, `?`, and
  `[...]` active and single-quotes every other run (empty renders `''`). In a set,
  `! * - ? [ ] ^` get no quotes, with which `busybox` matches a backslash too;
  `CasePattern.Literal` single-quotes the entire value. `Stmt.Trap` actions
  render as one single-quoted string (`'` escaped as `'\''`) preserving
  newlines.
- **Integer Parsing (`AssignRhs.ParseNumRhs`, `FR-3`, `SR-10`):** Emits
  `v=<source>`, or `v=<source> || v=''` when `<source>` contains a
  `WordPart.Capture`, so a failed command clears its partial output and reaches
  the fallback under both `set -e` and `set +e`. With `trim = true`,
  `v=${v#"${v%%[![:blank:]]*}"}` and `v=${v%"${v##*[![:blank:]]}"}` follow. Then
  `case "${v#-}" in ''|*[!0123456789]*|0?*) ... ;; esac` runs the body of
  `NumFallback.Abort`, or the prelude of `NumFallback.Default` and `v=<value>`.
  One simple statement stays on the line of the pattern. The digits are listed,
  because `[!0-9]` follows the collation of the locale: `bash 5.2` with glibc
  takes the Arabic digit three for a digit in `en_US.UTF-8`.
- **Heredoc Column-0 Flush:** Attached `HereDoc` bodies and closing delimiters
  flush starting at column 0 immediately after the line that carries their
  redirection: the simple command line, or the closing keyword (`fi`, `done`,
  `esac`, `}`, `)`) for compound commands (`If`, `While`, `Until`, `ForIn`,
  `Match`, `Group`, `Subshell`). Inside `$(...)`, the closing delimiter sits on
  its own line followed by the closing `)` on the next line (`FR-5`, `FR-9`).
- **Core Builtin Defaults (`SR-10`, `AR-7`):** `cd` renders `CDPATH='' cd --`
  (ShellCheck SC1007 takes `CDPATH= cd` for a mistyped assignment) and a literal
  `-` as `./-`, because `cd -- -` goes to `OLDPWD`. `dirname` and `basename`
  render with `--`, and output helpers lower to `printf`, with `--` only before a
  format that starts with `-`.
- **Raw Opt-Out Rendering, Markers & Clean Eject (`IR-3`, `NFR-6`):**
  `WordPart.RawExpr` renders unquoted and unescaped exactly as written (closing
  and reopening adjacent `"..."` segments inside multi-part words); quoting and
  splitting inside raw snippets are the author's responsibility. `# emitsh:raw`
  renders on the comment line immediately preceding a raw statement or a
  statement containing `RawExpr` (never mid-pipeline). It stands before the
  innermost statement, and one that would share a line with others gets a line of
  its own. A text of the script can only imitate it, and never take it away. In a
  function a raw statement ends with `|| return`, and in `{ ... }` if it is more
  than one simple command. Emitted files contain no
  tool checksums, edit restrictions, or fragile layout dependencies.
- **Sourced Files (`IR-2`):** `Source` renders `. "$dir/lib.sh"`. For a lone variable
  or argument it renders `case $file in */*) . "$file" ;; *) . "./${file:?}" ;; esac`,
  because a name without a slash would be looked for in `PATH`, and an empty one
  ends only some shells.
- **Loops over Files (`FR-31`):** The body of a `ForIn` over `Files` starts with
  `[ -e "$file" ] || [ -L "$file" ] || continue`. Without a match every shell hands over
  the pattern, which names no file; `-L` keeps a link that leads nowhere. That is not
  enough for a pattern with a set: a file can be called `[ab]`, which `[ab]` does not
  match. So `case ${file##*/} in [ab]) ;; *) continue ;; esac` stands before it: in every
  shell of `VR-4`, `case` and the search for files agree, also about names that are not
  UTF-8. Patterns that start with a dot leave out `.` and `..`
  there, which every shell but the newest Bash finds. As a side effect `$?` is always 0
  at the start of the body.
- **Empty Block Guard:** Empty `then`, `else`, `do`, `case`, or function bodies
  emit `:` (`CR-6`).
- **Portability Header, Pre-Flight Guards & Library Isolation (`PR-2`, `CR-5`,
  `FR-29`):** When `emitPortabilityHeader = true`, units emit
  `# emitsh: target=<headerId>` when `capIds` is empty and
  `# emitsh: target=<headerId> caps=<id1>,<id2>` (sorted, comma-separated, no
  spaces) when non-empty. `Library` units omit shebangs, top-level `set` flags,
  and startup guards. In Standalone (`Script`) mode, `emitCommandGuard` probes
  only program names that are written in the script, seen through `command`,
  `builtin` and `exec`. It leaves out shell builtins and what `command -v` at the
  start cannot judge: names with a `/`, for which the shells answer differently and
  a `cd` changes the answer; reserved words such as `time`, which Bash finds as
  words; and `command -p` and commands with a `PATH` of their own, which look
  elsewhere (these and dynamic `Expr[Path]` commands remain
  unchecked at startup, recorded in `docs/refusals.md`). A script that changes
  `PATH` itself is refused with this option (`TargetBoundaryViolation`). And
  `emitCapabilityGuard` runs each distinct `CapEntry.startupCheck` (all of them
  when one `id` has several, and those of the hoisted functions), in a subshell
  without input and output, exiting `127` with a
  stderr diagnostic on failure. The probes for programs stand before the functions,
  so that `command -v` cannot find a function in place of a program, and the checks
  after them, because a check may call one.

---

## 8. Testing & Verification Architecture (`VR-1`–`VR-7`)

### 8.1 `emitsh-test` Public API

- **`HostAssert` (`VR-2`, `VR-7`):** Subprocess-free Scala helpers (also used by
  core `VR-2` unit suites covering all AST nodes, all four stages, error
  accumulation, protective-option overrides, and Library vs. Standalone output):
  - `assertCompiles(unit, config): String`
  - `assertFailsWith(unit, expectedCodes: ErrorCode*)` and hint-substring
    assertions (verifies error accumulation and actionable hints)
  - `assertSnapshot(unit, expectedShell, config)` (deterministic output snapshots)
  - `assertDeterministic(unit, config)` (builds the by-name `unit` and compiles it
    twice, and checks byte equality)
- **`ShRunner` (`VR-3`):**
  - `runScript(script, shell, args, env, stdin, stubs): ExecResult`
  - `runWhile(script, shell, ...)(during: Running => Unit)` runs a script and gives
    the test a `Running` to wait for an output of the script (never for a time) and
    to send signals: `SignalTo.Shell`, as from `kill`, or `SignalTo.Group`, as from
    Ctrl-C. A group gets one only in the container of a pinned shell, where the
    script has a process group of its own through `setsid`; for a shell of this
    machine the test is refused. The exception is a machine of CI that is thrown away
    afterwards (`Shell.isIsolated`): there Perl makes the group, and `ps` has to
    confirm it before each signal. Such a machine is named by two variables together,
    `EMITSH_THROWAWAY_MACHINE=yes` and `GITHUB_ACTIONS=true`, so that nobody's own
    computer is taken for one. A signal is sent only while the number still
    belongs to the script, and a test that fails ends its script.
  - `runFile(file, shell, cwd, args, env, stdin, stubs): ExecResult` runs a script
    file by the path its caller writes, which the script sees as `$0`.
  - `shellText(unit, config)` is the text that all of these run, for a test that writes
    a file itself: the compiled script, or what shfmt makes of it when
    `EMITSH_SHFMT_IMAGE` names an image. `ci/run-matrix.sh` runs the benchmarks a
    second time in this way (`NFR-6`).
  - `writeProgram(file, text)` writes an executable file while no process of the
    test run starts, because Linux refuses to run a file that a process just
    started by another thread still holds open for writing.
  - `runFn(fn, target, shell, args, env, stdin, stubs): ExecResult` compiles the
    `ShFn` and its hoisted dependencies through all four pipeline stages
    (including hygiene and verification) into a minimal harness script, prepends
    a temporary directory of executable stub scripts to `PATH` (recording argv),
    and returns `ExecResult(exitCode, stdout, stderr, stubInvocations)`. It
    refuses what no script could do: another number of arguments, a text for a
    `Num`, and a stub that a function of the harness would hide.
  - Refuses a stub for a command that the shell runs without looking at `PATH`,
    because the test would run the real one in silence. `command -v` tells: it
    prints no path for a builtin, nor for an applet in the builds of BusyBox
    whose applets bypass `PATH`.
- **`DiffRunner` (`IR-4`):**
  - `run(legacy, migrated, shell, args, env, stdin, stubs, legacyShell, beside,
    prepare, outputs, stubOrder, timeLimitSeconds, config): DiffReport` executes a
    legacy `.sh` file and an `emitsh`-compiled script in parallel isolated temp
    directories under identical args, env vars, stdin, and stubs. Both lie under one
    name beside copies of the `beside` files, `HOME` is the folder in which they
    start, and `TMPDIR` is a folder of their own.
  - A script is over when all that it has started is. `FolderProcesses` finds these
    processes through `/proc`, by a path of the script's folder in their environment,
    their arguments, or as the folder that they run in. If one still runs at the time
    limit, the test fails, and each is ended by its own number. Where there is no
    `/proc`, as on macOS, the script starts in a process group of its own, and `ps`
    tells what is in the group or has such a path among its arguments.
  - A `DiffReport` holds both results and a `Difference` for each `Aspect`:
    `ExitCode`, `Stdout`, `Stderr`, `StubCalls(program)`, `StubOrder`, `File(path)`
    (contents, mode, or where a link leads), and `LeftBehind`, files in `TMPDIR` that
    only the new script leaves. What both leave there is compared as any other file.
    Bytes are compared, not decoded text, also in names and in arguments of stubs. All
    of the folder counts unless `outputs` names paths in it.
  - Only what is known to be noise is no difference: the path of the folder, the times
    of files, the end of a name in `TMPDIR` if it is the number of the script's process
    or a word of six or more characters that nothing given to the script holds, and the
    number of a line that the script has, in a message with the words of a shell.
  - The mode of an unreadable file with more than one name is never changed, because the
    other name can be outside of the test. Such a file is always a difference.
  - *Strict Equivalence* is `assertEquivalent()`. *Harden-on-Migrate* is
    `assertHardened(aspects*)`: the new script differs in exactly these aspects. An
    aspect that is not named fails it, and so does a named one without a difference,
    which would hide a later one. `LeftBehind` cannot be named.
  - It is no sandbox. It sees what a script writes in the folder of the test, and not
    what it writes to an absolute path elsewhere.
- **`Adversarial` fixtures (`VR-6`):** Shared execution corpus covering spaces,
  single and double quotes, literal `$()` and backticks, `*` globs, leading
  dashes (`-rf`), poisoned `CDPATH`, zero-argument `"$@"` and empty arrays
  under `set -u`, custom/restricted `$TMPDIR` (`FR-28`), and NUL-delimited
  streams on Bash tiers, replayed across the `VR-4` CI matrix. It is public, so that
  projects can test their own scripts with it. A text with a command in it creates the
  file `Adversarial.canary`, and `assertUntouched` looks for that.

### 8.2 Negative Compile Test Strategy (`VR-1`)

Two complementary test suites verify every `SR-*` and `PR-*` rule:
1. **Inline `typeCheckErrors` suite** (fast, in-suite): verifies phantom type
   mismatches (`SR-1`–`SR-2`, `SR-6`–`SR-8`, `SR-11`), macro rejections (`SR-5`,
   `SR-9`, `AR-6`), omitted targets (`PR-1`), out-of-target constructs (`PR-3`),
   richer library imports (`PR-4`), and missing capabilities (`PR-5`) - asserting
   both compile failure and key substrings of the error message.
2. **External-package `scalac` compilation tests:** small Scala snippets placed
   in an unrelated package (`package externalcaller`) compiled with full
   `scalac` via a separate test harness, confirming both post-typer `SR-3`
   forward-reference rejections (which `typeCheckErrors` misses because it
   stops after typechecking) and `private[emitsh]` visibility boundaries
   (`SR-3` constructor
   hiding, AST encapsulation, `AR-6` factory boundaries, Scala 3.3 `opaque`
   token enforcement) cannot be bypassed from outside `emitsh`.

Helpers that wrap `typeCheckErrors` are `transparent inline`: expanded after the
typer, a snippet gets no contextual `Builder`, so every script body would be
refused and negative tests would pass without testing anything. For the same
reason each negative snippet asserts a diagnostic substring.

### 8.3 Pinned Multi-Shell CI Matrix & `ShellCheck` (`VR-4`, `VR-5`)

`ci/run-matrix.sh` runs the suites in the pinned containers of `ci/shells.tsv`, with
supplementary `shellcheck`. The GitHub workflow runs the same script for every pull
request and every push to `main`, and has a job for the Bash of macOS. The
machine of that job is a throwaway one,
so the tests that could remove a wrong folder run there without a container:

| Target Tier | Pinned CI Shells (Primary Oracle) | Secondary Hygiene |
| :--- | :--- | :--- |
| **`POSIX.1-2017`** | `ubuntu:24.04` (`dash 0.5.12-6`, rejects `pipefail`), `debian:13` (`dash 0.5.12-12`, rejects `$'...'`/`read -d`), `alpine:3.24` (`busybox 1.37.0 ash`), macOS runner (`bash 3.2.57 --posix`, compat check) | `shellcheck -s sh` (secondary only; v0.12.0 silently permits `pipefail`, `$'...'`, `-nt`/`-ot`/`-ef`, while still warning on `\<`/`\>`, `read -d`, `local`) |
| **`Bash 3.2+`** | `bash:3.2` / macOS runner (`bash 3.2.57`, primary oracle rejecting Bash 4.0+), `bash:5.2` | `shellcheck -s bash` (catches SC2155, quoting regressions) |
| **Scala LTS & Eject Gate** | Pinned **Scala 3.3 LTS** compile & test leg (`NFR-1`) plus `shfmt` post-processing parity check across `VR-4` shells (`NFR-6`) | - |

---

## 9. Staged Evolution (`v1.1` Tier 2 & Refusal Registry)

- **Adding `Bash 4.4+` in v1.1:** `TargetId.Bash44` and `trait Bash44 extends Bash32`
  already sit at the top of the lattice. Adding `FR-23`–`FR-27` (`AssocArrayVar`,
  `mapfile -d ''`, `local -`, namerefs, `${v,,}`, `globstar`, optional
  `BASH_VERSINFO` guard) requires only:
  1. Adding `Target.Bash44` entrypoints and `(using Builder[Bash44, Capability])`
     operations (no new `ShFn` variance machinery is needed because `Bash44 <: Bash32`).
  2. Adding the new cases to internal `Ast.Stmt`/`Ast.WordPart` enums. For a new
     `Stmt` the Scala compiler points to every place that has to know it, because the
     checks ask `Effect.of` what a statement does and `Tree.parts` how the shell comes
     to what it holds, and both list all kinds. Where a `match` still ends with a
     default, a kind that it does not know gets the stricter answer or is only looked
     into. For a new `WordPart` this holds where a value can be read, can be missing,
     or needs Bash.
  3. Adding the `bash:4.4` CI container leg (`VR-4`).
- **Deliberate Refusal Registry (`NFR-5`):** Maintained at `docs/refusals.md`,
  recording `POSIX.1-2024` (deferred), `getopts` (deferred),
  `POSIX.1-2017 + local/pipefail` hybrid (refused), `Bash 4.3` floor (refused),
  brace expansion `{a,b}` (refused), POSIX `mktempDir` inside loops or
  multi-call `ShFn`s (refused, `PR-6`), `mktempDir` inside subshells (refused,
  `SubshellTempDir`), `readLine` inside pipelines (refused, `ReadInPipeline`),
  `mktempDir` and raw traps in Library Mode (refused, `CR-5`/`AR-8`),
  exporting `POSIX.1-2017` function locals (refused, `HygieneCollision`), and
  unchecked static guarantees (`AR-2`/`AR-6`/`IR-2` declared stdout types,
  `unsafeInline`, `unsafeLastStatus`, `unsafeNonZero`, integer overflow, delayed evaluation of
  `Expr`, out-of-bounds `ArrayVar[Num]` reads under `set +u`, raw
  `cmd(...)` bypassing capability gates, dynamic `Expr[Path]` programs skipped
  by `emitCommandGuard`, sourced files, `unsafeRawSh`/`unsafeRawExpr`, `set -e`
  conditional/subshell quirks, BusyBox applet shadowing).
- **Onboarding & Governance Docs (`NFR-3`, `NFR-5`):** `docs/onboarding.md`
  provides single-file `scala-cli` quickstarts with explicit target guidance
  (`POSIX.1-2017` for shared libraries and minimal containers; `Bash 3.2+` for
  cross-platform standalone scripts), and `CONTRIBUTING.md` documents scope
  boundaries, progressive tutorials for humans and coding agents, and
  human-accountable review standards (`VISION.md`: "Candor and humility",
  "Envisioned Future", and "Scope").

---

## 10. Requirement Traceability Matrix

| Requirement Group | Architectural Owner | Primary Enforcement Layer |
| :--- | :--- | :--- |
| **`PR-1`–`PR-5`** (No default, headers, lattice, 1-way libs, caps) | `emitsh.target.*`, `Builder[+T, +C]`, `CapSpec`, Stage 4 | `scalac` subtyping + Stage 3 defense-in-depth + `VR-4` CI |
| **`PR-6`** (No hidden runtime shims) | Compiler design & `docs/refusals.md` | `scalac` refusal + Stage 3 loop/multi-call POSIX `mktempDir` check (`RepeatedPosixTempDir`) |
| **`SR-1`–`SR-4`, `SR-6`–`SR-8`, `SR-11`** (Types, variance, spreads) | `emitsh.types.*`, `SingleCmd`, `Pipeline`, `AndOr`, Stage 3 scope/local checks | `scalac` types + Stage 3 (`DuplicateLocalVar`, `CrossScopeVarLeak`) |
| **`SR-5`, `SR-9`, `AR-6`** (Identifiers, literals, `typedLit`) | `emitsh.macros.*` (`opaque` tokens) + Stage 3 (`InvalidExitCode`, `DivisionByZero`, `HeredocCollision`) | `scalac` leaf validator macros + Stage 3 |
| **`SR-10`, `FR-1`–`FR-16`, `FR-30`, `FR-31`** (Tier 0 POSIX.1-2017) | `emitsh.ast.*`, `emitsh.dsl.*`, Stage 4 `Render` | Construction + `parseNum` + Stage 3 (`ReadInPipeline`, `NonTerminatingFallback`, `UncheckedNumRead`) + `VR-4` (`dash`, `busybox`) + `VR-6` |
| **`FR-17`–`FR-22`** (Tier 1 Bash 3.2+) | `emitsh.bash32.*`, Stage 2 split-`local`, Stage 4 `Render` | `scalac` (`Builder[Bash32, Capability]`) + Stage 3 (`TargetBoundaryViolation`) + `VR-4` (`bash 3.2.57`) |
| **`FR-23`–`FR-27`** (Tier 2 Bash 4.4+, staged v1.1) | Section 9 evolution path (`Target.Bash44` + AST enum cases) | Staged for v1.1 (`bash:4.4` CI leg) |
| **`FR-28`–`FR-29`, `AR-8`** (`mktemp`, capabilities, traps) | `Caps.mktemp`, `CapEntry`, `TempDir`, Stage 2/4 | `scalac` (`Mktemp` cap) + Stage 2/3 + `VR-6` (`$TMPDIR`) |
| **`AR-1`–`AR-5`, `AR-7`** (Templates, `ShFn`, hoist, hygiene, `Namespace`) | `Namespace`, `ShFn`, core builtins, Stage 1 `Link`, Stage 2 `Transform` | `scalac` + Stage 1/2/3 |
| **`CR-1`–`CR-6`** (4-stage pipeline, errors, config, deterministic render) | `emitsh.compiler.*` (`Link`, `Transform`, `Verify`, `Render`) | Unit & determinism tests (`VR-2`) |
| **`IR-1`–`IR-4`** (Library mode, `source`, `externShFn`, `unsafeRawSh`, diff) | `Library`, `Source`/`CallExternFn`/`RawSh`, `DiffRunner` | Benchmark 5 + `VR-2`/`VR-4` |
| **`VR-1`–`VR-7`** (Negative compile, unit, shell, CI, adversarial, host) | `emitsh-test` (`HostAssert`, `ShRunner`, `Adversarial`, `ShellMatrix`) | `scalac` external tests + CI matrix (`VR-4`/`VR-5`/`VR-6`) |
| **`NFR-1`–`NFR-6`** (Scala 3.3 LTS, zero deps, onboarding, candor, eject) | Zero-dep `emitsh-core`, `docs/`, `CompileConfig`, CI LTS & `shfmt` gate | Scala 3.3 LTS CI + `docs/` + `shfmt` parity check |
