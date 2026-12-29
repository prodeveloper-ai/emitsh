# Refusals and limits

What emitsh deliberately does not do, and where its static guarantees stop (`NFR-5`).
Each milestone adds the entries it makes true; `ARCHITECTURE.md`, section 9, lists the ones planned for version 1.

| Subject | Status | Reason |
| :--- | :--- | :--- |
| A script written inside another script or block | refused | An operation that the inner target refuses would reach the outer script in silence. Define each script outside. |
| `ls \| grep && pwd` without parentheses | refused | Scala binds `&&` tighter than `\|`, and the shell the other way round. Write `(ls \| grep) && pwd`. |
| The type of what a command prints | limit | In `typedCmd[A]`, `A` is the author's claim, and emitsh does not verify it. |
| `typedCmd` in a generic helper | limit | `typedCmd` refuses a missing type, but `def tool[A <: Str](arg: String) = typedCmd[A]("tool", arg)` passes its own parameter on. `tool("x")` then compiles as a command that prints nothing. |
| `typedLit` with an opaque type, inside the scope that defines it | limit | Inside that scope Scala sees `opaque type Tag <: Str = Str` as `Str`, which `typedLit` refuses. Call it from outside the scope. |
| `null` passed as a `Builder` | limit | Scala allows it, and it defeats the checks of the target and its capabilities. An operation that writes a statement fails on it when the script is built. |
| Variables that the shell sets for its own use, such as `RANDOM`, `PWD` and `_` | refused | The shell may replace the value that a script assigns, in at least one shell of the targets. |
