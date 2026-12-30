# Contributing to emitsh

## Building and testing

You need a JDK (17 or newer) and sbt.

```sh
sbt testFull                 # all suites, in the shells found on this machine
sbt 'scalafmtAll; scalafmtSbt'  # formats the Scala code; do it before you propose a change
ci/run-matrix.sh             # all suites in the pinned shells, on both Scala versions; needs podman or docker
ci/smoke-scala-cli.sh        # a script in a single file, with scala-cli
ci/compile-times.sh          # how long the compiler needs for the library, the examples and very long scripts
```

Run `ci/run-matrix.sh` before you open a pull request that changes code.

Wishes and bugs go to [GitHub Issues](https://github.com/prodeveloper-ai/emitsh/issues).

## Code Style

scalafmt decides the layout, and the compiler refuses unused code.
What neither can check:

- Write the indentation syntax of Scala 3, without braces and `end` markers unless a block is hard to follow.
- A comment says why, or what the shells do, and not what the code already says.
- The name of a test says the behaviour it proves, with the ID of the requirement if there is one: `CR-6: ...`.
- A golden text changes only when the output is meant to change, and the pull request says why.

## Pull Requests and Commit Messages

All changes land on `main` through **Squash and Merge**.

- Feature branches may have messy commit history (`wip`, fixups, experiments).
- The **PR title** becomes the squash commit subject on `main`.
- The **PR description** becomes the squash commit body on `main`. Keep it clean and readable as a git commit message. Put review checklists, logs, or extra discussion in PR comments instead.

### PR Title Format

```text
<type>: <imperative summary>
<type>(<scope>): <imperative summary>
```

- **Types:** `feat`, `fix`, `docs`, `test`, `refactor`, `build`, `ci`, `chore`.
- **Scope (optional):** Add a short area name only when it clarifies the subject (for example `bash32`, `testkit`, `examples`). Omit it when a change spans multiple areas or repeats the type (write `build: ...`, not `build(build): ...`).
- **Summary:** Imperative, present tense, lowercase start, no trailing period, max 65 characters (GitHub appends ` (#123)` on merge).
- **No extra prefixes:** Do not add tags like `[M3]` or `[FR-9]` to the title.

### PR Description (Squash Body)

- Explain **why** the change is needed, any non-obvious shell semantics, and any trade-offs or deliberate refusals. Do not repeat the diff.
- Optional for tiny, self-explanatory `docs` or `chore` changes.
- Add `Closes #123` on its own line at the end when the PR resolves an issue.

### Examples

```text
feat: flush heredocs at column 0 across compounds and captures

Flushes attached heredoc bodies after simple commands, compound closing
keywords (fi/done/esac/}/)), and nested $(...) captures without escaping
double quotes inside <<EOF bodies.

Closes #42
```

```text
feat(bash32): guard empty arrays under set -u
```

```text
build: scaffold emitsh-core and emitsh-test
```
