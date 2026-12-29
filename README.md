# emitsh

A statically typed Scala 3 DSL that generates clean, portable, standalone shell scripts.

**Status: in development, not usable yet.**

- [VISION.md](VISION.md): what emitsh is for, and what it refuses to be
- [REQUIREMENTS.md](REQUIREMENTS.md): what version 1 must do
- [ARCHITECTURE.md](ARCHITECTURE.md): how it is built
- [PLAN.md](PLAN.md): the milestones to version 1
- [CONTRIBUTING.md](CONTRIBUTING.md): how to build, test and propose a change

## Modules

| Module | What it is for |
|---|---|
| [emitsh-core](emitsh-core/README.md) | writing scripts and compiling them |
| [emitsh-test](emitsh-test/README.md) | testing scripts, in Scala and in real shells |
| [examples](examples/README.md) | scripts to read and to start from |

## An example

[Launcher.scala](examples/benchmark-launcher/src/main/scala/launcher/Launcher.scala) compiles to [launch.sh](examples/benchmark-launcher/generated/launch.sh).

## Licence

Apache License 2.0, see [LICENSE](LICENSE).
Copyright 2026 Pawel Panasewicz.

## Building

Needs a JDK (17 or newer) and sbt.

```sh
sbt testFull                                    # the suites, in the shells found on this machine
ci/run-matrix.sh                                # the suites in the pinned shells, on both Scala versions; needs podman or docker
ci/run-matrix.sh benchmarkLauncher/testFull     # Benchmark 1 alone, in the pinned shells
ci/smoke-scala-cli.sh                           # a script in a single file, against the published library; needs scala-cli
```
