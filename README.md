# emitsh

A statically typed Scala 3 DSL that generates clean, portable, standalone shell scripts.

**Status: in development, not usable yet.**

- [VISION.md](VISION.md): what emitsh is for, and what it refuses to be
- [REQUIREMENTS.md](REQUIREMENTS.md): what version 1 must do
- [ARCHITECTURE.md](ARCHITECTURE.md): how it is built
- [PLAN.md](PLAN.md): the milestones to version 1

## Licence

Apache License 2.0, see [LICENSE](LICENSE).
Copyright 2026 Pawel Panasewicz.

## Building

Needs a JDK (17 or newer) and sbt.

```sh
sbt emitshCoreTests/testFull   # the suites, in the shells found on this machine
ci/run-matrix.sh                # the suites in the pinned shells, on both Scala versions; needs podman or docker
```
