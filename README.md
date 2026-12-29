# emitsh

A statically typed Scala 3 DSL that generates clean, portable, standalone shell scripts.

You describe a script in Scala, and emitsh writes it as an ordinary shell script.
Many mistakes that shells pass over in silence, such as missing quotes or a failed command whose result is used anyway, are refused before the script exists.
The generated script needs no Scala, no JVM and no emitsh where it runs.

> **This is a pre-release, and work in progress.**
>
> - There is no release, and nothing is on Maven Central. You build emitsh from this repository.
> - The API changes without notice. Do not build on it yet.
> - Scripts for POSIX `sh`, and for Bash 3.2 and newer, can be written and tested today. Existing shell scripts can be called from emitsh, and compared with what replaces them. The documentation is still being built.
> - There is no automatic CI on GitHub yet. The tests run on the maintainer's machine, in containers with dash, BusyBox and Bash 3.2 and 5.2. macOS is not tested yet.
> - emitsh refuses many mistakes, and not all of them. [docs/refusals.md](docs/refusals.md) lists the known limits.

## An example

```scala
import emitsh.*

val greet = Target.Posix2017.script:
  val name = define("name", capture(cmd("id", "-un")) orElse exit(1))
  run(printf("%s\n", str"Hello, $name!", allArgs))

@main def printGreet(): Unit =
  EmitSh.compile(greet) match
    case Right(shell) => print(shell)
    case Left(errors) => sys.error(errors.toList.mkString("\n"))
```

It prints this script:

```sh
#!/bin/sh
# emitsh: target=posix-2017
set -eu

name=$(id -un) || exit 1
printf '%s\n' "Hello, $name!" "$@"
```

This is [Greet.scala](examples/single-file/Greet.scala); there are longer ones in [examples](examples/README.md).

## Trying it

You need a JDK (17 or newer), [sbt](https://www.scala-sbt.org) and, for a script in a single file, [scala-cli](https://scala-cli.virtuslab.org).
Publish the library for yourself, on your machine only, and run the example:

```sh
sbt 'set ThisBuild / version := "0.1.0-SNAPSHOT"' emitshCore/publishLocal
scala-cli run examples/single-file/Greet.scala
```

## Modules

| Module | What it is for |
|---|---|
| [emitsh-core](emitsh-core/README.md) | writing scripts and compiling them |
| [emitsh-test](emitsh-test/README.md) | testing scripts, in Scala and in real shells |
| [examples](examples/README.md) | scripts to read and to start from |

## Documents

- [VISION.md](VISION.md): what emitsh is for, and what it refuses to be
- [REQUIREMENTS.md](REQUIREMENTS.md): what version 1 must do
- [ARCHITECTURE.md](ARCHITECTURE.md): how it is built
- [PLAN.md](PLAN.md): the milestones to version 1
- [CONTRIBUTING.md](CONTRIBUTING.md): how to build, test and propose a change

## Reporting problems

Please open an [issue](https://github.com/prodeveloper-ai/emitsh/issues) with the Scala code, the generated script, and the shell that ran it.
A script that does something else than its Scala code says is the most valuable report.

If you find a way to make a generated script run text from outside as a command, do not write the details into the issue: say only that you have found something, and we will find a private way to talk.

## Licence

Apache License 2.0, see [LICENSE](LICENSE).
Copyright 2026 Pawel Panasewicz.

## Building and testing

```sh
sbt testFull                                    # the suites, in the shells found on this machine
ci/run-matrix.sh                                # the suites in the pinned shells, on both Scala versions; needs podman or docker
ci/run-matrix.sh benchmarkLauncher/testFull     # Benchmark 1 alone, in the pinned shells
ci/smoke-scala-cli.sh                           # a script in a single file, against a library published for the test only; needs scala-cli
```
