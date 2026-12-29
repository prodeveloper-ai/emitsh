# emitsh-core

The library itself: the types and operations a script is written with, and the compiler that turns the script into shell text.

**Who uses it:** everyone who writes a script, with `import emitsh.*`, and every wrapper library for a tool, through `emitsh.ext`.

**It must not depend on** anything but the Scala standard library, and wrappers for tools do not belong here ([AGENTS.md](../AGENTS.md)).

**Where to start reading:** [exports.scala](src/main/scala/emitsh/exports.scala) lists all that a user sees, and [EmitSh.scala](src/main/scala/emitsh/compiler/EmitSh.scala) is the entry to the compiler.
The packages are described in [ARCHITECTURE.md, section 2](../ARCHITECTURE.md#2-module--package-topology).

**Tests:** the suites here check types, macros and what another package can reach.
Those that check errors of the compiler or run scripts are in [emitsh-test](../emitsh-test/README.md), whose helpers they need.
