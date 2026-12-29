# emitsh-test

Helpers for testing scripts: compile one and check its text or its errors, or run it in real shells with stubs in place of programs.

**Who uses it:** projects that test their own scripts, in the test framework they like, and the suites of emitsh itself.

**It must not depend on** anything but `emitsh-core`: a failed check is an `AssertionError`, so no test framework comes with it.

**Where to start reading:** [HostAssert.scala](src/main/scala/emitsh/test/HostAssert.scala) for checks without a shell, then [ShRunner.scala](src/main/scala/emitsh/test/ShRunner.scala) for running scripts.
[Running.scala](src/main/scala/emitsh/test/Running.scala) sends them signals.
[LauncherSuite.scala](../examples/benchmark-launcher/src/test/scala/launcher/LauncherSuite.scala) uses both.

**Tests:** package `emitsh.test` tests the helpers.
Package `externalcaller` holds the suites of `emitsh-core` that need them; `build.sbt` says why they are here.
