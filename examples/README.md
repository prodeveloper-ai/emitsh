# Examples

Scripts written with emitsh, for people who want to see one before they write one.
They are also acceptance tests, and none of them is published.

- [single-file](single-file/Greet.scala): a script in one file, run with scala-cli and without a build.
- [benchmark-launcher](benchmark-launcher/src/main/scala/launcher/Launcher.scala): a launcher that starts a tool with files that lie beside it, in a project of its own with [tests in every shell](benchmark-launcher/src/test/scala/launcher/LauncherSuite.scala).
  The [generated script](benchmark-launcher/generated/launch.sh) is committed, and a test compares it with the source.
- [demo-libs](demo-libs/src/main/scala/demolibs/Backup.scala): a script made of two libraries that do not know each other, [Archive](demo-libs/src/main/scala/demolibs/Archive.scala) and [Checksum](demo-libs/src/main/scala/demolibs/Checksum.scala), each with a prefix for its functions.
  The [generated script and libraries](demo-libs/generated) are committed too, and [the tests](demo-libs/src/test/scala/demolibs/BackupSuite.scala) also read the libraries from a shell script without emitsh.

**An example must not depend on** the inside of emitsh: it sees what a user sees, `emitsh-core` for the script and `emitsh-test` for its tests.

**Where to start reading:** Greet.scala, then Launcher.scala, then Backup.scala.
