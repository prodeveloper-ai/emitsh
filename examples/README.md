# Examples

Scripts written with emitsh, for people who want to see one before they write one.
They are also acceptance tests, and none of them is published.

- [single-file](single-file/Greet.scala): a script in one file, run with scala-cli and without a build.
- [benchmark-launcher](benchmark-launcher/src/main/scala/launcher/Launcher.scala): a launcher that starts a tool with files that lie beside it, in a project of its own with [tests in every shell](benchmark-launcher/src/test/scala/launcher/LauncherSuite.scala).
  The [generated script](benchmark-launcher/generated/launch.sh) is committed, and a test compares it with the source.
- [benchmark-flags-config](benchmark-flags-config/src/main/scala/flagsconfig/SiteConfig.scala): a command with options, which writes a configuration file from here-documents, lets a program check it, and cleans up after itself, also at Ctrl-C.
  The [generated script](benchmark-flags-config/generated/site-config.sh) is committed, and [the tests](benchmark-flags-config/src/test/scala/flagsconfig/SiteConfigSuite.scala) send it real signals.
- [demo-libs](demo-libs/src/main/scala/demolibs/Backup.scala): a script made of two libraries that do not know each other, [Archive](demo-libs/src/main/scala/demolibs/Archive.scala) and [Checksum](demo-libs/src/main/scala/demolibs/Checksum.scala), each with a prefix for its functions.
  The [generated script and libraries](demo-libs/generated) are committed too, and [the tests](demo-libs/src/test/scala/demolibs/BackupSuite.scala) also read the libraries from a shell script without emitsh.

**An example must not depend on** the inside of emitsh: it sees what a user sees, `emitsh-core` for the script and `emitsh-test` for its tests.

**Where to start reading:** Greet.scala, then Launcher.scala, then SiteConfig.scala, then Backup.scala.
