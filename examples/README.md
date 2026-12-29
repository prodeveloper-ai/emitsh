# Examples

Scripts written with emitsh, for people who want to see one before they write one.
They are also acceptance tests, and none of them is published.

- [single-file](single-file/Greet.scala): a script in one file, run with scala-cli and without a build.
  [Logs.scala](single-file/Logs.scala) is one for Bash.
- [benchmark-launcher](benchmark-launcher/src/main/scala/launcher/Launcher.scala): a launcher that starts a tool with files that lie beside it, in a project of its own with [tests in every shell](benchmark-launcher/src/test/scala/launcher/LauncherSuite.scala).
  The [generated script](benchmark-launcher/generated/launch.sh) is committed, and a test compares it with the source.
- [benchmark-flags-config](benchmark-flags-config/src/main/scala/flagsconfig/SiteConfig.scala): a command with options, which writes a configuration file from here-documents, lets a program check it, and cleans up after itself, also at Ctrl-C.
  The [generated script](benchmark-flags-config/generated/site-config.sh) is committed, and [the tests](benchmark-flags-config/src/test/scala/flagsconfig/SiteConfigSuite.scala) send it real signals.
- [benchmark-bash32](benchmark-bash32/src/main/scala/release/PackRelease.scala): a script for Bash 3.2 and newer that packs files of any name, with arrays, `[[ ]]`, NUL-delimited names and a temporary folder for each archive.
  The [generated script](benchmark-bash32/generated/pack-release.sh) is committed, and [the tests](benchmark-bash32/src/test/scala/release/PackReleaseSuite.scala) give it names with spaces, newlines and globs.
- [demo-libs](demo-libs/src/main/scala/demolibs/Backup.scala): a script made of two libraries that do not know each other, [Archive](demo-libs/src/main/scala/demolibs/Archive.scala) and [Checksum](demo-libs/src/main/scala/demolibs/Checksum.scala), each with a prefix for its functions.
  The [generated script and libraries](demo-libs/generated) are committed too, and [the tests](demo-libs/src/test/scala/demolibs/BackupSuite.scala) also read the libraries from a shell script without emitsh.
  [BackupAll](demo-libs/src/main/scala/demolibs/BackupAll.scala) uses the same two POSIX libraries in a script for Bash.
- [benchmark-interop](benchmark-interop/src/main/scala/interop/Summary.scala): a script that takes the place of [an old one](benchmark-interop/legacy/summarize.sh) and still calls [old functions](benchmark-interop/legacy/log.sh), and [a library](benchmark-interop/src/main/scala/interop/Names.scala) that [another old script](benchmark-interop/legacy/publish.sh) reads.
  The [generated script and library](benchmark-interop/generated) are committed, and [the tests](benchmark-interop/src/test/scala/interop/InteropSuite.scala) run the old and the new script side by side and compare what they do.

**An example must not depend on** the inside of emitsh: it sees what a user sees, `emitsh-core` for the script and `emitsh-test` for its tests.

**Where to start reading:** Greet.scala, then Launcher.scala, then SiteConfig.scala, then Backup.scala, then PackRelease.scala, then Summary.scala.
