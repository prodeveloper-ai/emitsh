package demolibs

import java.nio.file.{Files, Path as File}
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import scala.compiletime.testing.typeCheckErrors
import emitsh.*
import emitsh.bash32.*
import emitsh.test.{ExecResult, HostAssert, ShellCheck, ShellMatrix, ShRunner, TempDir}

/** Benchmark 4: the script for POSIX shells in all of them, and the one for Bash in every Bash. */
class BackupSuite extends AnyFunSuite, ParallelTestExecution:
  private val folder = "my data *"

  /** A folder to pack, and one for what comes out, both with names that break careless scripts. */
  private def places(f: (File, File) => Unit): Unit =
    TempDir("emitsh backup") { root =>
      val source = Files.createDirectories(root.resolve(folder))
      Files.writeString(source.resolve("-rf"), "one\n")
      f(source, Files.createDirectories(root.resolve("-out $HOME")))
    }

  for (name, unit) <- outputs do
    test(s"$name in the repository is what the source compiles to, every time"):
      val committed = String(getClass.getResourceAsStream(s"/$name").readAllBytes(), "UTF-8")
      HostAssert.assertSnapshot(unit, committed)
      HostAssert.assertDeterministic(unit)

  test("ShellCheck finds nothing in the script and the libraries"):
    assume(ShellMatrix.isPinned || ShellCheck.isAvailable, "there is no ShellCheck on this machine")
    TempDir("emitsh-demo") { dir =>
      for (dialect, units) <- outputs.groupBy((name, _) => if name == "backup-all.sh" then "bash" else "sh") do
        val files = units.map((name, unit) => Files.writeString(dir.resolve(name), HostAssert.assertCompiles(unit)))
        val found = ShellCheck.check(dialect, files*).get
        assert(found.exitCode == 0, found.stdout + found.stderr)
    }

  test("a text is no name of a pack, and a checksum is no path"):
    val text =
      typeCheckErrors("Target.Posix2017.script { emitsh.run(Archive.pack(path(\"/\"), path(\"/\"), arg[Str](1))) }")
    val named = typeCheckErrors(
      "Target.Posix2017.script { emitsh.run(Archive.pack(path(\"/\"), path(\"/\"), arg[Archive.PackName](1))) }"
    )
    val sum = typeCheckErrors("Target.Posix2017.script { val s: Capture[Path] = capture(Checksum.of(path(\"/\"))) }")
    assert(text.map(_.message).mkString.contains("argument of type demolibs.Archive.PackName here"), text)
    assert(named == Nil)
    assert(sum.map(_.message).mkString.contains("Required: emitsh.types.AndOr[emitsh.types.Path]"), sum)

  test("a library for Bash is not used in a script for a POSIX shell, nor in a library for one"):
    val called   = typeCheckErrors("Target.Posix2017.script { emitsh.run(BashOnly.last(\"a\", \"b\")) }")
    val exported = typeCheckErrors("Target.Posix2017.library(BashOnly.last)")
    assert(called.map(_.message).mkString.contains("requires target emitsh.target.Bash32"), called)
    assert(exported.map(_.message).mkString.contains("Bash32"), exported)
    assert(typeCheckErrors("Target.Bash32.script { emitsh.run(BashOnly.last(\"a\", \"b\")) }") == Nil)
    assert(typeCheckErrors("Target.Bash32.library(BashOnly.last, Archive.nameOf)") == Nil)

  for sh <- ShellMatrix.forTier("bash-3.2+") do
    test(s"many folders are packed by the same libraries in Bash (${sh.id})"):
      places { (source, target) =>
        val other  = Files.createDirectories(source.resolveSibling("two\nlines"))
        val result = ShRunner.runScript(BackupAll.script, sh, List(target, source, other).map(_.toString))
        val sums   = List(source, other).map(f => s"$target/${f.getFileName}.tar").map(file =>
          s"$file ${Files.readString(File.of(s"$file.sum")).trim}\n"
        )
        assert(result == ExecResult(0, sums.mkString, ""))
      }

    test(s"a folder that cannot be packed is named, and the others are packed (${sh.id})"):
      places { (source, target) =>
        val gone   = s"$source/gone *"
        val result = ShRunner.runScript(BackupAll.script, sh, List(target.toString, gone, source.toString))
        assert(result.exitCode == 1 && result.stderr.endsWith(s"no backup of $gone\n"), result)
        assert(target.toFile.list.toSet == Set(s"$folder.tar", s"$folder.tar.sum"))
      }

  for sh <- ShellMatrix.forTier("posix-2017") do
    test(s"a folder is packed, and its checksum noted (${sh.id})"):
      places { (source, target) =>
        val result = ShRunner.runScript(Backup.script, sh, List(source.toString, target.toString))
        val packed = target.resolve(s"$folder.tar")
        val sum    = Files.readString(target.resolve(s"$folder.tar.sum")).trim
        assert(result == ExecResult(0, s"$packed $sum\n", ""))
        assert(sum.matches("[0-9]+") && Files.size(packed) > 0)
        assert(target.toFile.list.toSet == Set(s"$folder.tar", s"$folder.tar.sum"))
      }

    test(s"a failure of a library ends the script, and leaves nothing half done (${sh.id})"):
      places { (source, target) =>
        def run(args: String*)                = ShRunner.runScript(Backup.script, sh, args.toList)
        def fails(status: Int, args: String*) =
          val result = run(args*)
          assert(result.exitCode == status && result.stdout == "" && result.stderr.nonEmpty, result)
          assert(target.toFile.list.toList == Nil)
        fails(64, source.toString)
        fails(1, s"$source/gone", target.toString)
        fails(1, source.toString, s"$target/gone")
        val noTar =
          ShRunner.runScript(Backup.script, sh, List(source.toString, target.toString), stubs = stubsFor(sh.id))
        if stubsFor(sh.id).nonEmpty then
          assert(noTar.exitCode == 1 && noTar.stdout == "" && target.toFile.list.toList == Nil, noTar)
      }

    test(s"every function of the libraries works by itself (${sh.id})"):
      places { (source, target) =>
        // The arguments come as text here, and so does the PackName, which in a script only a function of the library gives.
        def call[A](fn: ShFn[Posix2017, Capability, A, ?], args: Any*) =
          ShRunner.runFn(fn, Target.Posix2017, sh, args.map(_.toString).toList)
        assert(call(Archive.nameOf, source) == ExecResult(0, s"$folder\n", ""))
        assert(call(Archive.nameOf, s"$source/gone").exitCode == 1)
        assert(call(Archive.pack, source, target, "a b") == ExecResult(0, s"$target/a b.tar\n", ""))
        assert(target.toFile.list.toList == List("a b.tar"))
        val file = Files.writeString(target.resolve("- data"), "one\n")
        assert(call(Checksum.of, file) == ExecResult(0, "815791956\n", ""), call(Checksum.of, file))
        assert(call(Checksum.verify, file).exitCode != 0)
        assert(call(Checksum.save, file) == ExecResult(0, "", ""))
        assert(call(Checksum.verify, file) == ExecResult(0, "", ""))
        Files.writeString(file, "two\n")
        assert(call(Checksum.verify, file) == ExecResult(1, "", ""))
      }

    test(s"a shell script without emitsh uses both libraries (${sh.id})"):
      places { (source, target) =>
        TempDir("emitsh caller") { dir =>
          for (name, unit) <- outputs do Files.writeString(dir.resolve(name), HostAssert.assertCompiles(unit))
          val caller = Files.writeString(
            dir.resolve("caller.sh"),
            """. ./archive.sh
              |. ./checksum.sh
              |file=$(archive_pack "$1" "$2" all) && checksum_save "$file" && checksum_verify "$file" && echo fine
              |checksum_verify "$2/gone" 2>/dev/null || echo "status $?"
              |""".stripMargin
          )
          val result = ShRunner.runFile(caller.toString, sh, dir, List(source.toString, target.toString))
          assert(result == ExecResult(0, "fine\nstatus 1\n", ""))
        }
      }

  /** BusyBox may run its own tar without a look at PATH. */
  private def stubsFor(shell: String): Map[String, String] =
    if shell == "busybox" then Map.empty else Map("tar" -> "echo half; exit 2")
end BackupSuite

/** A library that needs Bash. */
object BashOnly:
  given Namespace = Namespace("bash_only")

  val last = Target.Bash32.shFnVarargs[Str]("last"):
    val all = defineArray("all", allArgs)
    run(echo(all(all.length - 1)))
