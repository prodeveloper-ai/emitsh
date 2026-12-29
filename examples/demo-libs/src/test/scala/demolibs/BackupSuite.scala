package demolibs

import java.nio.file.{Files, Path as File}
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import scala.compiletime.testing.typeCheckErrors
import emitsh.*
import emitsh.test.{ExecResult, HostAssert, ShellCheck, ShellMatrix, ShRunner, TempDir}

/** Benchmark 4, the half for POSIX, in every shell that a POSIX script must run in. */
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
      val files = outputs.map((name, unit) => Files.writeString(dir.resolve(name), HostAssert.assertCompiles(unit)))
      val found = ShellCheck.check("sh", files*).get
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
