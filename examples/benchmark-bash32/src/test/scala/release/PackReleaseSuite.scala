package release

import java.nio.file.{Files, Path as File}
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import scala.compiletime.testing.typeCheckErrors
import emitsh.*
import emitsh.bash32.*
import emitsh.test.{ExecResult, HostAssert, Shell, ShellCheck, ShellMatrix, ShRunner, SignalTo, TempDir}

/** Benchmark 3, in every Bash of the matrix. */
class PackReleaseSuite extends AnyFunSuite, ParallelTestExecution:
  import PackRelease.script

  private val names = List("a b", "two\nlines", "*", "-rf", "$HOME", "it's", "deep/er/x", ".hidden")

  /** What a run of the script needs, with names that break careless scripts. */
  private final case class Places(tmp: File, out: File, one: File, two: File)

  private def places(f: Places => Unit): Unit =
    TempDir("emitsh release") { root =>
      def dir(name: String) = Files.createDirectories(root.resolve(name))
      val made = Places(dir("my $tmp *"), dir("-out"), dir("first one"), dir("two\nlines"))
      for source <- List(made.one, made.two); name <- names do write(source, name)
      write(made.one, ".git/config")
      f(made)
    }

  private def write(dir: File, name: String): Unit =
    val file = dir.resolve(name)
    Files.createDirectories(file.getParent)
    val _ = Files.writeString(file, s"text of $name\n")

  private def run(shell: Shell, places: Places, skip: Option[String], args: Any*)(stubs: (String, String)*) =
    val env = Map("TMPDIR" -> places.tmp.toString) ++ skip.map("SKIP" -> _)
    ShRunner.runScript(script, shell, args.map(_.toString).toList, env, stubs = stubs.toMap)

  /** The files in an archive, which the shell of the test unpacks. */
  private def packed(shell: Shell, archive: File): Set[String] =
    TempDir("emitsh unpacked") { dir =>
      val unpack = Files.writeString(dir.resolve("unpack.sh"), "mkdir all && tar -xf \"$1\" -C all\n")
      assert(ShRunner.runFile(unpack.toString, shell, dir, List(archive.toString)).exitCode == 0)
      val all  = dir.resolve("all")
      val walk = Files.walk(all)
      try
        walk.filter(Files.isRegularFile(_)).toArray.map { case f: File => all.relativize(f).toString }.toSet
      finally walk.close()
    }

  test("the script in the repository is what the source compiles to, every time"):
    val committed = String(getClass.getResourceAsStream("/pack-release.sh").readAllBytes(), "UTF-8")
    HostAssert.assertSnapshot(script, committed)
    HostAssert.assertDeterministic(script)

  test("ShellCheck finds nothing in the script"):
    assume(ShellMatrix.isPinned || ShellCheck.isAvailable, "there is no ShellCheck on this machine")
    TempDir("emitsh-release") { dir =>
      val file  = Files.writeString(dir.resolve("pack-release.sh"), HostAssert.assertCompiles(script))
      val found = ShellCheck.check("bash", file).get
      assert(found.exitCode == 0, found.stdout + found.stderr)
    }

  test("what only a newer Bash has does not compile, and neither does the script for a POSIX shell"):
    val refused = List(
      typeCheckErrors("Target.Bash32.script { val x = define(\"x\", \"a\"); emitsh.run(echo(x.toLower)) }"),
      typeCheckErrors("Target.Bash32.script { defineAssoc[Str](\"x\") }"),
      typeCheckErrors("Target.Bash32.script { mapfile(\"x\") }"),
      typeCheckErrors("Target.Posix2017.script { defineArray(\"x\", \"a\") }"),
    )
    for errors <- refused do assert(errors.nonEmpty)
    assert(refused.last.head.message.contains("requires target emitsh.target.Bash32"))
    assert(typeCheckErrors("Target.Bash32.script { defineArray(\"x\", \"a\") }") == Nil)

  for shell <- ShellMatrix.forTier("bash-3.2+") do
    test(s"every file reaches its archive, whatever it is called (${shell.id})"):
      places { p =>
        val result = run(shell, p, None, p.out, "1.20", p.one, p.two)()
        val first  = p.out.resolve("first one-1.20.tar")
        val second = p.out.resolve("two\nlines-1.20.tar")
        val lines  = s"$first: 8 files\n$second: 8 files\n2 archives, checksum "
        assert(result.exitCode == 0 && result.stderr == "" && result.stdout.startsWith(lines), result)
        assert(packed(shell, first) == names.toSet && packed(shell, second) == names.toSet)
        assert(p.tmp.toFile.list.isEmpty)
      }

    test(s"the names in SKIP are left out, as texts and not as patterns (${shell.id})"):
      places { p =>
        val result = run(shell, p, Some("*\n\na b\nx"), p.out, "2.0-beta", p.one)()
        assert(result.exitCode == 0, result)
        assert(packed(shell, p.out.resolve("first one-2.0-beta.tar")) == names.toSet -- Set("*", "a b", "deep/er/x"))
      }

    test(s"what is wrong ends the script, with nothing left behind (${shell.id})"):
      places { p =>
        val broken = "find" -> "printf './a b\\0'; exit 1"
        for
          (status, says, args, stubs) <- List(
            (64, "usage: ", List[Any](p.out, "1"), Nil),
            (64, "x[$(id)] is no version", List[Any](p.out, "x[$(id)]", p.one), Nil),
            (1, "", List[Any](p.out, "1", s"${p.one}/gone"), Nil),
            (1, s"nothing to pack in ${p.one}/.git", List[Any](p.out, "1", s"${p.one}/.git"), Nil),
            (1, s"cannot read all of ${p.one}", List[Any](p.out, "1", p.one), List(broken)),
            (2, "", List[Any](p.out, "1", p.one), List("tar" -> "echo half >&2; exit 2")),
          )
        do
          val skip   = Some("config")
          val result = run(shell, p, skip, args*)(stubs*)
          assert(result.exitCode == status && result.stdout == "" && result.stderr.contains(says), result)
          assert(p.out.toFile.list.isEmpty && p.tmp.toFile.list.isEmpty, result)
      }

    test(s"a signal leaves no temporary folder, and no archive (${shell.id})"):
      assume(shell.container.isDefined, "this runs only in the containers of ci/run-matrix.sh")
      places { p =>
        val slow   = "tar" -> "echo ready >&2; exec sleep 20"
        val env    = Map("TMPDIR" -> p.tmp.toString)
        val args   = List(p.out, "1", p.one, p.two).map(_.toString)
        val result = ShRunner.runWhile(script, shell, args, env, stubs = Map(slow)): running =>
          running.awaitOutput("ready")
          running.send(Signal.INT, SignalTo.Group)
        assert(result.exitCode == 130 && p.tmp.toFile.list.isEmpty && p.out.toFile.list.isEmpty, result)
      }
end PackReleaseSuite
