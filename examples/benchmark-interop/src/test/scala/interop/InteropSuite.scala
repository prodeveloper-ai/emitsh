package interop

import java.nio.file.{Files, Path as File}
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.test.{
  Adversarial, Aspect, DiffReport, DiffRunner, ExecResult, HostAssert, Shell, ShellCheck, ShellMatrix, ShRunner, TempDir
}

/** Benchmark 5: an old script reads a library of emitsh, a new one calls old functions, and the new one is compared with the script that
  * it replaces.
  */
class InteropSuite extends AnyFunSuite, ParallelTestExecution:
  /** A file of `legacy` or `generated`: both are resources of this test. */
  private def committed(name: String): String =
    String(getClass.getResourceAsStream(s"/$name").readAllBytes(), "UTF-8")

  private def copy(name: String, folder: File): File = Files.writeString(folder.resolve(name), committed(name))

  for (name, unit) <- outputs do
    test(s"$name in the repository is what the source compiles to, every time"):
      HostAssert.assertSnapshot(unit, committed(name))
      HostAssert.assertDeterministic(unit)

  test("ShellCheck finds nothing in the script and the library"):
    assume(ShellMatrix.isPinned || ShellCheck.isAvailable, "there is no ShellCheck on this machine")
    TempDir("emitsh-interop") { dir =>
      val files = outputs.map((name, unit) => Files.writeString(dir.resolve(name), HostAssert.assertCompiles(unit)))
      val found = ShellCheck.check("sh", files*).get
      assert(found.exitCode == 0, found.stdout + found.stderr)
    }

  /** Runs the old and the new script in a folder with these log files. */
  private def compare(shell: Shell, folder: String, logs: (String, String)*)(args: String*): DiffReport =
    TempDir("emitsh legacy") { dir =>
      DiffRunner.run(
        copy("summarize.sh", dir),
        Summary.script,
        shell,
        args.toList,
        beside = List(copy("log.sh", dir)),
        prepare = work =>
          val from = Files.createDirectory(work.resolve(folder))
          for (name, text) <- logs do Files.writeString(from.resolve(name), text)
      )
    }

  for sh <- ShellMatrix.forTier("posix-2017") ++ ShellMatrix.forTier("bash-3.2+") do
    test(s"IR-4: the new script does what the old one did (${sh.id})"):
      val logs   = List("web.log" -> "a\nb\n", "db.log" -> "", "notes.txt" -> "x\n", "worker-2.log" -> "a\nb\nc\n")
      val report = compare(sh, "logs", logs*)("logs", "report.txt")
      report.assertEquivalent()
      assert(report.migrated == ExecResult(0, "[info] reading logs\n[info] wrote report.txt\n", ""))

    test(s"IR-4: the new script stops where the old one wrote a wrong report (${sh.id})"):
      val report = compare(sh, "logs", "web.log" -> "a\n")("log", "report.txt")
      report.assertHardened(Aspect.ExitCode, Aspect.Stdout, Aspect.Stderr, Aspect.File("report.txt"))
      assert(report.legacy.exitCode == 0 && report.legacy.stdout.endsWith("[info] wrote report.txt\n"))
      assert(report.migrated == ExecResult(1, "", "no folder log\n"))

    test(s"IR-4: the new script reads folders and files that the old one could not (${sh.id})"):
      val names  = Adversarial.fileNames.filterNot(_.contains('\n'))
      val logs   = names.map(name => s"$name.log" -> "a\nb\n")
      val report = compare(sh, "my logs", logs*)("my logs", "my report")
      assert(report.migrated == ExecResult(0, "[info] reading my logs\n[info] wrote my report\n", ""))
      val file = report.differences.find(_.aspect == Aspect.File("my report")).get
      assert(file.migrated.endsWith(s"\ntotal ${2 * names.size}\n") &&
        names.forall(n => file.migrated.contains(s"\n$n 2\n")))
      assert(!file.legacy.contains(s"total ${2 * names.size}\n"))

    test(s"IR-1: an old script reads the library and calls its function (${sh.id})"):
      TempDir("emitsh publish") { dir =>
        for name <- List("publish.sh", "log.sh") do copy(name, dir)
        Files.writeString(dir.resolve("names.sh"), HostAssert.assertCompiles(Names.library))
        val work = Files.createDirectory(dir.resolve("work"))
        val out  = Files.createDirectory(work.resolve("out"))
        Files.writeString(work.resolve("r"), "total 5\n")
        def publish(title: String) = ShRunner.runFile("../publish.sh", sh, work, List(title, "r", "out"))
        assert(publish("My *notes*: $(touch pwned) May!") ==
          ExecResult(0, "[info] published my-notes-touch-pwned-may.txt\n", ""))
        assert(Files.readString(out.resolve("my-notes-touch-pwned-may.txt")) == "total 5\n")
        assert(publish("...") == ExecResult(1, "", "a title needs a letter or a digit\n"))
        assert(out.toFile.list.toList == List("my-notes-touch-pwned-may.txt"))
      }
