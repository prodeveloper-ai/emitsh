package flagsconfig

import java.nio.file.{Files, Path as File}
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.Signal
import emitsh.test.{ExecResult, HostAssert, Shell, ShellCheck, ShellMatrix, ShRunner, SignalTo, TempDir}

/** Benchmark 2, in every shell that a POSIX script must run in. */
class SiteConfigSuite extends AnyFunSuite, ParallelTestExecution:
  import SiteConfig.script

  /** A TMPDIR and a folder for the result, both with names that break careless scripts. */
  private def places(f: (File, File) => Unit): Unit =
    TempDir("emitsh site") { root =>
      f(Files.createDirectory(root.resolve("my $tmp *")), Files.createDirectory(root.resolve("it's out")))
    }

  private def run(shell: Shell, tmp: File, stubs: Map[String, String], args: Any*): ExecResult =
    ShRunner.runScript(script, shell, args.map(_.toString).toList, Map("TMPDIR" -> tmp.toString), stubs = stubs)

  private def files(dir: File): List[String] = dir.toFile.list.toList.sorted

  /** The names of the folders without what mktemp has added. */
  private def prefixes(names: List[String]): List[String] = names.map(_.takeWhile(_ != '.'))

  private def config(port: Int, host: String, servers: String*) =
    s"""upstream site {
       |${servers.map(s => s"    server $s;\n").mkString}}
       |server {
       |    listen $port;
       |    server_name $host;
       |    location / {
       |        proxy_pass http://site;
       |        proxy_set_header Host $$host;
       |        proxy_set_header X-Real-IP $$remote_addr;
       |    }
       |}
       |""".stripMargin

  test("the script in the repository is what the source compiles to, every time"):
    val committed = String(getClass.getResourceAsStream("/site-config.sh").readAllBytes(), "UTF-8")
    HostAssert.assertSnapshot(script, committed)
    HostAssert.assertDeterministic(script)

  test("ShellCheck finds nothing in the script"):
    assume(ShellMatrix.isPinned || ShellCheck.isAvailable, "there is no ShellCheck on this machine")
    TempDir("emitsh-site") { dir =>
      val file  = Files.writeString(dir.resolve("site-config.sh"), HostAssert.assertCompiles(script))
      val found = ShellCheck.check("sh", file).get
      assert(found.exitCode == 0, found.stdout + found.stderr)
    }

  for shell <- ShellMatrix.forTier("posix-2017") do
    test(s"the options and the servers reach the file (${shell.id})"):
      places { (tmp, out) =>
        val file   = out.resolve("-site $HOME.conf")
        val result =
          run(shell, tmp, Map.empty, "--port", "80", "--host", "a $b", "-o", file, "--", "c:2", "-b:1", "c:2")
        assert(result == ExecResult(0, s"$file is written\n", ""))
        assert(Files.readString(file) == config(80, "a $b", "-b:1", "c:2"))
        assert(files(tmp) == Nil)
        val stubs  = Map("site-check" -> "grep -q 'listen 8080;' \"$1\"")
        val second = run(shell, tmp, stubs, "--check", "site-check", "--output", file, "x")
        assert(second.exitCode == 0, second)
        assert(Files.readString(file) == config(8080, "localhost", "x") && files(tmp) == Nil)
      }

    test(s"what the program says about a wrong file is shown, and the old file stays (${shell.id})"):
      places { (tmp, out) =>
        val file   = Files.writeString(out.resolve("site.conf"), "old\n")
        val stubs  = Map("site-check" -> "echo one; echo two >&2; exit 9")
        val result = run(shell, tmp, stubs, "--check", "site-check", "-o", file, "x")
        assert(result.exitCode == 1 && result.stdout == "", result)
        assert(result.stderr == "site-config: site-check does not accept the file:\none\ntwo\n")
        assert(Files.readString(file) == "old\n" && files(tmp) == Nil)
      }

    test(s"the old file stays when the copy fails or is interrupted (${shell.id})"):
      // Some builds of BusyBox, that of Ubuntu among them, have a cp of their own, which no stub can replace.
      assume(
        shell.container.isDefined || shell.id != "busybox",
        "only the pinned BusyBox is known to take the stub of cp"
      )
      places { (tmp, out) =>
        val file  = Files.writeString(out.resolve("site.conf"), "old\n")
        val fails = run(shell, tmp, Map("cp" -> "echo half >\"$3\"; exit 1"), "-o", file, "x")
        assert(fails.exitCode == 1 && fails.stdout == "", fails)
        assert(Files.readString(file) == "old\n" && files(out) == List("site.conf") && files(tmp) == Nil)
        if shell.container.isDefined then
          val ready  = tmp.resolveSibling("ready")
          val stubs  = Map("cp" -> "echo half >\"$3\"; : >\"$READY\"; exec sleep 20")
          val env    = Map("TMPDIR" -> tmp.toString, "READY" -> ready.toString)
          val result = ShRunner.runWhile(script, shell, List("-o", file.toString, "x"), env, stubs = stubs): running =>
            running.await("the copy")(Files.exists(ready))
            running.send(Signal.INT, SignalTo.Group)
          assert(result.exitCode == 130, result)
          assert(Files.readString(file) == "old\n" && files(tmp) == Nil)
      }

    test(s"wrong options are refused with status 64, and help is given with status 0 (${shell.id})"):
      places { (tmp, _) =>
        val wrong = List(
          Nil                                      -> "name at least one server",
          List("--host")                           -> "--host needs a value",
          List("--port", "a[$(touch pwned)]", "x") -> "a[$(touch pwned)] is no port",
          List("--port", "0", "x")                 -> "0 is no port",
          List("--port", "65536", "x")             -> "65536 is no port",
          List("--nothing", "x")                   -> "there is no option --nothing",
        )
        for (args, says) <- wrong do
          assert(run(shell, tmp, Map.empty, args*) == ExecResult(64, "", s"site-config: $says\n"))
        val large = run(shell, tmp, Map.empty, "--port", "99999999999999999999", "x")
        assert(large.exitCode == 64 && large.stdout == "", large)
        val help = run(shell, tmp, Map.empty, "--host", "x", "--help")
        assert(help.exitCode == 0 && help.stdout.startsWith("usage: site-config") && help.stderr == "", help)
        assert(files(tmp) == Nil)
      }

    for (signal, status) <- List(Signal.INT -> 130, Signal.TERM -> 143) do
      test(s"$signal in the middle leaves no folder, and the old file as it was (${shell.id})"):
        assume(shell.container.isDefined, "a signal goes to a process group only in the containers of ci/run-matrix.sh")
        places { (tmp, out) =>
          val file = Files.writeString(out.resolve("site.conf"), "old\n")
          // What the program prints goes to a file in one of the folders, so it gives its sign elsewhere.
          val ready  = out.resolve("ready")
          val stubs  = Map("site-check" -> "echo began; : >\"$READY\"; exec sleep 20")
          val env    = Map("TMPDIR" -> tmp.toString, "READY" -> ready.toString)
          val args   = List("--check", "site-check", "-o", file.toString, "x")
          val result = ShRunner.runWhile(script, shell, args, env, stubs = stubs): running =>
            running.await("the program that checks")(Files.exists(ready))
            assert(prefixes(files(tmp)) == List("site-draft", "site-parts"))
            running.send(signal, SignalTo.Group)
          assert(result.exitCode == status && result.stdout == "", result)
          assert(Files.readString(file) == "old\n" && files(tmp) == Nil)
        }
end SiteConfigSuite
