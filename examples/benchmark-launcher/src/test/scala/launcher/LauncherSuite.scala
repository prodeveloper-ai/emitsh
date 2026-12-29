package launcher

import java.nio.file.{Files, Path as File}
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.test.{ExecResult, HostAssert, ShellCheck, ShellMatrix, ShRunner, StubInvocation, TempDir}

/** Benchmark 1 in every shell that a POSIX script must run in. */
class LauncherSuite extends AnyFunSuite, ParallelTestExecution:
  private val shell = HostAssert.assertCompiles(Launcher.script)
  private val stubs = Map("claude" -> "echo started; exit 9")
  private val place = "my project *"

  /** A project whose folder has a space and a star in its name, a link to its scripts, and folders for a wrong
    * CDPATH to find.
    */
  private def project(f: File => Unit): Unit =
    TempDir("emitsh launcher") { root =>
      val scripts = Files.createDirectories(root.resolve(s"$place/my scripts"))
      ShRunner.writeProgram(scripts.resolve("launch.sh"), shell)
      Files.createDirectories(root.resolve(s"decoy/$place/my scripts"))
      Files.createDirectories(root.resolve("decoy/my scripts"))
      Files.createDirectories(root.resolve("elsewhere"))
      Files.createSymbolicLink(root.resolve("link"), scripts)
      f(root)
    }

  /** The one call of the tool that is right, wherever the launcher was started from. */
  private def started(root: File, args: String*): ExecResult =
    val options = List(s"--add-dir=$root/$place/my scripts/shared", s"--settings=$root/$place/config/settings.json")
    ExecResult(9, "started\n", "", List(StubInvocation("claude", options ++ args)))

  test("the launcher in the repository is what the source compiles to"):
    val committed = String(getClass.getResourceAsStream("/launch.sh").readAllBytes(), "UTF-8")
    HostAssert.assertSnapshot(Launcher.script, committed)

  test("the launcher compiles to the same bytes every time"):
    HostAssert.assertDeterministic(Launcher.script)

  test("ShellCheck finds nothing in the launcher"):
    assume(ShellMatrix.isPinned || ShellCheck.isAvailable, "there is no ShellCheck on this machine")
    TempDir("emitsh-launcher") { dir =>
      val found = ShellCheck.check("sh", Files.write(dir.resolve("launch.sh"), shell.getBytes("UTF-8"))).get
      assert(found.exitCode == 0, found.stdout + found.stderr)
    }

  for sh <- ShellMatrix.forTier("posix-2017") do
    def launch(path: String, cwd: File, args: List[String] = Nil, env: Map[String, String] = Map.empty): ExecResult =
      ShRunner.runFile(path, sh, cwd, args, env, stubs = stubs)

    test(s"started by an absolute path (${sh.id})"):
      project(root =>
        assert(launch(s"$root/$place/my scripts/launch.sh", root.resolve("elsewhere"), List("a")) == started(root, "a"))
      )

    test(s"started by a relative path, from three places (${sh.id})"):
      project { root =>
        assert(launch(s"../$place/my scripts/launch.sh", root.resolve("elsewhere")) == started(root))
        assert(launch("my scripts/launch.sh", root.resolve(place)) == started(root))
        assert(launch("launch.sh", root.resolve(s"$place/my scripts")) == started(root))
      }

    test(s"CDPATH does not lead it astray (${sh.id})"):
      project { root =>
        val poisoned = Map("CDPATH" -> s"$root/decoy")
        assert(launch(s"$place/my scripts/launch.sh", root, env = poisoned) == started(root))
        assert(launch("my scripts/launch.sh", root.resolve(place), env = poisoned) == started(root))
      }

    test(s"started through a link to its folder, it finds the real one (${sh.id})"):
      project(root => assert(launch("link/launch.sh", root) == started(root)))

    test(s"no arguments give the tool none, and others arrive unchanged (${sh.id})"):
      project { root =>
        val file = s"$root/$place/my scripts/launch.sh"
        val args = List("", "a b", "*", "-x", "--", "$HOME", "`id`", "it's \"q\"", "two\nlines\n", "\\")
        assert(launch(file, root) == started(root))
        assert(launch(file, root, args) == started(root, args*))
      }

    test(s"when its folder is gone, it stops with status 1 and starts nothing (${sh.id})"):
      project { root =>
        // `sh -c` takes the word after the script as $0.
        val result = sh.run(List("-c", shell, s"$root/gone/launch.sh"), root)
        assert(result.exitCode == 1 && result.stdout == "" && result.stderr.contains("gone"), result)
      }

  // In these containers the pinned shell is /bin/sh itself, so the first line of the script finds it.
  for sh <- ShellMatrix.shells.filter(s => Set("dash-ubuntu", "dash-debian", "busybox")(s.id)) do
    test(s"started as a program, by its path and by its name (${sh.id})"):
      project { root =>
        val folder = s"$root/$place/my scripts"
        val caller = Files.writeString(root.resolve("caller.sh"), "exec \"$@\"\n").toString
        def launch(command: String, env: Map[String, String]) =
          ShRunner.runFile(caller, sh, root, List(command, "a b"), env, stubs = stubs)
        assert(launch(s"./$place/my scripts/launch.sh", Map.empty) == started(root, "a b"))
        assert(launch("launch.sh", Map("PATH" -> s"$folder:/usr/bin:/bin")) == started(root, "a b"))
      }
end LauncherSuite
