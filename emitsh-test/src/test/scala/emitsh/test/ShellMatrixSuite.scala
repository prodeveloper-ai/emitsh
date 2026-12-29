package emitsh.test

import java.nio.file.Files
import org.scalatest.funsuite.AnyFunSuite

class ShellMatrixSuite extends AnyFunSuite:
  test("there is a shell for POSIX.1-2017 and one for Bash 3.2+"):
    assert(ShellMatrix.forTier("posix-2017").nonEmpty)
    assert(ShellMatrix.forTier("bash-3.2+").nonEmpty)

  for shell <- ShellMatrix.shells do
    test(s"${shell.id}: has the pinned version"):
      assume(ShellMatrix.isPinned, "the shells of this machine are not pinned")
      assert(shell.reportedVersion == shell.versionProbe.map(_._2))

    test(s"${shell.id}: runs a script with its arguments, environment, input, folder and exit status"):
      TempDir("emitsh matrix") { dir =>
        val script = dir.resolve("a script.sh")
        Files.write(
          script,
          "read -r line\nprintf '<%s>' \"$@\" \"$V\" \"$line\" \"$(pwd -P)\"\necho oops >&2\nexit 7\n".getBytes("UTF-8")
        )
        val result = shell.run(List(script.toString, "a b", "", "*"), dir, Map("V" -> "x  $y"), "typed in\n")
        assert(result == ExecResult(7, s"<a b><><*><x  $$y><typed in><$dir>", "oops\n"))
      }

    test(s"${shell.id}: any status and any value of a variable come through"):
      TempDir("emitsh values") { dir =>
        def run(text: String, env: (String, String)*) =
          shell.run(List(Files.write(dir.resolve("s.sh"), text.getBytes("UTF-8")).toString), dir, env.toMap)
        assert(run("exit 255\n").exitCode == 255)
        assert(run("printf '%s' \"$V|${UNKNOWN-unset}\"", "V" -> "a='b' \"\\\n").stdout == "a='b' \"\\\n|unset")
      }

    test(s"${shell.id}: a script in a container or in CI can trap every signal, and has a process group of its own"):
      assume(shell.isIsolated, "the shell runs on this machine")
      TempDir("emitsh group") { dir =>
        val script = Files.write(
          dir.resolve("s.sh"),
          "for s in INT QUIT PIPE TERM; do trap \"echo $s\" $s; kill -$s $$; done\nif [ -d /proc ]; then read -r pid name state parent group rest </proc/$$/stat\nelse group=$(ps -o pgid= -p $$); fi\necho $((group - $$))\n".getBytes(
            "UTF-8"
          )
        )
        assert(shell.run(List(script.toString), dir) == ExecResult(0, "INT\nQUIT\nPIPE\nTERM\n0\n", ""))
      }

  test("the pinned dash of Ubuntu 24.04 refuses pipefail, which ShellCheck lets pass as sh"):
    assume(ShellMatrix.isPinned, "needs the pinned shells")
    TempDir("emitsh-oracle") { dir =>
      val script = Files.write(dir.resolve("s.sh"), "#!/bin/sh\nset -o pipefail\necho ok\n".getBytes("UTF-8"))
      val dash   = ShellMatrix.shells.find(_.id == "dash-ubuntu").get
      assert(dash.run(List(script.toString), dir).exitCode != 0)
      assert(ShellCheck.check("sh", script).map(_.exitCode).contains(0))
    }

  test("ShellCheck has the pinned version and reports an unquoted variable"):
    assume(ShellMatrix.isPinned, "needs the pinned ShellCheck")
    assert(ShellCheck.version.contains("0.12.0"))
    TempDir("emitsh-lint") { dir =>
      val script = Files.write(dir.resolve("s.sh"), "#!/bin/sh\nls $1\n".getBytes("UTF-8"))
      assert(ShellCheck.check("sh", script).exists(_.stdout.contains("SC2086")))
    }
