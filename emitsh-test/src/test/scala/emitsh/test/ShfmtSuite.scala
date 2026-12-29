package emitsh.test

import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}

/** That the tests run what shfmt has written when `EMITSH_SHFMT_IMAGE` asks for it, and otherwise what emitsh has. */
class ShfmtSuite extends AnyFunSuite:
  private val showsItself = Target.Posix2017.script:
    when(argCount === 0):
      sh(cmd("cat", scriptPath))

  private def text(indent: String) =
    s"""#!/bin/sh
       |# emitsh: target=posix-2017
       |set -eu
       |
       |if [ "$$#" -eq 0 ]; then
       |${indent}cat "$$0"
       |fi
       |""".stripMargin

  for shell <- ShellMatrix.forTier("posix-2017") do
    test(s"NFR-6: a script runs as shfmt has formatted it, if the run is one for that (${shell.id})"):
      val wanted = text(if Shfmt.isOn then "\t" else "  ")
      assert(ShRunner.shellText(showsItself) == wanted)
      assert(ShRunner.runScript(showsItself, shell) == ExecResult(0, wanted, ""))
