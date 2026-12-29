package externalcaller

import java.nio.file.{Files, Path as File}
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.bash32.*
import emitsh.test.{ExecResult, HostAssert, Shell, ShellMatrix, ShRunner, SignalTo, TempDir}

/** The same scripts written for Bash, where the cleanup keeps the folders in an array. */
class BashTrapExecutionSuite extends TrapExecutionSuite:
  override protected def target: Target[? <: Posix2017, Capability] = Target.Bash32
  override protected def shells: List[Shell]                        = ShellMatrix.forTier(target.targetId.headerId)

  private val B    = Target.Bash32.withCaps(Caps.mktemp)
  private val make = B.shFn1[Num, Silent]("make"): number =>
    val dir = mktempDir("a")
    sh(cmd("touch", dir / number))
    when(number === 9)(returnCode(9))

  /** Folders from a loop, from a function that is called often, and from one that a condition calls, also after a cd. */
  private def many(end: Builder[Bash32, Mktemp] ?=> Unit): Script[?, ?] = B.script:
    val made = defineArray[Path]("made")
    forEach("i", 1, 2, 3): i =>
      val dir = mktempDir("b")
      made.append(dir)
      sh(cmd("touch", dir / i))
      sh(make(i))
    sh(cd(path("/")))
    when(!succeeds(make(9)))(sh(echo("no")))
    forEach("dir", made.all)(dir => when(!isDir(dir))(exit(8)))
    end

  inContainers("AR-8, FR-28: folders from loops, and from functions that are called often, are all removed"): shell =>
    for name <- List("tmp", "a b", "two\nlines\n", "$(id)", "[a]") do
      assert(leavesNothing(many(()), shell, name) == ExecResult(0, "no\n", ""), name)
      assert(leavesNothing(many(exit(7)), shell, name) == ExecResult(7, "no\n", ""), name)

  inContainers("AR-8, FR-28: a signal ends a script with many folders, wherever it waits"): shell =>
    val lasts  = cmd("sh", "-c", "echo ready >&2; exec sleep 20")
    val places = List[(String, Builder[Bash32, Mktemp] ?=> Unit)](
      "a program"              -> sh(lasts),
      "a process substitution" -> whileReadNul("x", procSubIn(lasts || trueCmd))(_ => ()),
      "a loop"                 -> forEach("j", 1) { _ => mktempDir("late"); sh(lasts) },
    )
    for (place, body) <- places; (signal, status) <- List(Signal.INT -> 130, Signal.TERM -> 143, Signal.HUP -> 129) do
      TempDir("emitsh traps") { root =>
        val result = ShRunner.runWhile(many(body), shell, env = Map("TMPDIR" -> root.toString)): running =>
          running.awaitOutput("ready")
          assert(left(root).size >= 7, place)
          running.send(signal, SignalTo.Group)
        assert(result.exitCode == status && left(root) == Set.empty, (place, signal, result))
      }

  inContainers("AR-8: the folder that was made last goes first, whatever IFS is"): shell =>
    TempDir("emitsh traps") { root =>
      val script = B.script:
        forEach("i", 1, 2)(_ => { mktempDir("b"); () })
        mktempDir("a")
        define("IFS", "0123456789")
      val stubs  = Map("rm" -> "/bin/rm \"$@\"")
      val result = ShRunner.runScript(script, shell, env = Map("TMPDIR" -> root.toString), stubs = stubs)
      val names  = result.stubInvocations.map(call => File.of(call.args(2)).getFileName.toString.take(1))
      assert(result.exitCode == 0 && names == List("a", "b", "b") && left(root) == Set.empty, result)
    }

/** Traps and temporary folders in every shell: what is removed, what is left alone, and with which status the script ends. */
class TrapExecutionSuite extends AnyFunSuite, ParallelTestExecution:
  import TrapExecutionSuite.*

  // Methods, because the tests are registered before a value of a subclass is there.
  protected def target: Target[? <: Posix2017, Capability] = Target.Posix2017
  protected def shells: List[Shell]                        = ShellMatrix.shells

  private def posix(body: Builder[Posix2017, Capability] ?=> Unit): Script[?, ?] = target.script(body)
  private def tmps(body: Body): Script[?, ?] = target.withCaps(Caps.mktemp).script(body)

  private def inEveryShell(name: String)(check: Shell => Unit): Unit =
    for shell <- shells do test(s"$name (${shell.id})")(check(shell))

  /** Where something wrong could be removed, or a signal goes to a group. */
  protected def inContainers(name: String)(check: Shell => Unit): Unit =
    for shell <- shells do
      test(s"$name (${shell.id})"):
        assume(shell.isIsolated, "this runs only in the containers of ci/run-matrix.sh")
        check(shell)

  protected def left(dir: File): Set[String] = dir.toFile.list.toSet

  /** Runs the script with a TMPDIR that has things of others in it, and asserts that exactly those are there afterwards. */
  protected def leavesNothing(
      script: Script[?, ?],
      shell: Shell,
      name: String = "tmp",
      args: List[String] = Nil,
      stubs: Map[String, String] = Map.empty,
      config: CompileConfig = CompileConfig.default,
      slashes: String = "",
  ): ExecResult =
    TempDir("emitsh traps") { root =>
      val tmp    = Files.createDirectory(root.resolve(name))
      val others = List("a.abcdef", "b.ABCDEF", "a", "a.XXXXXX", "-rf")
      others.foreach(other => Files.writeString(Files.createDirectory(tmp.resolve(other)).resolve("kept"), ""))
      val result =
        ShRunner.runScript(script, shell, args, Map("TMPDIR" -> s"$tmp$slashes"), stubs = stubs, config = config)
      assert(left(tmp) == others.toSet, result)
      assert(others.forall(other => left(tmp.resolve(other)) == Set("kept")), result)
      assert(left(root) == Set(name), result)
      result
    }

  inContainers("FR-28: the folder is made in TMPDIR and removed, whatever TMPDIR is called"): shell =>
    for name <- hostileNames do
      val result = leavesNothing(tmps(twoFolders), shell, name)
      assert(result.exitCode == 0 && result.stderr == "", (name, result))
      assert(result.stdout.endsWith("both there\n"), (name, result))
    // On macOS the usual TMPDIR ends with a slash.
    for slashes <- List("/", "//") do
      assert(leavesNothing(tmps(twoFolders), shell, slashes = slashes) == ExecResult(0, "both there\n", ""), slashes)

  inContainers("FR-28: a relative TMPDIR is right after a cd, and one that cannot be used ends the script"): shell =>
    TempDir("emitsh traps") { root =>
      // A script runs in a folder of its own, so this one goes to the folder that TMPDIR is relative to.
      val script = tmps:
        sh(cd(path(root.toString)))
        val tmp = mktempDir("a")
        sh(cd(path("/")))
        sh(cmd("touch", tmp / "x"))
        sh(say("done"))
      val dir = Files.createDirectory(root.resolve("t"))
      def run(tmpdir: String) = ShRunner.runScript(script, shell, env = Map("TMPDIR" -> tmpdir))
      assert(run("t") == ExecResult(0, "done\n", ""))
      assert(run("./t/../t") == ExecResult(0, "done\n", ""))
      assert(left(dir) == Set.empty)
      for bad <- List("gone", "-rf", "t/a.XXXXXX/x") do
        val result = run(bad)
        assert(result.exitCode == 1 && result.stdout == "" && result.stderr.nonEmpty, (bad, result))
      assert(left(root) == Set("t"))
    }

  inContainers("AR-8: a new value of the variable, or a moved folder, changes nothing that others own"): shell =>
    TempDir("emitsh traps") { root =>
      val other  = Files.createDirectory(root.resolve("other"))
      val script = tmps:
        val tmp = mktempDir("a")
        tmp := path(other.toString)
      assert(leavesNothing(script, shell).exitCode == 0)
      val moved = tmps:
        val tmp = mktempDir("a")
        sh(cmd("mv", tmp, path(root.toString) / "moved"))
      assert(leavesNothing(moved, shell) == ExecResult(0, "", ""))
      assert(left(root) == Set("other", "moved"))
    }

  inContainers("AR-8: whatever a broken mktemp prints, nothing but a new folder is removed"): shell =>
    TempDir("emitsh traps") { root =>
      val kept    = Files.writeString(Files.createDirectory(root.resolve("a")).resolve("kept"), "")
      val dir     = kept.getParent.toString
      val answers = List("", "/", dir, s"$dir/", s"$dir\n/", ".", "..", "-rf", "*", s"${root}/*", "$HOME", "a.abcde")
      for (answer, status) <- answers.flatMap(a => List(a -> 0, a -> 1)) do
        val stub   = Map("mktemp" -> s"printf '%s' ${quoted(answer)}; exit $status")
        val result = ShRunner.runScript(tmps { mktempDir("a"); sh(say("on")) }, shell, stubs = stub)
        assert(result.exitCode == 1 && result.stdout == "", (answer, result))
        assert(status == 1 || result.stderr == "mktemp has made no folder a.XXXXXX\n", (answer, result))
        assert(Files.exists(kept), answer)
    }

  inContainers("AR-8: a script keeps its status, however it ends, and removes its folders"): shell =>
    for config <- List(CompileConfig.default, noErrexit) do
      for (name, body, status) <- ends do
        val result = leavesNothing(tmps { mktempDir("a"); body }, shell, config = config)
        if config == CompileConfig.default || !name.startsWith("set -e") then
          assert(status.fold(result.exitCode != 0)(_ == result.exitCode), (name, config, result))
          assert(!result.stdout.contains("went on"), (name, result))

  inContainers("AR-8: a copy of the shell that ends removes nothing"): shell =>
    val script = tmps:
      val tmp = mktempDir("a")
      subshell()(exit(0))
      define("out", capture(cmd("ls", tmp)))
      sh(cmd("ls", tmp) | cmd("cat"))
      val job = background("job", cmd("ls", tmp))
      waitFor(job)
      when(isDir(tmp))(sh(say("there"))).otherwise(sh(say("gone")))
    assert(leavesNothing(script, shell) == ExecResult(0, "there\n", ""))

  inContainers("AR-8: the last folder goes first, and a cleanup that fails keeps the status and does the rest"):
    shell =>
      if !shell.id.startsWith("busybox") then // It runs its own rm without a look at PATH.
        TempDir("emitsh traps") { root =>
          for status <- List(0, 7, 143) do
            val script = tmps:
              mktempDir("a")
              mktempDir("b")
              exit(status)
            val result = ShRunner.runScript(
              script,
              shell,
              env = Map("TMPDIR" -> root.toString),
              stubs = Map("rm" -> "/bin/rm \"$@\"; exit 3"),
            )
            assert(result.exitCode == status, result)
            assert(result.stubInvocations.map(_.args.take(2)) == List.fill(2)(List("-rf", "--")))
            assert(result.stubInvocations.map(i => File.of(i.args(2)).getFileName.toString.take(2)) == List("b.", "a."))
          assert(left(root) == Set.empty)
        }

  inContainers("AR-8: INT, TERM and HUP end the script with their status, wherever it is, and nothing is left"):
    shell =>
      for
        (place, body)    <- waiting
        (signal, status) <- List(Signal.INT -> 130, Signal.TERM -> 143, Signal.HUP -> 129)
      do interrupted(place, body, shell, signal, status, SignalTo.Group)

  inContainers("AR-8: a signal to the shell alone does the same"): shell =>
    for
      (place, body) <- waiting
      if inTheShell(place)
    do interrupted(place, body, shell, Signal.TERM, 143, SignalTo.Shell)

  private def interrupted(place: String, body: Body, shell: Shell, signal: Signal, status: Int, to: SignalTo): Unit =
    TempDir("emitsh traps") { root =>
      val script = tmps { mktempDir("a"); mktempDir("b"); body; sh(say("went on")) }
      val result = ShRunner.runWhile(script, shell, env = Map("TMPDIR" -> root.toString)): running =>
        running.awaitOutput("ready")
        assert(left(root).size >= 2, place)
        running.send(signal, to)
      assert(result.exitCode == status && !result.stdout.contains("went on"), (place, signal, to, result))
      assert(left(root) == Set.empty, (place, signal, to))
    }

  inContainers("AR-8: a name that the script has made readonly does not stop the cleanup"): shell =>
    val locks: Body = for name <- List("i", "n", "dir", "status", "TMPDIR") do sh(cmd("readonly", s"$name"))
    assert(leavesNothing(tmps { locks; mktempDir("a"); mktempDir("b") }, shell) == ExecResult(0, "", ""))
    assert(leavesNothing(tmps { sh(cmd("readonly", "i=0")); mktempDir("a"); exit(7) }, shell) == ExecResult(7, "", ""))

  inContainers("AR-8: the shell that has started the script sees that a signal has ended it"): shell =>
    TempDir("emitsh traps") { root =>
      val script = HostAssert.assertCompiles(tmps { mktempDir("a"); raise("TERM"); sh(say("went on")) })
      val file   = Files.writeString(root.resolve("script.sh"), script)
      // A shell says so of a program that a signal has ended, and says nothing of one that has status 143 by itself.
      val outer  = Files.writeString(root.resolve("outer.sh"), "$PROGRAM \"$FILE\"\necho \"status $?\"\n")
      val env    = Map("PROGRAM" -> shell.program.mkString(" "), "FILE" -> file.toString, "TMPDIR" -> root.toString)
      val result = ShRunner.runFile(outer.toString, shell, root, Nil, env)
      assert(result.stdout == "status 143\n" && result.stderr.contains("Terminated"), result)
      assert(left(root) == Set("script.sh", "outer.sh"))
    }

  inContainers("AR-8: a second signal does not stop the cleanup, nor change the status"): shell =>
    for (first, status) <- List(Some(Signal.INT) -> 130, None -> 7) do
      TempDir("emitsh traps") { root =>
        val script = tmps:
          mktempDir("a")
          when(succeeds(trueCmd))(if first.isEmpty then exit(7) else sleeps)
        val gate   = root.resolve("gate")
        val rm     = s"echo removing; while [ ! -f ${quoted(gate.toString)} ]; do sleep 0.01; done; /bin/rm \"$$@\""
        val tmp    = Files.createDirectory(root.resolve("tmp"))
        val result =
          ShRunner.runWhile(script, shell, env = Map("TMPDIR" -> tmp.toString), stubs = Map("rm" -> rm)): running =>
            for signal <- first do
              running.awaitOutput("ready")
              running.send(signal, SignalTo.Group)
            running.awaitOutput("removing")
            for signal <- List(Signal.TERM, Signal.INT, Signal.HUP) do running.send(signal, SignalTo.Group)
            val _ = Files.writeString(gate, "")
        assert(result.exitCode == status && result.stubInvocations.size == 1, result)
        assert(left(tmp) == Set.empty)
      }

  inContainers("AR-8: one signal that comes in the cleanup before it ignores signals leaves nothing"): shell =>
    val start = "_emitsh_cleanup() {\n"
    for
      (signal, status) <- List(Signal.INT -> 130, Signal.TERM -> 143, Signal.HUP -> 129)
      ending           <- List[Body](exit(0), exit(7), sh(say(envVar[Str]("NOT_THERE"))), raise("TERM"))
    do
      TempDir("emitsh traps") { root =>
        val shown = HostAssert.assertCompiles(tmps { mktempDir("a"); mktempDir("b"); ending })
        assert(shown.sliding(start.length).count(_ == start) == 1, shown)
        // Another process cannot hit this moment for sure, so the shell sends the signal to itself, once.
        val late   = s"  [ -n \"$${late-}\" ] || { late=1; kill -s $signal \"$$$$\"; }\n"
        val file   = Files.writeString(root.resolve("script.sh"), shown.replace(start, start + late))
        val tmp    = Files.createDirectory(root.resolve("tmp"))
        val result = ShRunner.runFile(file.toString, shell, root, env = Map("TMPDIR" -> tmp.toString))
        assert(result.exitCode == status, (signal, result))
        assert(left(tmp) == Set.empty, (signal, result))
      }

  inContainers("FR-15: QUIT can have a trap beside a temporary folder, and its exit removes the folder"): shell =>
    TempDir("emitsh traps") { root =>
      val script = tmps:
        mktempDir("a")
        onTrap(Signal.QUIT) { sh(say("quit")); exit(9) }
        sleeps
      val result = ShRunner.runWhile(script, shell, env = Map("TMPDIR" -> root.toString)): running =>
        running.awaitOutput("ready")
        running.send(Signal.QUIT, SignalTo.Group)
      assert(result.exitCode == 9 && result.stdout == "ready\nquit\n", result)
      assert(left(root) == Set.empty)
    }

  inEveryShell("FR-15: a trap runs at its signal, and the script goes on unless the trap ends it"): shell =>
    // Java holds QUIT back from the programs that it starts on this machine itself.
    val signals = List(Signal.INT, Signal.TERM, Signal.HUP) ::: shell.container.map(_ => Signal.QUIT).toList
    for (signal, name) <- signals.map(s => s -> s.toString) do
      val goesOn = posix:
        val seen = define("seen", 0)
        onTrap(signal)(seen := seen + 1)
        raise(name)
        raise(name)
        sh(say(str"seen $seen"))
      assert(ShRunner.runScript(goesOn, shell) == ExecResult(0, "seen 2\n", ""), name)
      val ends = posix:
        onTrap(Signal.EXIT)(sh(say("end")))
        onTrap(signal) { sh(say(name)); exit(5) }
        raise(name)
        sh(say("went on"))
      assert(ShRunner.runScript(ends, shell) == ExecResult(5, s"$name\nend\n", ""), name)

  inEveryShell("FR-15: resetTrap gives a signal its usual effect again"): shell =>
    val script = posix:
      onTrap(Signal.TERM, Signal.EXIT)(sh(say("trap")))
      raise("TERM")
      resetTrap(Signal.EXIT, Signal.TERM)
      raise("TERM")
      sh(say("went on"))
    val result = ShRunner.runScript(script, shell)
    // Some shells say on the standard error that a signal has ended them.
    assert(result.exitCode == 143 && result.stdout == "trap\n", result)

  inEveryShell("FR-15: a trap for EXIT sees the status and keeps it"): shell =>
    for (name, body, status) <- plainEnds do
      val script = posix:
        onTrap(Signal.EXIT):
          val status = defineLastStatus("status")
          sh(say(str"status $status"))
        body
      assert(ShRunner.runScript(script, shell) == ExecResult(status, s"status $status\n", ""), name)

  inEveryShell("FR-15: values of all kinds reach a trap as they are, and none is run"): shell =>
    for value <- hostileNames ::: List("", "$(touch pwned)", "'; touch pwned; '", "a\n'\nb") do
      val script = posix:
        val text = define("text", arg[Str](1))
        onTrap(Signal.EXIT):
          sh(show(text, value, str"it's $text"))
          sh(cmd("cat").hereDoc(hereDocExpanded("EOF", str"<$text>\n")))
          sh(cmd("cat").hereDoc(hereDocLiteral("EOF", "it's $given\n")))
          when(exists(path("pwned")))(sh(say("pwned")))
        exit(3)
      assert(
        ShRunner.runScript(script, shell, List(value)) ==
          ExecResult(3, s"<$value>\n<$value>\n<it's $value>\n<$value>\nit's $$given\n", ""),
        value
      )

  inEveryShell("FR-15: a failure inside a trap is not passed over"): shell =>
    for (name, body) <- failing do
      val script = posix:
        onTrap(Signal.TERM) { body; sh(say("went on")); exit(0) }
        // The status before the trap is 0, and the signal comes where the shell ignores set -e.
        when(succeeds(raising() || trueCmd))(sh(say("went on")))
        sh(say("went on"))
      val result = ShRunner.runScript(script, shell)
      assert(result.exitCode == 5 && result.stdout == "", (name, result))

  inEveryShell("FR-15: a trap that a function sets is the script's, and one in a subshell is its own"): shell =>
    val sets = P.shFn0[Silent]("sets")(onTrap(Signal.EXIT)(sh(say("end"))))
    val inFn = posix { sh(sets()); sh(say("work")) }
    assert(ShRunner.runScript(inFn, shell) == ExecResult(0, "work\nend\n", ""))
    val inside = posix:
      subshell() { onTrap(Signal.EXIT)(sh(say("inner end"))); exit(4) }
      sh(say("went on"))
    assert(ShRunner.runScript(inside, shell) == ExecResult(4, "inner end\n", ""))

  inEveryShell("CR-5: emitCommandGuard finds what is missing before anything is done"): shell =>
    val uses  = P.shFn0[Str]("uses")(sh(cmd("no-such-tool")))
    val inFn  = posix { sh(say("work")); when(isFile(path("gone")))(sh(uses())) }
    val inEnd = posix { onTrap(Signal.EXIT)(sh(cmd("no-such-tool") || trueCmd)); sh(say("work")) }
    val guard = CompileConfig(emitCommandGuard = true)
    for script <- List(inFn, inEnd) do
      assert(ShRunner.runScript(script, shell).stdout == "work\n")
      val stopped = ShRunner.runScript(script, shell, config = guard)
      assert(stopped.exitCode == 127 && stopped.stdout == "", stopped)
      assert(stopped.stderr.endsWith(": needs the command no-such-tool\n"), stopped)
      val found = ShRunner.runScript(script, shell, config = guard, stubs = Map("no-such-tool" -> ":"))
      assert(found.exitCode == 0 && found.stdout == "work\n", found)

  inEveryShell("FR-29: emitCapabilityGuard runs the check of a capability, and leaves the script as it was"): shell =>
    val guard = CompileConfig(emitCapabilityGuard = true)
    def script(check: AndOr[?]) =
      P.withCaps(ext.declareCapability[Tool]("tool", Some(check))).script(sh(cmd("cat")))
    val fine = List(trueCmd, cd(path("/")) && echo("noise"), cmd("cat"))
    for check <- fine do
      assert(ShRunner.runScript(script(check), shell, stdin = "in\n", config = guard) == ExecResult(0, "in\n", ""))
    for check <- List(falseCmd, cmd("sh", "-c", "echo no >&2; exit 3"), cmd("exit", "4"), cmd("no-such-tool")) do
      val stopped = ShRunner.runScript(script(check), shell, stdin = "in\n", config = guard)
      assert(stopped.exitCode == 127 && stopped.stdout == "", stopped)
      assert(
        stopped.stderr.endsWith(": needs the capability tool\n") && stopped.stderr.linesIterator.size == 1,
        stopped
      )

  inEveryShell("FR-29: the check of a capability can have here-documents"): shell =>
    val guard = CompileConfig(emitCapabilityGuard = true)
    def one(program: String, more: String*) = cmd(program, more*).hereDoc(hereDocLiteral("EOF", "x )\n"))
    def script(check: AndOr[?])             =
      P.withCaps(ext.declareCapability[Tool]("tool", Some(check))).script(sh(say("on")))
    for check <- List(one("cat"), one("cat") && one("grep", "x"), cmd("test", "a\nb")) do
      assert(ShRunner.runScript(script(check), shell, config = guard) == ExecResult(0, "on\n", ""))
    for check <- List(one("grep", "y"), one("cat") && one("grep", "y")) do
      assert(ShRunner.runScript(script(check), shell, config = guard).exitCode == 127)

  inEveryShell("CR-5: emitCommandGuard finds a program behind exec, and one that has the name of a function"): shell =>
    val guard = CompileConfig(emitCommandGuard = true)
    val named = P.shFn0[Str]("deploy")(sh(say("function")))
    val calls = List[Builder[Posix2017, Capability] ?=> Unit](
      sh(cmd("exec", "deploy")),
      sh(cmd("command", "exec", "deploy")),
      subshell()(sh(cmd("exec", "deploy"))),
      { sh(named()); sh(cmd("command", "deploy")) },
    )
    for call <- calls do
      val script  = posix { sh(say("on")); call }
      val stopped = ShRunner.runScript(script, shell, config = guard)
      assert(stopped.exitCode == 127 && stopped.stdout == "", stopped)
      assert(stopped.stderr.endsWith(": needs the command deploy\n"), stopped)
      val found = ShRunner.runScript(script, shell, config = guard, stubs = Map("deploy" -> "echo program"))
      assert(found.exitCode == 0 && found.stdout.endsWith("program\n"), found)

  inEveryShell("CR-5: emitCommandGuard does not stop a script that gives one command another PATH"): shell =>
    val script = posix:
      sh(cmd("mkdir", "dir"))
      sh(cmd("sh", "-c", "printf '#!/bin/sh\\necho tool\\n' >dir/late-tool; chmod +x dir/late-tool"))
      sh(cmd("late-tool").withEnv("PATH", str"./dir:${envVar[Str]("PATH")}"))
    assert(ShRunner.runScript(script, shell, config = CompileConfig(emitCommandGuard = true)) ==
      ExecResult(0, "tool\n", ""))

  inContainers("AR-8: the cleanup finds rm, whatever PATH the script has given itself"): shell =>
    for change <- List[Body](
        { define("PATH", "/nowhere"); () },
        envVar[Str]("PATH") := "/nowhere",
        unsetEnv(envVar[Str]("PATH")),
      )
    do assert(leavesNothing(tmps { mktempDir("a"); change; exit(3) }, shell) == ExecResult(3, "", ""))

  inContainers("AR-8: a signal right after mktemp leaves no folder, also with a relative TMPDIR"): shell =>
    TempDir("emitsh traps") { root =>
      val script = tmps:
        sh(cd(path(root.toString)))
        envVar[Str]("MAIN") := str"$shellPid"
        exportVar(envVar[Str]("MAIN"))
        mktempDir("a")
        sh(say("went on"))
      val stub = Map("mktemp" -> "PATH=/usr/bin:/bin mktemp \"$@\"; kill -s TERM \"$MAIN\"")
      for tmpdir <- List("t", s"$root/t") do
        Files.createDirectories(root.resolve("t"))
        val result = ShRunner.runScript(script, shell, env = Map("TMPDIR" -> tmpdir), stubs = stub)
        assert(result.exitCode == 143 && result.stdout == "", result)
        assert(left(root.resolve("t")) == Set.empty, tmpdir)
    }

  inContainers("FR-15: a trap that goes on loses nothing while the shell waits for a program"): shell =>
    val halves = cmd("sh", "-c", "printf a; kill -s TERM \"$1\"; sleep 0.1; echo b", "sh", shellPid)
    for (name, body) <- List[(String, Var[Str] => Builder[Posix2017, Capability] ?=> Unit)](
        "a program"  -> (_ => sh(halves)),
        "a capture"  -> { got => got := capture(halves); sh(say(got)) },
        "a pipe"     -> (_ => sh(halves | cmd("cat"))),
        "a subshell" -> (_ => subshell()(sh(halves))),
      )
    do
      val script = posix:
        val seen = define("seen", 0)
        val got  = define("got", "")
        onTrap(Signal.TERM)(seen := seen + 1)
        body(got)
        sh(say(str"seen $seen"))
      assert(ShRunner.runScript(script, shell) == ExecResult(0, "ab\nseen 1\n", ""), name)
end TrapExecutionSuite

object TrapExecutionSuite:
  trait Tool extends Capability

  type Body = Builder[Posix2017, Mktemp] ?=> Unit
  private val P         = Target.Posix2017
  private val noErrexit = CompileConfig(protectiveOptions = ProtectiveOptions(errexit = false))

  private def say(text: Arg)                                                    = printf("%s\n", text)
  private def show(texts: Arg*)                                                 = printf("<%s>\n", texts*)
  private def quoted(text: String)                                              = s"'${text.replace("'", "'\\''")}'"
  private def raise(signal: String)(using Builder[Posix2017, Capability]): Unit =
    sh(cmd("kill", "-s", signal, shellPid))

  private val hostileNames =
    List("a b", "it's \"q\"", "two\nlines\n", "$HOME `id` $(id)", "-rf", "*", "a.??????", "\\n\\", "~", "; ls", "[a]")

  private def twoFolders: Body =
    val a = mktempDir("a")
    val b = mktempDir("b")
    sh(cmd("touch", a / "-x", b / ".hidden"))
    sh(cmd("mkdir", a / "deep"))
    sh(cmd("ln", "-s", "/", b / "link"))
    when(isDir(a / "deep") && isDir(b))(sh(say("both there")))

  /** Every way for a script to end, and its status, or None where the shells give different ones that are not 0. */
  private def ends: List[(String, Body, Option[Int])] =
    def ending(name: String, status: Option[Int])(body: Body): (String, Body, Option[Int]) = (name, body, status)
    val stops = P.shFn0[Silent]("stops")(exit(6))
    List(
      ending("the last line", Some(0))(sh(trueCmd)),
      ending("exit 0", Some(0)) { when(isDir(path("/")))(exit(0)); sh(say("went on")) },
      ending("exit 7", Some(7)) { when(isDir(path("/")))(exit(7)); sh(say("went on")) },
      ending("exit in a function", Some(6)) { sh(stops()); sh(say("went on")) },
      ending("set -e", Some(3)) { sh(cmd("sh", "-c", "exit 3")); sh(say("went on")) },
      ending("set -e after a subshell", Some(4)) { subshell()(exit(4)); sh(say("went on")) },
      ending("a value that fails", Some(8)) {
        define("x", capture(cmd("sh", "-c", "exit 8")) orElse exit(8)); sh(say("went on"))
      },
      ending("an argument that is not there", None) { sh(trueCmd); sh(say(arg[Str](1))); sh(say("went on")) },
      ending("a variable that is not there", None) {
        sh(trueCmd); sh(say(envVar[Str]("NOT_THERE"))); sh(say("went on"))
      },
      ending("orFail", None) { sh(trueCmd); sh(say(envVar[Str]("NOT_THERE").orFail("no"))); sh(say("went on")) },
      ending("set -e: a file that is not there", None) {
        sh(trueCmd); execRedirects(Redirect.read(3, path("gone"))); sh(say("went on"))
      },
    )

  private def plainEnds: List[(String, Builder[Posix2017, Capability] ?=> Unit, Int)] = List(
    ("the last line", sh(trueCmd), 0),
    ("exit 0", exit(0), 0),
    ("exit 7", exit(7), 7),
    ("set -e", sh(cmd("sh", "-c", "exit 3")), 3),
    ("a subshell", subshell()(exit(4)), 4),
  )

  private val fails   = P.shFn0[Str]("fails") { sh(cmd("sh", "-c", "exit 5")); sh(say("went on")) }
  private val raising = P.shFn0[Str]("raising") { raise("TERM"); sh(say("went on")) }
  private val inner   = P.shFn0[Str]("inner") { subshell()(sh(cmd("sh", "-c", "exit 5"))); sh(say("went on")) }

  private def failing: List[(String, Builder[Posix2017, Capability] ?=> Unit)] = List(
    "a command"  -> sh(cmd("sh", "-c", "exit 5")),
    "a function" -> sh(fails()),
    "a subshell" -> subshell()(sh(cmd("sh", "-c", "exit 5"))),
    "both"       -> sh(inner()),
    "a group"    -> group()(sh(cmd("sh", "-c", "exit 5"))),
    "a capture"  -> { define("x", capture(fails())); () },
    "a loop"     -> forEach("i", "1")(_ => sh(fails())),
  )

  /** Something that lasts, and says so when it has begun. A signal to the group ends it. */
  private def lasts                                              = cmd("sh", "-c", "echo ready >&2; exec sleep 20")
  private def sleeps(using Builder[Posix2017, Capability]): Unit = sh(cmd("sh", "-c", "echo ready; exec sleep 20"))
  private val lasting = P.shFn0[Str]("lasting") { sh(lasts); sh(say("went on")) }

  /** The places where a signal can find a script. */
  private def waiting: List[(String, Body)] = List(
    "a program"   -> sh(lasts),
    "a condition" -> when(!succeeds(lasts))(sh(say("went on"))),
    "a list"      -> sh(lasts || say("went on")),
    "a pipe"      -> sh(lasts | cmd("cat")),
    "a capture"   -> { define("x", capture(lasts)); () },
    "a fallback"  -> { define("x", capture(lasts) orElse sh(say("went on"))); () },
    "a subshell"  -> subshell() { sh(lasts); sh(say("went on")) },
    "a function"  -> sh(lasting()),
    "a job"       -> { val job = background("job", lasts); waitFor(job) },
    "a loop"      -> { sh(say("ready")); loopWhile(succeeds(trueCmd))(sh(trueCmd)) },
    "read"        -> {
      val fifo = mktempDir("fifo")
      sh(cmd("mkfifo", fifo / "f"))
      background("job", lasts.redirectStdout(fifo / "f"))
      whileRead("line", Redirect.stdinFrom(fifo / "f"))(line => sh(say(line)))
    },
  )

  /** Where the shell itself waits. For a program in the foreground it runs a trap only when that has ended. */
  private val inTheShell = Set("a job", "a loop", "read")
end TrapExecutionSuite
