package emitsh

import org.scalatest.funsuite.AnyFunSuite
import emitsh.ast.{AndOr as AndOrNode, ArgItem, Fd, Pipeline as PipelineNode, Redirect, Stmt, Word, WordPart}
import emitsh.Fixtures.*
import emitsh.target.CapEntry
import emitsh.types.RedirectableCmd

/** What the public operations build, seen from inside the package. */
class ConstructionSuite extends AnyFunSuite:
  private val a = ext.typedCmd[Str]("a")
  private val b = ext.silentCmd("b")

  private def node(program: String, redirects: Redirect*): PipelineNode.Cmd =
    PipelineNode.Cmd(Nil, Word.lit(program), Nil, redirects.toList)
  private def single(program: String): AndOrNode = AndOrNode.Single(node(program))

  test("a command keeps its program and its arguments, one word each unless it is a spread"):
    val command = ext.typedCmd[Str](file, "two words", 3, fileVar, envVar[Path]("HOME"), firstArg, allArgs)
    val words   = List(
      Word.lit("two words"),
      Word.lit("3"),
      Word(WordPart.VarRef("file", Some(fileVar.ownerScopeId))),
      Word(WordPart.VarRef("HOME", None)),
      Word(WordPart.SpecialParam("1", None)),
    )
    assert(command.node ==
      PipelineNode.Cmd(Nil, Word.lit("/etc/hosts"), words.map(ArgItem.Single(_)) :+ ArgItem.AllPositional, Nil))

  test("redirections stay in the order they were written"):
    val out      = Redirect.ToFile(Fd.Stdout, file.word, append = false)
    val errToOut = Redirect.Dup(Fd.Stderr, Fd.Stdout)
    assert(a.redirectStdout(file).stderrToStdout.node == node("a", out, errToOut))
    assert(a.stderrToStdout.redirectStdout(file).node == node("a", errToOut, out))
    assert(a.redirectAllTo(file).node == node("a", out, errToOut))
    assert(a.discardAll.node == node("a", Redirect.ToFile(Fd.Stdout, Word.lit("/dev/null"), append = false), errToOut))

  test("each redirection has its own node, on all three kinds of command"):
    val append   = Redirect.ToFile(Fd.Stdout, file.word, append = true)
    val err      = Redirect.ToFile(Fd.Stderr, file.word, append = false)
    val in       = Redirect.FromFile(Fd.Stdin, file.word)
    val outToErr = Redirect.Dup(Fd.Stdout, Fd.Stderr)
    val errToOut = Redirect.Dup(Fd.Stderr, Fd.Stdout)
    val close    = Redirect.Close(Fd.Stdout)
    val custom   = Redirect.Dup(Fd.Custom(3), Fd.Stdout)
    assert(a.redirectStderr(file).stdinFrom(file).appendStdout(file).node == node("a", err, in, append))
    assert(a.stdoutToStderr.closeStdout.redirectStderr(file).stdinFrom(file).appendStdout(file).node ==
      node("a", outToErr, close, err, in, append))
    assert(a.closeStdout.stdoutToStderr.redirectFd(customFd).node == node("a", close, outToErr, custom))
    assert(
      a.stderrToStdout.stdoutToStderr.closeStdout.redirectStderr(file).stdinFrom(file).appendStdout(file)
        .redirectFd(customFd).node
        == node("a", errToOut, outToErr, close, err, in, append, custom)
    )

  test("a call of an external function and read take redirections like a command"):
    val out = Redirect.ToFile(Fd.Stdout, file.word, append = false)
    val in  = Redirect.FromFile(Fd.Stdin, file.word)
    def call(redirects: Redirect*) = PipelineNode.CallExternFn("legacy", Nil, redirects.toList)
    def read(redirects: Redirect*) = PipelineNode.ReadInto("line", fileVar.ownerScopeId, false, false, redirects.toList)
    val errToOut = Redirect.Dup(Fd.Stderr, Fd.Stdout)
    assert(new RedirectableCmd[Str](call()).redirectStdout(file).stderrToStdout.node == call(out, errToOut))
    assert(new RedirectableCmd[Str](call()).stderrToStdout.redirectStdout(file).node == call(errToOut, out))
    assert(new RedirectableCmd[Silent](read()).stdinFrom(file).redirectStdout(file).node == read(in, out))
    assert(new RedirectableCmd[Silent](read()).stdinFrom(file).ast == AndOrNode.Single(read(in)))

  test("pipes and lists keep the grouping of the Scala expression"):
    assert((a | b).ast == AndOrNode.Single(PipelineNode.Pipe(node("a"), node("b"))))
    assert((b && a).ast == AndOrNode.And(single("b"), single("a")))
    assert((a && b).ast == AndOrNode.And(single("a"), single("b")))
    assert((a || (b && a)).ast == AndOrNode.Or(single("a"), AndOrNode.And(single("b"), single("a"))))

  test("a script holds its target, its capabilities and its statements in order"):
    val script = Target.Bash32.withCaps(Caps.mktemp).script:
      emitsh.run(a)
      nested:
        bashOp(b)
        mktempOp(a && b)
    assert(script.targetId == TargetId.Bash32)
    assert(script.capIds == Vector("mktemp"))
    assert(script.main == List(Stmt.Run(a.ast), Stmt.Run(b.ast), Stmt.Run((a && b).ast)))

  test("a nested block has a scope of its own under the same root"):
    var scopes = List.empty[(ast.ScopeId, ast.ScopeId)]
    def note()(using b: Builder[Posix2017, Capability]): Unit = scopes :+= (b.rootScopeId, b.scopeId)
    val script = Target.Posix2017.script:
      note()
      nested(note())
      nested(note())
    assert(scopes.map(_._1).distinct == List(script.rootScopeId))
    assert(scopes.head._2 == script.rootScopeId)
    assert(scopes.map(_._2).distinct.size == 3)

  test("the fallback of a capture is kept with it, and does not run in the block around it"):
    var kept = Option.empty[WithFallback[Str]]
    val script = Target.Posix2017.script:
      kept = Some(capture(a) orElse emitsh.run(b))
    assert(kept.map(f => (f.capture.commands, f.fallback)) == Some((a.ast, List(Stmt.Run(b.ast)))))
    assert(script.main == Nil)

  test("capabilities are sorted and listed once, whatever the order they are combined in"):
    val zip = new CapSpec[Capability](Set(CapEntry("zip")))
    val awk = new CapSpec[Capability](Set(CapEntry("awk")))
    assert((zip & Caps.mktemp & awk & zip).ids == Vector("awk", "mktemp", "zip"))
    assert((awk & (Caps.mktemp & zip)).ids == Vector("awk", "mktemp", "zip"))
    assert(Caps.none.ids == Vector.empty)

  test("two startup checks under one id are both kept, in either order, and the id is listed once"):
    val gnu     = new CapSpec[Capability](Set(CapEntry("timeout", Some(a.ast))))
    val busybox = new CapSpec[Capability](Set(CapEntry("timeout", Some(b.ast))))
    val bare    = new CapSpec[Capability](Set(CapEntry("timeout")))
    assert((gnu & busybox).entries.flatMap(_.startupCheck) == Set(a.ast, b.ast))
    assert((gnu & busybox).entries == (busybox & gnu).entries)
    assert((bare & gnu).entries.flatMap(_.startupCheck) == Set(a.ast))
    assert((gnu & bare & busybox).ids == Vector("timeout"))

  test("a declared capability keeps its startup check"):
    val declared = ext.declareCapability[externalcaller.Timeout]("timeout", Some(a && b))
    assert(declared.entries == Set(CapEntry("timeout", Some((a && b).ast))))
