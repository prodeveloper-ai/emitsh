package flagsconfig

import java.nio.file.{Files, Path as File}
import emitsh.*

/** Benchmark 2: a command with options, which writes the configuration of a web site and lets a program check it before it replaces
  * the one in use. The new file takes its place in one step: whenever Ctrl-C comes, there is the old file or the new one, and never
  * a part of one.
  */
object SiteConfig:
  private val posix = Target.Posix2017

  private val usage = posix.shFn0[Str]("usage"):
    run(cmd("cat").hereDoc(hereDocLiteral(
      "EOF",
      """usage: site-config [--host NAME] [--port N] [-o FILE] [--check PROGRAM] [--] SERVER...
        |Writes the configuration of a proxy for the servers, by default to site.conf.
        |A PROGRAM gets the new file as its argument, and the old one stays if it fails.
        |""".stripMargin
    )))

  private def fail(message: Arg)(using Builder[Posix2017, Capability]): Unit =
    run(printf("site-config: %s\n", message).stdoutToStderr)
    exit(64)

  val script: Script[Posix2017, Mktemp] = posix.withCaps(Caps.mktemp).script:
    val host   = define("host", "localhost")
    val port   = define("port", 8080)
    val output = define("output", path("site.conf"))
    val check  = define("check", path("true"))

    loopWhile(argCount > 0):
      matchOn(arg[Str](1))(
        caseOf(lit("-h"), lit("--help")) { run(usage()); exit(0) },
        caseOf(lit("--host"), lit("--port"), lit("-o"), lit("--output"), lit("--check")):
          when(argCount < 2)(fail(str"${arg[Str](1)} needs a value"))
          matchOn(arg[Str](1))(
            caseOf(lit("--host"))(host   := arg[Str](2)),
            caseOf(lit("--port"))(port   := parseNum(arg[Str](2)) orElse fail(str"${arg[Str](2)} is no port")),
            caseOf(lit("--check"))(check := arg[Path](2)),
            caseOf(glob("*"))(output     := arg[Path](2)),
          )
          shift(2)
        ,
        caseOf(lit("--")) { shift(1); breakLoop() },
        caseOf(glob("-*"))(fail(str"there is no option ${arg[Str](1)}")),
        caseOf(glob("*"))(breakLoop()),
      )
    when(argCount === 0)(fail("name at least one server"))
    // In this order a number that is too large for the shell to compare is refused as well.
    when(!(port >= 1 && port <= 65535))(fail(str"$port is no port"))

    val parts = mktempDir("site-parts")
    val draft = mktempDir("site-draft")
    forEach("server", allArgs): server =>
      run(printf("    server %s;\n", server).appendStdout(parts / "servers"))

    group(Redirect.stdoutTo(draft / "site.conf")):
      run(echo("upstream site {"))
      run(cmd("sort", "-u", parts / "servers"))
      run(echo("}"))
      run(cmd("cat").hereDoc(hereDocExpanded(
        "EOF",
        str"server {\n    listen $port;\n    server_name $host;\n"
      )))
      // The names with a dollar are variables of the web server.
      run(cmd("cat").hereDoc(hereDocLiteral(
        "EOF",
        """    location / {
          |        proxy_pass http://site;
          |        proxy_set_header Host $host;
          |        proxy_set_header X-Real-IP $remote_addr;
          |    }
          |}
          |""".stripMargin
      )))

    when(!succeeds(cmd(check, draft / "site.conf").redirectStdout(parts / "log").stderrToStdout)):
      run(echo(str"site-config: $check does not accept the file:").stdoutToStderr)
      run(cmd("cat", parts / "log").stdoutToStderr)
      exit(1)
    // A temporary folder can be on another disk, and only on the same one does mv replace a file in one step.
    val next = str"$output.$shellPid"
    when(!succeeds(cmd("cp", "--", draft / "site.conf", next) && cmd("mv", "-f", "--", next, output))):
      run(cmd("rm", "-f", "--", next))
      exit(1)
    run(echo(str"$output is written"))
end SiteConfig

/** Writes the script to a file: `sbt "benchmarkFlagsConfig/run examples/benchmark-flags-config/generated/site-config.sh"`. */
@main def writeSiteConfig(file: String): Unit =
  EmitSh.compile(SiteConfig.script) match
    case Right(shell) => Files.write(File.of(file), shell.getBytes("UTF-8"))
    case Left(errors) => sys.error(errors.toList.mkString("\n"))
