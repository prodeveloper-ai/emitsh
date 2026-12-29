package compiletimes

import java.io.File
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.jdk.StreamConverters.*
import scala.util.Using
import dotty.tools.dotc.Driver

/** Something to compile: its name in the table, its files, and whether it needs the classes of emitsh-core. */
final case class Subject(name: String, sources: List[Path], needsCore: Boolean)

/** Measures how long the compiler needs for emitsh-core, for each benchmark, and for generated scripts that would show a type
  * inference that explodes (NFR-4). It calls the compiler itself, so nothing that sbt has kept from an earlier run counts.
  *
  * Cold is the first compilation of a new JVM, with the start of the JVM, as when somebody builds once from the command line. Warm is
  * a compilation in a JVM that has compiled all of this several times, as in an open sbt or an IDE.
  */
object CompileTimes:
  private val ColdRuns = 3
  private val WarmUps  = 4
  private val WarmRuns = 5

  private val classpath = System.getProperty("java.class.path")

  /** What a user has on the classpath. The compiler, which the tool needs, stays out. */
  private val library =
    classpath.split(File.pathSeparator).filter(p =>
      Path.of(p).getFileName.toString.matches("scala3?-library.*\\.jar")
    ).mkString(File.pathSeparator)

  def main(args: Array[String]): Unit =
    val work = Files.createTempDirectory("emitsh-compile-times")
    try
      val core = work.resolve("core")
      // Those of the build, which build.sbt hands over.
      val options = System.getProperty("scalac.options").split(" ").toList

      def command(subject: Subject, out: Path): List[String] =
        val needed = if subject.needsCore then library + File.pathSeparator + core else library
        options ::: List("-classpath", needed, "-d", out.toString) ::: subject.sources.map(_.toString)

      def cold(subject: Subject): Double =
        inNewFolder(work): out =>
          val java = Path.of(System.getProperty("java.home"), "bin", "java").toString
          val all  = List(java, "-cp", classpath, "dotty.tools.dotc.Main") ::: command(subject, out)
          seconds:
            val status = ProcessBuilder(all*).inheritIO().start().waitFor()
            if status != 0 then sys.error(s"${subject.name} does not compile")

      def warm(subject: Subject): Double =
        inNewFolder(work): out =>
          seconds:
            if Driver().process(command(subject, out).toArray).hasErrors then
              sys.error(s"${subject.name} does not compile")

      val subjects = projects ::: generated(work)
      val _        = Files.createDirectory(core)
      if Driver().process(command(subjects.head, core).toArray).hasErrors then sys.error("emitsh-core does not compile")

      // The cold runs come first, while this JVM has nothing left to do in the background.
      val colds = subjects.map(s => if s.sources.head.startsWith(work) then Nil else List.fill(ColdRuns)(cold(s)))
      for _ <- 1 to WarmUps; s <- subjects do warm(s)
      // In rounds, so that a disturbance of the machine does not hit one subject alone.
      val warms = List.fill(WarmRuns)(subjects.map(warm)).transpose
      report(subjects, colds, warms)
    finally delete(work)

  private def report(subjects: List[Subject], colds: List[List[Double]], warms: List[List[Double]]): Unit =
    println(
      s"Scala ${dotty.tools.dotc.config.Properties.simpleVersionString}, Java ${System.getProperty("java.version")}, $processor"
    )
    println(s"Seconds: the median, and the fastest and the slowest of $ColdRuns cold and $WarmRuns warm runs.")
    println(f"${""}%-24s ${"lines"}%6s   ${"cold"}%-20s ${"warm"}%-20s")
    for ((subject, cold), warm) <- subjects.zip(colds).zip(warms) do
      val lines = subject.sources.map(Files.readAllLines(_).size).sum
      println(f"${subject.name}%-24s $lines%6d   ${summary(cold)}%-20s ${summary(warm)}%-20s".stripTrailing)

  private def summary(times: List[Double]): String =
    val sorted = times.sorted
    if times.isEmpty then "" else f"${sorted(sorted.size / 2)}%5.2f (${sorted.head}%.2f-${sorted.last}%.2f)"

  private def seconds(body: => Unit): Double =
    val start = System.nanoTime
    body
    (System.nanoTime - start) / 1e9

  /** The kind of processor, where the system tells it. */
  private def processor: String =
    val info = Path.of("/proc/cpuinfo")
    val name =
      if Files.exists(info) then
        Files.readAllLines(info).asScala.collectFirst { case s"model name$_: $name" => name.split(" w/ ").head.trim }
      else None
    s"${name.getOrElse(System.getProperty("os.arch"))}, ${Runtime.getRuntime.availableProcessors} threads"

  private def projects: List[Subject] =
    def sources(project: String) =
      Using.resource(Files.walk(Path.of(project, "src/main/scala")))(_.toScala(List))
        .filter(_.toString.endsWith(".scala")).sorted
    Subject("emitsh-core", sources("emitsh-core"), needsCore = false) ::
      List("benchmark-launcher", "benchmark-flags-config", "benchmark-bash32", "demo-libs", "benchmark-interop")
        .map(name => Subject(name, sources(s"examples/$name"), needsCore = true))

  /** Each in two sizes: where twice the size takes far more than twice the time, the compiler does too much. */
  private def generated(work: Path): List[Subject] =
    val texts = List(
      "one statement"  -> script("run(trueCmd)"),
      "150 statements" -> script((1 to 15).map(ten).mkString("\n")),
      "300 statements" -> script((1 to 30).map(ten).mkString("\n")),
      "10 levels deep" -> script(nested(10, 1)),
      "20 levels deep" -> script(nested(20, 1)),
      "50 operators"   -> script(chained(10)),
      "100 operators"  -> script(chained(20)),
    )
    texts.zipWithIndex.map { case ((name, text), i) =>
      Subject(name, List(Files.writeString(work.resolve(s"Generated$i.scala"), text)), needsCore = true)
    }

  private def script(body: String): String =
    s"""import emitsh.*
       |
       |object Generated:
       |  val script = Target.Bash32.script:
       |${body.linesIterator.map("    " + _).mkString("\n")}
       |""".stripMargin

  /** Ten statements of the kinds that a script is made of. */
  private def ten(i: Int): String =
    s"""val here$i = define("here$i", capture(pwd()) orElse exit(1))
       |val count$i = define("count$i", parseNum(envVar[Str]("COUNT").orDefault("3")) orElse exit(64))
       |val file$i = define("file$i", here$i / str"part-$$count$i.txt")
       |val names$i = emitsh.bash32.defineArray("names$i", "a b", file$i, allArgs)
       |when(isFile(file$i) && (count$i > $i || nonEmpty(file$i))):
       |  run(cmd("grep", "-q", "x", file$i) || echo(str"no x in $$file$i").stdoutToStderr)
       |.otherwise:
       |  count$i := count$i * 2 + $i
       |forEach("name$i", names$i.all): name =>
       |  run(printf("%s\\n", name).appendStdout(file$i))
       |run(cmd("sort", "-u", file$i) | cmd("tr", "a", "b").redirectStdout(here$i / "sorted"))
       |""".stripMargin

  /** Conditions, loops, branches and groups inside each other. */
  private def nested(levels: Int, level: Int): String =
    val name = s"v$level"
    val open = level % 4 match
      case 0 => s"when(argCount > $level && !isDir(path(\"/$name\"))):"
      case 1 => s"forEach(\"$name\", \"a\", str\"$$argCount-$level\", allArgs): $name =>"
      case 2 => "group(Redirect.stderrToStdout):"
      case _ => "subshell():"
    val inside =
      if levels == level then "run(echo(str\"$scriptPath is done\"))"
      else nested(levels, level + 1)
    val value = if level % 4 == 1 then name else "argCount"
    s"$open\n  run(echo(str\"level $level of $$$value\"))\n${inside.linesIterator.map("  " + _).mkString("\n")}"

  /** Five expressions, each with `length` operators that have several overloads. */
  private def chained(length: Int): String =
    def chain(operator: String, operand: Int => String) = (0 to length).map(operand).mkString(s" $operator ")
    s"""run(${chain("&&", i => if i % 2 == 0 then s"cmd(\"a$i\")" else "trueCmd")})
       |run(${chain("||", i => s"cmd(\"a$i\", $i)")})
       |run(${chain("|", i => s"cmd(\"a$i\", allArgs)")})
       |when(${chain("&&", i => s"(argCount > $i)")})(run(trueCmd))
       |run(echo(${chain("+", i => if i == 0 then "argCount" else s"$i")}))
       |""".stripMargin

  private def inNewFolder[A](work: Path)(f: Path => A): A =
    val folder = Files.createTempDirectory(work, "out")
    try f(folder)
    finally delete(folder)

  private def delete(folder: Path): Unit =
    Using.resource(Files.walk(folder))(_.toScala(List)).reverse.foreach(Files.delete)
end CompileTimes
