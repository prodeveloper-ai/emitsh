package emitsh.test

import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}
import java.nio.file.{Files, LinkOption, Path}
import java.nio.file.attribute.{PosixFileAttributes, PosixFilePermission}
import java.util.regex.{Matcher, Pattern}
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}
import scala.util.matching.Regex
import emitsh.ast.Script
import emitsh.compiler.CompileConfig

/** Runs an old shell script and the script that takes its place side by side, and tells where they differ (IR-4).
  * {{{
  *   val report = DiffRunner.run(Path.of("legacy/deploy.sh"), deploy, shell, args = List("a b"), stubs = Map("git" -> ""))
  *   report.assertEquivalent()
  * }}}
  * Each script runs in a folder of its own, with the same arguments, environment, input and stubs. Compared are the exit status, both
  * outputs, the calls of the stubs, and all that is in the folder afterwards: names, contents, modes and links.
  *
  * Not a difference are the folder in a path, the last part of a name in `TMPDIR` such as `work.x8Hq2p` when nothing that the script was
  * given has it, the line numbers in messages of the shell, and the times of files. A time or a process number that a script prints is
  * one: give a stub for `date`.
  *
  * What a script leaves running in the background belongs to it: the comparison waits for its end, and fails if that does not come within
  * the time limit. Give a stub for a program that is to go on.
  *
  * This is no sandbox. A script that writes to `/etc` does so: run one that you do not trust in a container.
  */
object DiffRunner:
  /** @param legacy the old script. It is copied, and the new one gets the same name, so that `$0` is alike
    * @param migrated the script that takes its place
    * @param legacyShell the shell of the old script, if it is another one. Its first line does not count
    * @param beside files that lie next to the script, such as one that it reads with `. "$(dirname "$0")/lib.sh"`
    * @param prepare fills the folder in which a script starts. It is called once for each of the two
    * @param outputs the paths in that folder that count, with all that is in them; all of it if nothing is said. A path that neither
    *   script has made is an error, because it is more likely a wrong name
    * @param stubOrder whether the order counts in which different stubs are called. Programs of a pipe start in any order, so switch
    *   it off if stubs stand in one. The calls of one stub are always compared in their order
    * @param timeLimitSeconds a script that is not at its end after this time fails the test
    */
  def run(
      legacy: Path,
      migrated: Script[?, ?],
      shell: Shell,
      args: List[String] = Nil,
      env: Map[String, String] = Map.empty,
      stdin: String = "",
      stubs: Map[String, String] = Map.empty,
      legacyShell: Option[Shell] = None,
      beside: List[Path] = Nil,
      prepare: Path => Unit = _ => (),
      outputs: List[String] = Nil,
      stubOrder: Boolean = true,
      timeLimitSeconds: Int = 60,
      config: CompileConfig = CompileConfig.default,
  ): DiffReport =
    val wanted = outputs.map(relative)
    val name   = legacy.getFileName.toString
    for file <- legacy :: beside if !Files.isRegularFile(file) do
      throw IllegalArgumentException(s"there is no file $file.")
    if beside.map(_.getFileName.toString).contains(name) then
      throw IllegalArgumentException(s"a file beside the script has its name, $name.")
    val compiled = ShRunner.shellText(migrated, config)

    // Without a blank in it, because an old script may write $0 without quotes.
    TempDir("emitsh-diff") { root =>
      // The two names have one length, so a text that is laid out by the length of a path looks alike.
      def side(folder: String, title: String, shell: Shell, script: Array[Byte]): Side =
        val place = Files.createDirectory(root.resolve(folder))
        val bin   = Files.createDirectory(place.resolve("bin"))
        val work  = Files.createDirectory(place.resolve("work"))
        val temp  = Files.createDirectory(place.resolve("tmp"))
        Files.write(bin.resolve(name), script)
        for file <- beside do Files.copy(file, bin.resolve(file.getFileName))
        prepare(work)
        val start   = Map("HOME" -> work.toString, "TMPDIR" -> temp.toString) ++ env
        val sources = (args ::: stdin :: env.values.toList ::: stubs.values.toList).map(bytes) ::: readable(bin) :::
          readable(work)
        Side(place, title, shell, String(script, ISO_8859_1), sources, bin.resolve(name).toString :: args, start)

      val old    = side("old", "the old script", legacyShell.getOrElse(shell), Files.readAllBytes(legacy))
      val fresh  = side("new", "the new script", shell, compiled.getBytes(UTF_8))
      val runs   = List(old, fresh).map(_.start(stdin, stubs, timeLimitSeconds))
      val states =
        // Both have to be at their end before the folder goes.
        try runs.map(run => Try(run.join())).map(_.get)
        // A folder that a script has closed could not be deleted.
        finally Snapshot.open(root)
      val strange = Using.resource(Files.list(root))(_.iterator.asScala.map(_.getFileName.toString).toList).toSet
      if strange != Set("old", "new") then
        throw AssertionError(
          s"a script has written outside of its folder: ${(strange -- Set("old", "new")).toList.sorted.map("../../" + _).mkString(", ")}"
        )
      states match
        case List(before, after) => DiffReport(before.result, after.result, compare(before, after, wanted, stubOrder))
        case _                   => throw IllegalStateException("there are two scripts")
    }

  private def relative(output: String): String =
    val path = Path.of(output).normalize
    if output.isEmpty || path.isAbsolute || path.startsWith("..") then
      throw IllegalArgumentException(s"the output \"$output\" is no path in the folder of the script.")
    path.toString

  /** The names and the contents of what is in a folder, as far as they can be read without a change of modes. */
  private def readable(folder: Path): List[String] =
    if !Files.isReadable(folder) || !Files.isExecutable(folder) then Nil
    else
      Using.resource(Files.list(folder))(_.iterator.asScala.toList).flatMap: file =>
        Snapshot.nameOf(file.getFileName) ::
          (if Files.isDirectory(file, LinkOption.NOFOLLOW_LINKS) then readable(file)
           else if Files.isRegularFile(file) && Files.isReadable(file) then
             List(String(Files.readAllBytes(file), ISO_8859_1))
           else Nil)

  /** One script, in the folder that it has for itself.
    *
    * @param sources all texts that the script can have a name from
    */
  private final class Side(
      place: Path,
      title: String,
      shell: Shell,
      script: String,
      sources: List[String],
      command: List[String],
      env: Map[String, String]
  ):
    /** The run starts at once, in a thread of its own. */
    def start(stdin: String, stubs: Map[String, String], seconds: Int): Started =
      var end: Try[State] = Try(throw IllegalStateException("not started"))
      val thread = Thread(() => end = Try(run(stdin, stubs, seconds)))
      thread.start()
      Started: () =>
        thread.join()
        end.get

    private def run(stdin: String, stubs: Map[String, String], seconds: Int): State =
      val limit     = System.nanoTime() + seconds * 1000000000L
      val processes = FolderProcesses(shell, place)
      var printed = List.empty[String]
      var pid     = Option.empty[Long]
      val result =
        try
          ShRunner.withStubs(stubs, shell, env, ISO_8859_1): withStubs =>
            shell.runWhile(command, place.resolve("work"), withStubs, stdin, processes.wantsGroup): running =>
              if shell.container.isEmpty then processes.group = running.pid
              if !running.hasEnded(seconds) then
                throw AssertionError(s"$title has not ended after $seconds s. It has printed:\n${running.output}")
              if !processes.await(limit) then
                throw AssertionError(
                  s"$title has ended, and something that it has started still runs after $seconds s. Give a stub for a program that is to " +
                    s"go on. It has printed:\n${running.output}"
                )
              pid = running.pid
              printed = running.rawOutputs.map(String(_, ISO_8859_1))
        catch
          case failure: Throwable =>
            processes.end()
            throw failure
      def alike(text: String) = withoutNoise(text, pid)
      val files = Snapshot.of(place).toList
      State(
        result.copy(stubInvocations =
          result.stubInvocations.map(call => StubInvocation(text(call.program), call.args.map(text)))
        ),
        alike(printed.head),
        printed.drop(1).map(text => withoutLines(alike(text))).mkString,
        result.stubInvocations.map(call => call.copy(args = call.args.map(alike))),
        files.map { (name, entry) =>
          // The two scripts themselves are not alike, but one that changes itself does something.
          val content = if name == s"bin/$ownName" && entry.content == script then "" else alike(entry.content)
          shown(alike(bytes(s"$place/") + name).stripPrefix("<folder>/")) -> entry.copy(content = content)
        }.groupMap(_._1)(_._2),
        files.map(_._1).filter(_.matches("(?s)tmp/[^/]+")).map(name => alike(bytes(s"$place/") + name)).sorted,
      )

    /** The text without what differs in every run. It holds bytes, each as one character. */
    private def withoutNoise(text: String, pid: Option[Long]): String =
      val named = text.replace(bytes(place.toString), "<folder>").replaceAll(StubFolder, "<stubs>")
      InTemp.replaceAllIn(
        named,
        found =>
          val (name, last) = (found.group(1), found.group(2))
          Regex.quoteReplacement(
            if pid.exists(_.toString == last) then s"$name<pid>"
            else if last.sizeIs >= 6 && !last.forall(_.isDigit) && !isGiven(last) then name + "*" * last.length
            else found.matched
          )
      )

    /** Whether the script can have this word from somewhere else than from chance. */
    private def isGiven(word: String): Boolean =
      sources.exists(s"(?<![A-Za-z0-9])$word(?![A-Za-z0-9])".r.findFirstIn(_).isDefined)

    /** The messages without the numbers of lines, where the shell has written them and not the script. */
    private def withoutLines(text: String): String =
      LineNumber.replaceAllIn(
        text,
        found =>
          val isLine = found.group(2).toIntOption.exists(line => line >= 1 && line <= script.count(_ == '\n') + 1)
          Regex.quoteReplacement(if isLine && OfShell.findFirstIn(found.group(3)).isDefined then
            found.group(1) + found.group(3)
          else found.matched)
      )

    /** A path as the script sees it, from the folder in which it starts. */
    private def shown(name: String): String =
      if name == "work" then "." else if name.startsWith("work/") then name.drop(5) else s"../$name"

    private val ownName    = bytes(command.head.split('/').last)
    private val LineNumber = s"(?m)^(<folder>/bin/${Pattern.quote(ownName)}: )(?:line )?(\\d+): (.*)$$".r
    private val StubFolder = Pattern.quote(bytes(place.getParent.getParent.toString)) + "/emitsh-stubs\\d+"

  /** A name such as `work.x8Hq2p` of `mktemp`, or `work.4711` with the number of the script's process. */
  private val InTemp = "(<folder>/tmp/[^/\\s'\"]*[._-])([A-Za-z0-9]+)(?![A-Za-z0-9_-])".r

  /** What the shells write after the number of a line. */
  private val OfShell =
    ("(?i)not found|No such file|nonexistent|Permission denied|not set|unbound variable|syntax error|bad substitution|cannot |" +
      "Is a directory|Illegal |bad number|arithmetic|division by|integer expression|numeric argument|unexpected operator|" +
      "read.?only|missing \\]|ambiguous redirect|end.of.file").r

  private final class Started(end: () => State):
    def join(): State = end()

  /** What a script has done, with everything alike that need not be the same.
    *
    * @param files by the path. Names in `TMPDIR` that differ only by chance are one
    * @param leftBehind the names in `TMPDIR`
    */
  private final case class State(
      result: ExecResult,
      out: String,
      err: String,
      calls: List[StubInvocation],
      files: Map[String, List[Entry]],
      leftBehind: List[String],
  )

  private def bytes(text: String): String = String(text.getBytes(UTF_8), ISO_8859_1)
  private def text(bytes: String): String = String(bytes.getBytes(ISO_8859_1), UTF_8)

  private def compare(old: State, fresh: State, outputs: List[String], stubOrder: Boolean): List[Difference] =
    def counts(path: String): Boolean =
      outputs.isEmpty || path.startsWith("../") ||
        outputs.exists(o => o.isEmpty || path == o || path.startsWith(s"$o/"))
    val names = old.files.keySet ++ fresh.files.keySet
    for output <- outputs if output.nonEmpty && !names(bytes(output)) do
      throw AssertionError(s"neither script has made \"$output\", which is given as an output.")

    def differ(aspect: Aspect, a: String, b: String): Option[Difference] =
      Option.when(a != b)(Difference(aspect, text(a), text(b)))
    def calls(list: List[StubInvocation]): String =
      list.map(c => (bytes(c.program) :: c.args).map(quoted).mkString(" ")).mkString("\n")
    val programs    = (old.calls ++ fresh.calls).map(_.program).distinct.sorted
    val callsOfEach = programs.flatMap: program =>
      differ(
        Aspect.StubCalls(program),
        calls(old.calls.filter(_.program == program)),
        calls(fresh.calls.filter(_.program == program))
      )
    val order =
      if stubOrder && callsOfEach.isEmpty then differ(Aspect.StubOrder, calls(old.calls), calls(fresh.calls)) else None
    // What only one of them leaves in TMPDIR counts as a name and not as a file.
    def isLeftByOne(path: String): Boolean = path.startsWith("../tmp/") && {
      val name = s"<folder>/tmp/${path.drop(7).takeWhile(_ != '/')}"
      old.leftBehind.count(_ == name) != fresh.leftBehind.count(_ == name)
    }
    val files = names.toList.sorted.filter(counts).filterNot(isLeftByOne).flatMap: name =>
      def state(files: Map[String, List[Entry]]) = files.get(name).fold("nothing")(_.map(_.shown).sorted.mkString("\n"))
      val isUnread = (old.files.get(name) ++ fresh.files.get(name)).flatten.exists(_.kind == Unread)
      val (a, b)   = (state(old.files), state(fresh.files))
      if isUnread then Some(Difference(Aspect.File(text(name)), text(a), text(b)))
      else differ(Aspect.File(text(name)), a, b)
    // The old script may well leave a file behind, and the new one not.
    val left = fresh.leftBehind.diff(old.leftBehind)

    differ(Aspect.ExitCode, old.result.exitCode.toString, fresh.result.exitCode.toString).toList :::
      differ(Aspect.Stdout, old.out, fresh.out).toList ::: differ(Aspect.Stderr, old.err, fresh.err).toList :::
      callsOfEach ::: order.toList ::: files :::
      Option.when(left.nonEmpty)(Difference(Aspect.LeftBehind, "", text(left.mkString("\n")))).toList

  /** A word of a call, so that its end can be seen. */
  private def quoted(word: String): String = s"'${word.replaceAll("'", Matcher.quoteReplacement("'\\''"))}'"

  /** A file, a folder or a link.
    *
    * @param content the bytes of a file, or where a link leads
    * @param isShared whether the file has another name, here or elsewhere
    */
  private final case class Entry(kind: String, mode: Int, content: String, isShared: Boolean = false):
    def shown: String = kind match
      case "link" => s"a link to $content"
      case "file" => f"a file with the mode $mode%o${if isShared then " and more than one name" else ""}\n$content"
      case Unread =>
        f"a file that is not compared: it has the mode $mode%o and more than one name, and to read it would change the mode for all of them"
      case _ => f"a $kind with the mode $mode%o"

  /** To read it, its mode would have to change, and with that the one of a file that can be anywhere. */
  private val Unread = "unread file"

  private object Snapshot:
    /** All that is in a folder, by its path in it. */
    def of(root: Path): Map[String, Entry] =
      val found = Map.newBuilder[String, Entry]
      def look(file: Path): Unit =
        val mode = Files.getAttribute(file, "unix:mode", LinkOption.NOFOLLOW_LINKS).asInstanceOf[Int] & 0xfff
        val is   = Files.readAttributes(file, classOf[PosixFileAttributes], LinkOption.NOFOLLOW_LINKS)
        val name = nameOf(root.relativize(file))
        if is.isSymbolicLink then found += name -> Entry("link", 0, nameOf(Files.readSymbolicLink(file)))
        else if is.isRegularFile then
          val isShared = Files.getAttribute(file, "unix:nlink", LinkOption.NOFOLLOW_LINKS).asInstanceOf[Int] > 1
          if isShared && !is.permissions.contains(PosixFilePermission.OWNER_READ) then
            found += name -> Entry(Unread, mode, "", isShared)
          else
            allow(file, is, PosixFilePermission.OWNER_READ)
            found += name -> Entry("file", mode, String(Files.readAllBytes(file), ISO_8859_1), isShared)
        else if is.isDirectory then
          if file != root then found += name -> Entry("folder", mode, "")
          inside(file, is).foreach(look)
        // Reading a named pipe would wait for a writer.
        else found += name -> Entry("special file", mode, "")
      look(root)
      found.result()

    /** The bytes of a path, which need not be a text. Java gives them only in the form of a URI. */
    def nameOf(path: Path): String =
      val uri   = path.toUri.getRawPath
      val whole = "%([0-9A-Fa-f]{2})".r.replaceAllIn(
        uri,
        hex => Regex.quoteReplacement(Integer.parseInt(hex.group(1), 16).toChar.toString)
      )
      val here = if path.isAbsolute then "" else nameOf(Path.of("").toAbsolutePath) + "/"
      // It gets a slash when it leads to a folder.
      val name = if path.toString.endsWith("/") then whole else whole.stripSuffix("/")
      name.stripPrefix(here)

    /** Makes every folder one that can be deleted. */
    def open(file: Path): Unit =
      val is = Files.readAttributes(file, classOf[PosixFileAttributes], LinkOption.NOFOLLOW_LINKS)
      if is.isDirectory then inside(file, is).foreach(open)

    private def inside(folder: Path, is: PosixFileAttributes): List[Path] =
      allow(
        folder, is, PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE, PosixFilePermission.OWNER_EXECUTE
      )
      Using.resource(Files.list(folder))(_.iterator.asScala.toList)

    private def allow(file: Path, is: PosixFileAttributes, wanted: PosixFilePermission*): Unit =
      val now = is.permissions.asScala.toSet
      if !wanted.forall(now) then { val _ = Files.setPosixFilePermissions(file, (now ++ wanted).asJava) }

/** Something that a script does, by which two scripts can be compared. */
enum Aspect:
  case ExitCode, Stdout, Stderr

  /** The calls of the stub of this name, with their arguments. */
  case StubCalls(program: String)

  /** The order in which different stubs are called. */
  case StubOrder

  /** What there is at this path in the folder of the script: its contents, mode, or the place that a link leads to. */
  case File(path: String)

  /** Files in `TMPDIR` that only the new script leaves there. */
  case LeftBehind

/** What the old and the new script do differently in one aspect. */
final case class Difference(aspect: Aspect, legacy: String, migrated: String):
  /** One line for a short difference, and otherwise the first line that differs. */
  def show: String =
    val (a, b) = (legacy.split("\n", -1).toList, migrated.split("\n", -1).toList)
    if a.sizeIs == 1 && b.sizeIs == 1 then s"$aspect\n    old: $legacy\n    new: $migrated"
    else
      val at = a.map(Some(_)).zipAll(b.map(Some(_)), None, None).indexWhere(_ != _)
      def line(lines: List[String]) = lines.lift(at).getOrElse("(no such line)")
      s"$aspect, where they first differ\n    old: ${line(a)}\n    new: ${line(b)}"

/** How two scripts have run, and where they differ. The two results are as the scripts gave them, with the paths of their folders. */
final case class DiffReport(legacy: ExecResult, migrated: ExecResult, differences: List[Difference]):
  /** Strict equivalence: whoever used the old script notices nothing. */
  def assertEquivalent(): Unit =
    if differences.nonEmpty then fail("the new script does something else than the old one", differences)

  /** Harden on migrate: the new script is better in these aspects, and the same in all others. For a script that no longer goes on
    * after an error:
    * {{{
    *   report.assertHardened(Aspect.ExitCode, Aspect.Stderr)
    *   assert(report.migrated.exitCode == 1)
    * }}}
    * It fails at a difference that is not named, and at a name without a difference, which would hide a later one. That the
    * new behaviour is the right one is for the test to say, with the results in `migrated`.
    */
  def assertHardened(changed: Aspect*): Unit =
    if changed.isEmpty then
      throw IllegalArgumentException("say in what the new script is better, or write assertEquivalent().")
    if changed.contains(Aspect.LeftBehind) then
      throw IllegalArgumentException("a script that leaves files in TMPDIR is not better than one that does not.")
    val (named, others) = differences.partition(d => changed.contains(d.aspect))
    if others.nonEmpty then fail("the new script differs from the old one in more than was said", others)
    val same = changed.filterNot(aspect => named.exists(_.aspect == aspect))
    if same.nonEmpty then
      throw AssertionError(
        s"the new script does the same as the old one in this, so do not name it: ${same.mkString(", ")}"
      )

  private def fail(what: String, found: List[Difference]): Nothing =
    throw AssertionError(s"$what:\n${found.map(d => s"  ${d.show}").mkString("\n")}")
