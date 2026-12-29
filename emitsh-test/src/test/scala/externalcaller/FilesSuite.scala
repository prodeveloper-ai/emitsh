package externalcaller

import java.nio.file.{Files, Path as File}
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.test.{Adversarial, ExecResult, HostAssert, Shell, ShellMatrix, ShRunner, TempDir}

/** Loops over the files of a folder, in every shell: which files they find, and what the body can rely on. */
class FilesSuite extends AnyFunSuite, ParallelTestExecution:
  import FilesSuite.*
  import ControlFlowSuite.{posix, show}

  private def inEveryMode(name: String)(check: Shell => CompileConfig => Unit): Unit =
    for shell <- ShellMatrix.shells; (mode, config) <- NumbersSuite.modes do
      test(s"$name (${shell.id}, $mode)")(check(shell)(config))

  private def inEveryShell(name: String)(check: Shell => Unit): Unit =
    for shell <- ShellMatrix.shells do test(s"$name (${shell.id})")(check(shell))

  private def make(dir: File, names: String*): File =
    Files.createDirectories(dir)
    for name <- names do Files.writeString(dir.resolve(name), "")
    dir

  private def runIn(
      dir: File,
      script: Script[?, ?],
      shell: Shell,
      args: List[String] = Nil,
      env: Map[String, String] = Map.empty,
      config: CompileConfig = CompileConfig.default,
  ): ExecResult =
    TempDir("emitsh script") { place =>
      val file = Files.writeString(place.resolve("main.sh"), ShRunner.shellText(script, config))
      ShRunner.runFile(file.toString, shell, dir, args, env)
    }

  /** The paths that a script has printed, each with a NUL behind it. Bash sorts them by the locale of this machine. */
  private def found(result: ExecResult): Set[String] =
    assert(result.exitCode == 0 && result.stderr == "", result)
    val all = result.stdout.split("\u0000").toList.filter(_.nonEmpty)
    assert(all.distinct == all)
    all.toSet

  inEveryMode("FR-31, VR-6: files of any name in a folder of any name are found, each as one path"): shell =>
    config =>
      TempDir("emitsh files") { dir =>
        val names = Adversarial.fileNames ++ Adversarial.fileNames.map(_ + ".log")
        for name <- "plain" :: "ends\n" :: "\\*" :: "a\\b" :: "[!a]" :: Adversarial.fileNames do
          make(dir.resolve(name), names :+ ".hidden.log"*)
          for folder <- List(name, s"$name/", s"$dir/$name") do
            withClue(s"[$folder]"):
              val result = found(runIn(dir, printsAll, shell, List(folder), config = config))
              val logs   = names.filter(_.endsWith(".log")).map(n => s"log $folder/$n")
              assert(result == names.map(n => s"$folder/$n").toSet ++ logs)
              Adversarial.assertUntouched(dir)
          // Hundreds of folders of a hundred files each would fill the disk of a small machine.
          Files.list(dir.resolve(name)).forEach(Files.delete(_))
      }

  inEveryShell("FR-31: a pattern finds the names that it matches"): shell =>
    val names = List(
      "a.log", "b.log", "c.log", "-r.log", "a b.log", "it's.log", "[ab].log", "*.log", "a.txt", "A", "x", "7", "a\\b",
      "?",
      "{a,b}", "~", "!", ".hid.log", ".a", "..b"
    )
    val visible  = names.filterNot(_.startsWith("."))
    val patterns = List[(String, String => Boolean)](
      "*"                -> (_ => true),
      "**"               -> (_ => true),
      "*.log"            -> (_.endsWith(".log")),
      "?"                -> (_.length == 1),
      "?.log"            -> (_.matches("..log")),
      "[ab].log"         -> Set("a.log", "b.log"),
      "[!ab].log"        -> Set("c.log", "*.log"),
      "[!!]"             -> (n => n.length == 1 && n != "!"),
      "[[]*"             -> Set("[ab].log"),
      "[]a[]*"           -> (n => "]a[".contains(n.head)),
      "*[ ']*"           -> Set("a b.log", "it's.log"),
      "a b*"             -> Set("a b.log"),
      "it's*"            -> Set("it's.log"),
      "-*"               -> Set("-r.log"),
      "[-]*"             -> Set("-r.log"),
      "*\\*"             -> Set("a\\b"),
      "a\\*"             -> Set("a\\b"),
      "[\\]*"            -> (_ => false),
      "{a,b*"            -> Set("{a,b}"),
      "{*,b}"            -> Set("{a,b}"),
      "~*"               -> Set("~"),
      "[[:digit:]]"      -> Set("7"),
      "[[:upper:]]*"     -> Set("A"),
      "[![:alnum:]]*log" -> Set("-r.log", "[ab].log", "*.log"),
      "$(touch x*"       -> (_ => false),
      "[xyz].log"        -> (_ => false),
    )
    TempDir("emitsh files") { dir =>
      make(dir.resolve("in"), names*)
      for (pattern, matches) <- patterns do
        withClue(pattern)(assert(found(runIn(dir, printsOnly(glob(pattern)), shell, List("in"))) ==
          visible.filter(matches).map("in/" + _).toSet))
      for (pattern, matches) <- List(
          ".*"       -> List(".hid.log", ".a", "..b"),
          ".?*"      -> List(".hid.log", ".a", "..b"),
          ".?"       -> List(".a"),
          ".[!a]*"   -> List(".hid.log", "..b"),
          ".[.]"     -> Nil,
          "..*"      -> List("..b"),
          ".hid*"    -> List(".hid.log"),
          "[.]*"     -> Nil,
          "[!a]hid*" -> Nil,
        )
      do
        withClue(pattern)(assert(found(runIn(dir, printsOnly(glob(pattern)), shell, List("in"))) ==
          matches.map("in/" + _).toSet))
    }

  inEveryMode("FR-31: without a file that matches, the body does not run and the script goes on"): shell =>
    config =>
      TempDir("emitsh files") { dir =>
        make(dir.resolve("empty"))
        make(dir.resolve("others"), "a.txt", ".b.log", "log")
        make(dir, "file")
        for folder <- List("empty", "others", "file", "missing") do
          assert(
            runIn(dir, counts(glob("*.log")), shell, List(folder), config = config) ==
              ExecResult(0, "0 files, then 0\n", ""),
            folder
          )
      }

  inEveryShell("FR-31: a folder that cannot be read has no files"): shell =>
    TempDir("emitsh files") { dir =>
      make(dir.resolve("closed"), "a.log")
      val script = posix:
        sh(cmd("chmod", "0", "closed"))
        // Root reads it all the same.
        when(!isReadable(path("closed"))):
          forEachFile("file", path("closed"), glob("*.log"))(_ => exit(1))
        sh(cmd("chmod", "755", "closed"))
      assert(runIn(dir, script, shell) == ExecResult(0, "", ""))
    }

  inEveryMode("FR-31: a file with the text of the pattern as its name counts only if the pattern matches it"): shell =>
    config =>
      TempDir("emitsh files") { dir =>
        for (pattern, name, isFound) <- List(
            ("*", "*", true),
            ("?.log", "?.log", true),
            ("a*?", "a*?", true),
            ("[ab].log", "[ab].log", false),
            ("[!a]", "[!a]", false),
            ("*[ab]", "*[ab]", false),
            ("[' \"]*", "[' \"]*", false),
            ("[\\]*", "[\\]*", false),
            ("a\\[b]", "a\\[b]", false),
            ("[[]*", "[[]*", true),
            ("[]]", "[]]", false),
            ("[[:digit:]]", "[[:digit:]]", false),
            (".[a]", ".[a]", false),
          )
        do
          val folder = make(dir.resolve(s"in ${pattern.hashCode}"), name)
          val number = if isFound then 1 else 0
          assert(
            runIn(dir, counts(glob(pattern)), shell, List(folder.getFileName.toString), config = config) ==
              ExecResult(0, s"$number files, then 0\n", ""),
            pattern
          )
      }

  inEveryShell("FR-31: folders and links count, also a link that leads nowhere, and not a file that is gone"): shell =>
    TempDir("emitsh files") { dir =>
      val in = make(dir.resolve("in"), "a", "b", "z")
      Files.createDirectory(in.resolve("folder"))
      Files.createSymbolicLink(in.resolve("link"), File.of("nowhere"))
      Files.createSymbolicLink(in.resolve("?ink"), File.of("nowhere"))
      assert(found(runIn(dir, printsOnly(glob("*")), shell, List("in"))) ==
        Set("in/a", "in/b", "in/z", "in/folder", "in/link", "in/?ink"))
      assert(found(runIn(dir, printsOnly(glob("?ink")), shell, List("in"))) == Set("in/link", "in/?ink"))
      val removes = posix:
        forEachFile("file", path("in"), glob("?")): file =>
          sh(show(file))
          sh(cmd("rm", "in/b", "in/z", "in/a"))
      assert(runIn(dir, removes, shell) == ExecResult(0, "<in/a>\n", ""))
    }

  inEveryMode("FR-31: an empty path ends the script, and never stands for the root folder"): shell =>
    config =>
      val loops = List[(String, ControlFlowSuite.Body)](
        "a variable"            -> { val dir = define("dir", arg[Path](1)); each(dir) },
        "an argument"           -> each(arg[Path](1)),
        "the environment"       -> each(envVar[Path]("DIR")),
        "a path inside it"      -> each(arg[Path](1) / "bin"),
        "a name that is empty"  -> each(arg[Path](1) / envVar[Str]("DIR")),
        "a default that is one" -> each(arg[Path](1).orDefault(envVar[Path]("DIR"))),
        "an assigned default"   -> each(envVar[Path]("DIR").assignDefault(arg[Path](1))),
        "orFail"                -> each(arg[Path](1).orFail("no folder")),
        "a function"            -> sh(eachIn(arg[Path](1)) || trueCmd),
      )
      for (what, body) <- loops do
        withClue(what):
          val result =
            ShRunner.runScript(posix { body; sh(show("after")) }, shell, List(""), Map("DIR" -> ""), config = config)
          assert(result.exitCode != 0 && result.stdout == "" && result.stderr.nonEmpty, result)
      val fine = posix:
        each(arg[Path](1).orDefault(path("/no such folder")))
        forEachFile("other", arg[Path](1).orDefault(path(".")), glob("*"))(_ => exit(1))
        sh(show("after"))
      assert(ShRunner.runScript(fine, shell, List(""), config = config) == ExecResult(0, "<after>\n", ""))

  inEveryShell("FR-31, AR-8: a script with a temporary folder reports that the path was empty"): shell =>
    val script = Target.Posix2017.withCaps(Caps.mktemp).script:
      val tmp = mktempDir("work")
      sh(cmd("touch", tmp / "a"))
      forEachFile("entry", tmp, glob("*"))(entry => sh(show(entry.stripLongestPrefix(glob("*/")))))
      each(arg[Path](1))
    TempDir("emitsh files") { dir =>
      val result = runIn(dir, script, shell, List(""), Map("TMPDIR" -> dir.toString))
      assert(result.exitCode != 0 && result.stdout == "<a>\n" && dir.toFile.list.isEmpty, result)
    }

  inEveryShell("FR-31: a folder below another one that can be empty is given to a variable first"): shell =>
    TempDir("emitsh files") { dir =>
      make(dir.resolve("in"), "a")
      val script = posix:
        val in = define("in", envVar[Path]("DESTDIR").orDefault(path("")) / arg[Str](1))
        each(in)
      // Without DESTDIR the path starts at the root folder, and with it there.
      val name = dir.resolve("in").toString.stripPrefix("/")
      assert(runIn(dir, script, shell, List(name), Map("DESTDIR" -> "")) == ExecResult(0, s"</$name/a>\n", ""))
      assert(runIn(dir, script, shell, List("in"), Map("DESTDIR" -> dir.toString)) ==
        ExecResult(0, s"<$dir/in/a>\n", ""))
    }

  inEveryShell("FR-31: a body that goes to another folder sees all files, in a subshell or with an absolute path"):
    shell =>
      TempDir("emitsh files") { dir =>
        for name <- List("a", "b", "c") do make(dir.resolve("proj").resolve(name))
        val inSubshell = posix:
          forEachFile("d", path("proj"), glob("*"))(d => subshell()(sh(cd(d) && show(d))))
        assert(runIn(dir, inSubshell, shell) == ExecResult(0, "<proj/a>\n<proj/b>\n<proj/c>\n", ""))
        val absolute = posix:
          val all = define("all", capture(cd(arg[Path](1)) && pwd()) orElse exit(1))
          forEachFile("d", all, glob("*"))(d => sh(cd(d) && show(d.stripLongestPrefix(glob("*/")))))
        assert(runIn(dir, absolute, shell, List("proj")) == ExecResult(0, "<a>\n<b>\n<c>\n", ""))
      }

  inEveryShell("FR-31: two stars find no more than one, also with globstar"): shell =>
    TempDir("emitsh files") { dir =>
      make(dir.resolve("in").resolve("sub"), "deep")
      val script = posix:
        // Only a newer Bash has it.
        unsafeRawSh("shopt -s globstar 2>/dev/null || :")
        forEachFile("file", path("in"), glob("**"))(file => sh(show(file)))
      assert(runIn(dir, script, shell) == ExecResult(0, "<in/sub>\n", ""))
    }

  inEveryShell("FR-31: the root folder is one like any other"): shell =>
    val written = posix(forEachFile("file", path("/"), glob("bi[n]"))(file => sh(show(file))))
    assert(ShRunner.runScript(written, shell) == ExecResult(0, "</bin>\n", ""))
    val given_ = posix(forEachFile("file", arg[Path](1), glob("bi[n]"))(file => sh(show(file))))
    assert(ShRunner.runScript(given_, shell, List("/")) == ExecResult(0, "<//bin>\n", ""))

  inEveryMode("FR-31: every round starts with status 0, whatever came before"): shell =>
    config =>
      TempDir("emitsh files") { dir =>
        make(dir.resolve("in"), "a", "b")
        val fails  = cmd("sh", "-c", "exit 3")
        val script = posix:
          val kept = define("kept", 9)
          sh(fails || cmd("sh", "-c", "exit 0"))
          forEachFile("file", path("in"), glob("[ab]")): file =>
            val status = defineLastStatus("status")
            sh(show(file, status))
            sh(fails || saves)
          saveLastStatus(kept)
          sh(show(kept))
        assert(runIn(dir, script, shell, config = config) == ExecResult(0, "<in/a>\n<0>\n<in/b>\n<0>\n<0>\n", ""))
      }

  inEveryShell("FR-31: break and continue leave the loops that they count"): shell =>
    TempDir("emitsh files") { dir =>
      make(dir.resolve("a"), "1", "2", "3")
      make(dir.resolve("b"), "1", "2")
      make(dir.resolve("c"), "1")
      val script = posix:
        forEachFile("dir", path("."), glob("*")): dir =>
          forEachFile("file", dir, glob("*")): file =>
            when(file === "./a/2")(continueLoop(2))
            when(file === "./b/1")(continueLoop())
            when(file === "./c/1")(breakLoop(2))
            sh(show(file))
          sh(show("end of", dir))
      assert(runIn(dir, script, shell) == ExecResult(0, "<./a/1>\n<./b/2>\n<end of>\n<./b>\n", ""))
    }

  inEveryShell("FR-31: a redirection is one of the whole loop"): shell =>
    TempDir("emitsh files") { dir =>
      make(dir.resolve("in"), "a", "b")
      val script = posix:
        forEachFile("file", path("in"), glob("*"), Redirect.stdoutTo(path("out")))(file => sh(show(file)))
        sh(cmd("cat", "out"))
      assert(runIn(dir, script, shell) == ExecResult(0, "<in/a>\n<in/b>\n", ""))
    }

  inEveryShell("FR-31, AR-4: the variable of a loop in a function is one of the function"): shell =>
    TempDir("emitsh files") { dir =>
      make(dir.resolve("in"), "a")
      val targets = List[Target[? <: Posix2017, Capability]](Target.Posix2017) :::
        (if shell.tiers("bash-3.2+") then List(Target.Bash32) else Nil)
      for target <- targets do
        val script = target match
          case Target.Posix2017 => posix:
              val file = define("file", "mine")
              sh(eachIn(path("in")))
              sh(show(file))
          case _ => Target.Bash32.script:
              val file = define("file", "mine")
              sh(eachInBash(path("in")))
              sh(show(file))
        assert(runIn(dir, script, shell) == ExecResult(0, "<in/a>\n<mine>\n", ""))
    }

  inEveryShell("FR-31, IR-1: a function of a library goes over files, whatever options its caller has"): shell =>
    TempDir("emitsh files") { dir =>
      make(dir.resolve("in"), "a", "b c")
      make(dir.resolve("empty"))
      Files.writeString(dir.resolve("lib.sh"), HostAssert.assertCompiles(Target.Posix2017.library(eachIn)))
      for options <- List("", "set -eu\n") do
        val caller =
          Files.writeString(dir.resolve("caller.sh"), s"$options. ./lib.sh\neach_in in\neach_in empty\necho end\n")
        assert(ShRunner.runFile(caller.toString, shell, dir) == ExecResult(0, "<in/a>\n<in/b c>\nend\n", ""))
    }

  inEveryShell("FR-31: names that are no UTF-8 are found too"): shell =>
    def makeFiles(using Builder[Posix2017, Capability]) =
      sh(cmd("mkdir", "in"))
      sh(cmd("sh", "-c", ": >\"in/$(printf 'x\\377y.log')\"; : >\"in/$(printf 'y\\377')\""))
    assume(
      ShRunner.runScript(posix(makeFiles), shell).exitCode == 0,
      "the file system refuses a name that is no UTF-8, as that of macOS does"
    )
    val script = posix:
      makeFiles
      forEachFile("file", path("in"), glob("x*.log")): file =>
        sh(cmd("rm", "--", file))
        sh(show("gone"))
      forEachFile("other", path("in"), glob("[!a]*")): other =>
        sh(cmd("rm", "--", other))
        sh(show("gone too"))
      forEachFile("left", path("in"), glob("*"))(left => sh(show(left)))
    assert(ShRunner.runScript(script, shell) == ExecResult(0, "<gone>\n<gone too>\n", ""))

object FilesSuite:
  private val zero = "%s\\0"

  def printsOnly(pattern: Pattern) = Target.Posix2017.script:
    forEachFile("file", arg[Path](1), pattern)(file => sh(printf(zero, file)))

  def printsAll = Target.Posix2017.script:
    val dir = define("dir", arg[Path](1))
    forEachFile("file", dir, glob("*"))(file => sh(printf(zero, file)))
    forEachFile("log", dir, glob("*[.]log"))(log => sh(printf(zero, str"log $log")))

  /** The status before the loop is another one than after it. */
  def counts(pattern: Pattern) = Target.Posix2017.script:
    val count = define("count", 0)
    sh(falseCmd || trueCmd)
    forEachFile("file", arg[Path](1), pattern)(_ => count := count + 1)
    val status = defineLastStatus("status")
    sh(echo(str"$count files, then $status"))

  def each(folder: Expr[Path])(using Builder[Posix2017, Capability]): Unit =
    forEachFile("file", folder, glob("*"))(file => sh(printf("<%s>\n", file)))

  val eachIn     = Target.Posix2017.shFn1[Path, Str]("each_in")(each(_))
  val eachInBash = Target.Bash32.shFn1[Path, Str]("each_in_bash")(each(_))

  val saves = trueCmd
