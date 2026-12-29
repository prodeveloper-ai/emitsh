package release

import java.nio.file.{Files, Path as File}
import emitsh.*
import emitsh.bash32.*

/** Benchmark 3: packs folders into archives of a release, each without the files that the caller wants to skip. The names of the files
  * may hold anything, also a newline.
  */
object PackRelease:
  private val bash = Target.Bash32

  private def fail(status: Int, message: Arg)(using Builder[Posix2017, Capability]): Unit =
    run(printf("pack-release: %s\n", message).stdoutToStderr)
    exit(status)

  /** Succeeds if one of the arguments after the file is its name. */
  private val isAnyOf = bash.shFnVarargs1[Str, Silent]("is_any_of"): file =>
    val name = define("name", file.stripLongestPrefix(glob("*/")))
    forEach("skipped", allArgs)(skipped => when(name === skipped)(returnCode(0)))
    returnCode(1)

  /** Copies a file to the same place below another folder. */
  private val keep = bash.shFn2[Str, Path, Silent]("keep"): (file, target) =>
    val dir = define("dir", target / file.stripSuffix(glob("/*")))
    run(cmd("mkdir", "-p", "--", dir))
    run(cmd("cp", "-p", "--", file, dir))

  val script: Script[Bash32, Mktemp] = bash.withCaps(Caps.mktemp).script:
    when(argCount < 3)(fail(
      64,
      str"usage: $scriptPath TARGET VERSION FOLDER..., with names to skip in SKIP, one a line"
    ))
    val target  = define("target", capture(cd(arg[Path](1)) && pwd()) orElse exit(1))
    val version = define("version", arg[Str](2))
    val form    = define("form", "^[0-9]+([.][0-9]+)*(-[a-z]+)?$")
    when(!version.matchesRegex(form))(fail(64, str"$version is no version, such as 1.20 or 2.0-beta"))
    shift(2)

    val skip = defineArray[Str]("skip")
    whileRead("line", hereString(envVar[Str]("SKIP").orDefault("")))(line => when(nonEmpty(line))(skip.append(line)))

    val start    = define("start", capture(pwd()) orElse exit(1))
    val archives = defineArray[Path]("archives")
    loopWhile(argCount > 0):
      val source = define("source", capture(cd(arg[Path](1)) && pwd()) orElse exit(1))
      val work   = mktempDir("pack-release")
      val kept   = define("kept", 0)
      run(cmd("mkdir", work / "files"))
      // The names that find prints are relative to it. The other folders in the arguments are relative to the start.
      run(cd(source))
      whileReadNul("file", procSubIn(cmd("find", ".", "-type", "f", "-print0") || cmd("touch", work / "failed"))):
        file =>
          when(!file.matchesGlob(glob("*/.git/*")) && !succeeds(isAnyOf(file, skip.all))):
            run(keep(file, work / "files"))
            kept := kept + 1
      when(exists(work / "failed"))(fail(1, str"cannot read all of $source"))
      when(kept === 0)(fail(1, str"nothing to pack in $source"))

      val name    = define("name", source.stripLongestPrefix(glob("*/")))
      val archive = define("archive", target / str"$name-$version.tar")
      run(cmd("tar", "-cf", work / "archive", "-C", work / "files", "."))
      run(cmd("mv", "-f", "--", work / "archive", archive))
      run(printf("%s: %s files\n", archive, kept))
      archives.append(archive)
      run(cd(start))
      shift()

    val sum = define("sum", capture(cmd("cat", "--", archives.all) | cmd("cksum")) orElse exit(1))
    run(printf("%s archives, checksum %s\n", archives.length, sum.stripLongestSuffix(glob(" *"))))

/** Writes the script: `sbt "benchmarkBash32/run examples/benchmark-bash32/generated/pack-release.sh"`. */
@main def writePackRelease(file: String): Unit =
  EmitSh.compile(PackRelease.script) match
    case Right(shell) => Files.writeString(File.of(file), shell)
    case Left(errors) => sys.error(errors.toList.mkString("\n"))
