package demolibs

import emitsh.*

/** A library that packs folders. It knows nothing of the other one in this project, although both have variables `dir` and `tmp`. */
object Archive:
  given Namespace = Namespace("archive")

  /** The name of a packed folder, without the ending of the file. Only [[nameOf]] gives one. */
  trait PackName extends Str

  /** The last part of the real path of a folder, so that `.` has a name too. */
  val nameOf = Target.Posix2017.shFn1[Path, PackName]("name_of"): folder =>
    val dir = define("dir", capture(cd(folder) && pwd()) orElse returnCode(1))
    run(basename(dir))

  /** Packs a folder into a file in `target`, and prints where that file is. A file that is half written never has the final name. */
  val pack = Target.Posix2017.shFn3[Path, Path, PackName, Path]("pack"): (source, target, name) =>
    val dir  = define("dir", capture(cd(target) && pwd()) orElse returnCode(1))
    val file = define("file", dir / str"$name.tar")
    val tmp  = define("tmp", dir / str".$name.part")
    when(!succeeds(cmd("tar", "-cf", "-", "-C", source, ".").redirectStdout(tmp))):
      run(cmd("rm", "-f", "--", tmp))
      returnCode(1)
    run(cmd("mv", "-f", "--", tmp, file))
    run(printf("%s\n", file))

  val library = Target.Posix2017.library(nameOf, pack)
