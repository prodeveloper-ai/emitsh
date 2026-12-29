package demolibs

import emitsh.*

/** A library that notes the checksum of a file beside it, and compares the two later. */
object Checksum:
  given Namespace = Namespace("checksum")

  /** The checksum of a file, as `cksum` calculates it. */
  trait Sum extends Str

  val of = Target.Posix2017.shFn1[Path, Sum]("of"): file =>
    val tmp = define("tmp", capture(cmd("cksum").stdinFrom(file)) orElse returnCode(1))
    // cksum prints the size of the file as well.
    run(printf("%s\n", tmp.stripLongestSuffix(glob(" *"))))

  /** Where the checksum of a file is noted. The library holds this function because the others call it, and does not export it. */
  private val noteOf = Target.Posix2017.shFn1[Path, Path]("note_of"): file =>
    val dir  = define("dir", capture(dirname(file)) orElse returnCode(1))
    val name = define("name", capture(basename(file)) orElse returnCode(1))
    run(printf("%s\n", dir / str"$name.sum"))

  val save = Target.Posix2017.shFn1[Path, Silent]("save"): file =>
    val sum  = define("sum", capture(of(file)) orElse returnCode(1))
    val note = define("note", capture(noteOf(file)) orElse returnCode(1))
    run(printf("%s\n", sum).redirectStdout(note))

  /** Succeeds if the file is still the one whose checksum was saved. */
  val verify = Target.Posix2017.shFn1[Path, Silent]("verify"): file =>
    val now   = define("now", capture(of(file)) orElse returnCode(1))
    val note  = define("note", capture(noteOf(file)) orElse returnCode(1))
    val saved = define("saved", "")
    run(readLine(saved).stdinFrom(note))
    when(now !== saved)(returnCode(1))

  val library = Target.Posix2017.library(of, save, verify)
