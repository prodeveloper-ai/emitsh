package interop

import emitsh.*

/** A library that shell scripts without emitsh read as well, with `. ./names.sh`. */
object Names:
  given Namespace = Namespace("names")

  /** A text that is safe as the name of a file. */
  trait Slug extends Str

  /** `My notes: May` becomes `my-notes-may`. It fails for a text without a letter or a digit. */
  val slug = Target.Posix2017.shFn1[Str, Slug]("slug"): title =>
    val dashed = define(
      "dashed",
      capture(printf("%s", title) | cmd("tr", "[:upper:]", "[:lower:]") |
        cmd("tr", "-cs", "a-z0-9", "-")).unsafeLastStatus
        orElse returnCode(1)
    )
    val name = define("name", dashed.stripPrefix(glob("-")))
    when(isEmpty(name)):
      run(echo("a title needs a letter or a digit").stdoutToStderr)
      returnCode(1)
    run(echo(name.stripSuffix(glob("-"))))

  val library = Target.Posix2017.library(slug)
