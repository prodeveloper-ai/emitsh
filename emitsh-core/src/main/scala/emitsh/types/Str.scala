package emitsh.types

/** What a shell string holds. These types exist in Scala only: to the shell every value is a string.
  *
  * Str is open. A library adds its own with `trait GitSha extends Str`.
  */
trait Str

/** An integer, for arithmetic and numeric comparisons. */
sealed trait Num extends Str

/** An integer that is not zero, which `/` and `%` need. Only [[unsafeNonZero]] makes one of a number that is known when
  * the script runs.
  */
sealed trait NonZero extends Num

/** A path, for file tests, redirections and `cd`. */
sealed trait Path extends Str

/** The output of a command that prints nothing. */
sealed trait Silent extends Str
