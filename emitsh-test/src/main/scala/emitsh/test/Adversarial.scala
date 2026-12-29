package emitsh.test

import java.nio.file.{Files, Path}

/** Texts that break careless scripts, to be given to a script as arguments, names of files, variables and input (VR-6).
  * {{{
  *   for value <- Adversarial.values do
  *     val result = ShRunner.runScript(greet, shell, List(value))
  *     assert(result.stdout == s"Hello, $value\n")
  * }}}
  * The texts with a command in them create the file [[canary]] when a shell runs them, so its absence shows that none did.
  */
object Adversarial:
  /** The file that an attack in one of the texts creates in the current folder. */
  val canary = "emitsh-canary"

  /** Fails if an attack has run in this folder. */
  def assertUntouched(folder: Path): Unit =
    if Files.exists(folder.resolve(canary)) then
      throw AssertionError(s"a text was run as a command: the file $canary is in $folder.")

  /** Texts that can be the name of a file or a folder. None ends with a newline, which `$(...)` drops. */
  val fileNames: List[String] = List(
    "a b",
    " a ",
    "a  b",
    "tab\there",
    "two\nlines",
    "it's",
    "\"",
    "say \"it's\"",
    "*",
    "?",
    "[a-z]",
    "*.txt",
    "{a,b}",
    "~",
    "~root",
    "-rf",
    "-",
    "--",
    "-n",
    "-e",
    "--help",
    "#a",
    "a#b",
    "!",
    "(",
    ")",
    "=",
    "a=b",
    ";",
    "&",
    "|",
    "<",
    ">",
    "\\",
    "a\\",
    "\\n",
    "%s",
    "$HOME",
    "$",
    "$$",
    "${",
    s"$$(touch $canary)",
    s"`touch $canary`",
    s"; touch $canary",
    s"' ; touch $canary ; '",
    s"\"; touch $canary; \"",
    s"&& touch $canary",
    s"\ntouch $canary\n#",
    "é",
    "日本",
    "# emitsh:raw",
  )

  /** Any texts, among them the empty one. */
  val values: List[String] = fileNames ++ List(
    "",
    " ",
    "\n",
    "ends\n\n",
    "\r\n",
    ".",
    "..",
    "/",
    "/*",
    "$((1 / 0))",
    "%",
    "0",
    "-1",
    "-f",
    "=~",
    "]",
    "]]",
    s"x[$$(touch $canary)]",
    s"$$((x[$$(touch $canary)]))",
    "a" * 5000,
  )

  /** Lists of arguments. The first one is empty, at which `"$@"` and an empty array fail in some shells under `set -u`. */
  val argumentLists: List[List[String]] =
    List(
      Nil,
      List(""),
      List("", ""),
      List("a b", "c"),
      List("-rf", "*"),
      List("--", "-"),
      List("two\nlines", "", " "),
      fileNames
    )

  /** Integers as `parseNum` takes them. */
  val integers: List[String] = List("0", "-0", "5", "-5", "10", "123456789")

  /** Texts that are no integer: Bash would run a command in some of them, and read others as another number. */
  val notIntegers: List[String] = List(
    s"n[$$(touch $canary)]",
    s"1+n[$$(touch $canary)]",
    s"-n[$$(touch $canary)]",
    s"5 n[$$(touch $canary)]",
    "",
    "-",
    "--5",
    "+5",
    "- 5",
    "010",
    "08",
    "-010",
    "00",
    "0x10",
    "2#1",
    "1e3",
    "1.5",
    "1,000",
    "1 2",
    "1\n2",
    "5\n",
    "\n5",
    " 5",
    "5 ",
    "\t5",
    "5\r",
    "x=5",
    "n",
    "SHLVL",
    "*",
    "?",
    "[0-9]",
    "\\5",
    "'5'",
    "5)",
    "5;;",
    "\u0663",
    "1\u0663",
    "\uff15",
  )

  /** Integers with blanks around them, as `wc -l` prints them on macOS. */
  val paddedIntegers: List[String] = List("       3", " 5", "5 ", " \t 5\t ", "\t-5 ")

  /** An environment in which `cd` goes to another folder and prints its path, if a script does not guard against it: `decoy` has a
    * folder with the name `target`. The folder `decoy` must exist.
    */
  def poisonedCdpath(decoy: Path, target: String): Map[String, String] =
    val _ = Files.createDirectories(decoy.resolve(target))
    Map("CDPATH" -> decoy.toString)

  /** Records that end with a NUL, as `find -print0` writes them. */
  def nulDelimited(records: List[String]): String = records.map(_ + "\u0000").mkString
