package emitsh.test

import java.nio.file.{Files, Path}

/** Starts a program of this machine in a session and a process group of its own, as `setsid` does, which macOS does not have. The group
  * has the number of the program's process, and all that the program starts is in it, unless that makes a group for itself.
  */
private[test] object OwnGroup:
  /** Java holds back QUIT for itself, and what it starts inherits that, so this takes it back as well. The shell keeps its process number,
    * its name and its environment. Perl would complain about a locale that it does not know, among the messages of the script.
    */
  private val Start =
    """use POSIX;
      |delete $ENV{PERL_BADLANG};
      |$SIG{$_} = "DEFAULT" for qw(HUP INT QUIT PIPE TERM);
      |POSIX::sigprocmask(SIG_SETMASK, POSIX::SigSet->new);
      |POSIX::setsid() == $$ or die "there is no new session: $!";
      |my $file = shift;
      |exec { $file } @ARGV or die "$file: $!";
      |""".stripMargin

  val env: Map[String, String] = Map("PERL_BADLANG" -> "0")

  /** The command that starts this one so, or None on a machine without Perl. */
  def command(command: List[String]): Option[List[String]] =
    // Java looks for a program in the PATH of this process, and not in the one that the program gets.
    for perl <- find("perl"); file <- find(command.head)
    yield perl :: "-e" :: Start :: file :: command

  private def find(program: String): Option[String] =
    if program.contains('/') then Some(program)
    else
      sys.env.getOrElse("PATH", "").split(java.io.File.pathSeparator).filter(_.nonEmpty)
        .map(Path.of(_, program)).find(Files.isExecutable(_)).map(_.toString)

  /** Sends a signal to the group of a process that [[command]] has started and that still runs. It asks for the group first, so nothing
    * else can get the signal: a group with the number of the process is one that the process has made.
    */
  def signal(process: Process, signal: String): Unit =
    val number = process.pid
    val script =
      """[ "$(ps -o pgid= -p "$1" | tr -d ' ')" = "$1" ] && kill "-$2" "-$1""""
    val sent =
      if number <= 1 || !process.isAlive then None
      else Some(Exec.run(List("sh", "-c", script, "sh", number.toString, signal), Path.of("/"), Map.empty, ""))
    if !sent.exists(_.exitCode == 0) then
      throw AssertionError(
        s"$signal was not sent: the script has ended, or has no process group of its own. ${sent.fold("")(_.stderr)}"
      )
