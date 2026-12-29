package externalcaller

import java.nio.file.Files
import dotty.tools.dotc.Driver
import dotty.tools.dotc.core.Contexts.NoContext
import dotty.tools.dotc.interfaces.Diagnostic
import dotty.tools.dotc.reporting.StoreReporter
import dotty.tools.io.Directory

/** Compiles snippets with every phase of the real compiler, as a user's build does (VR-1).
  * `typeCheckErrors` stops after the type checker, so it misses what a later phase reports.
  */
object Scalac:
  /** The classpath of the tests: that of their class loaders, and of the JVM. */
  private val classpath: String =
    def urls(cl: ClassLoader | Null): List[String] = cl match
      case null                       => Nil
      case u: java.net.URLClassLoader => u.getURLs.toList.map(x => java.nio.file.Path.of(x.toURI).toString) ++
          urls(u.getParent)
      case other: ClassLoader => urls(other.getParent)
    val separator = java.io.File.pathSeparator
    (urls(getClass.getClassLoader) ++ System.getProperty("java.class.path").split(separator)).distinct.mkString(
      separator
    )

  /** The compiler's error messages for a file; empty when it compiles. */
  def errors(code: String): List[String] =
    val dir = Files.createTempDirectory("emitsh-scalac")
    try
      val source   = Files.write(dir.resolve("Snippet.scala"), code.getBytes("UTF-8"))
      val reporter = StoreReporter(null)
      Driver().process(Array("-classpath", classpath, "-d", dir.toString, source.toString), reporter)
      reporter.removeBufferedMessages(using NoContext).filter(_.level == Diagnostic.ERROR).map(_.message)
    finally Directory(dir).deleteRecursively()
