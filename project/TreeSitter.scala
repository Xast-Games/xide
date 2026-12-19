import sbt._

import scala.sys.process.{Process, ProcessLogger}
import scala.util.Try

object TreeSitter {

  val core = settingKey[File]("Checkout of tree-sitter, its lib/ becomes libtree-sitter")
  val rust = settingKey[File]("Checkout of tree-sitter-rust")

  final case class Target(platform: String, compiler: String, library: String => String, flags: Seq[String])

  def coreLibrary(checkout: File, resources: File, log: Logger): Seq[File] =
    library(
      name      = "tree-sitter",
      checkout  = checkout,
      sources   = Seq(checkout / "lib" / "src" / "lib.c"),
      includes  = Seq(checkout / "lib" / "include", checkout / "lib" / "src"),
      flags     = Seq("-std=c11", "-D_POSIX_C_SOURCE=200112L", "-D_DEFAULT_SOURCE"),
      resources = resources,
      log       = log,
    )

  def grammar(name: String, checkout: File, resources: File, log: Logger): Seq[File] = {
    val src       = checkout / "src"
    val sources   = Seq(src / "parser.c") ++ Seq(src / "scanner.c").filter(_.exists)
    val libraries = library(s"tree-sitter-$name", checkout, sources, Seq(src), Nil, resources, log)
    val query     = resources / "queries" / name / "highlights.scm"

    IO.copyFile(checkout / "queries" / "highlights.scm", query)
    libraries :+ query
  }

  def targets(log: Logger): Seq[Target] = {
    val host =
      if (hostPlatform.startsWith("windows")) {
        log.warn("tree-sitter is not built on Windows hosts, build xide on Linux or macOS")
        Nil
      } else
        Seq(Target(hostPlatform, "cc", System.mapLibraryName, Seq("-fPIC")))

    val windows =
      if (hostPlatform == "windows-x86_64") Nil
      else if (available(mingw)) Seq(Target("windows-x86_64", mingw, name => s"$name.dll", Nil))
      else {
        log.warn(s"No $mingw, the Windows build will have no syntax highlighting")
        Nil
      }

    host ++ windows
  }

  def hostPlatform: String = {
    val os = System.getProperty("os.name").toLowerCase
    val system =
      if (os.contains("win")) "windows"
      else if (os.contains("mac")) "macos"
      else os.replace(' ', '-')

    val cpu = System.getProperty("os.arch").toLowerCase match {
      case "amd64" | "x86_64"  => "x86_64"
      case "aarch64" | "arm64" => "aarch64"
      case other               => other
    }

    s"$system-$cpu"
  }

  private val mingw = "x86_64-w64-mingw32-gcc"

  private def available(compiler: String): Boolean =
    Try(Process(Seq(compiler, "--version")).!(ProcessLogger(_ => (), _ => ())) == 0).getOrElse(false)

  private def library(
    name: String,
    checkout: File,
    sources: Seq[File],
    includes: Seq[File],
    flags: Seq[String],
    resources: File,
    log: Logger,
  ): Seq[File] = {
    if (!sources.head.exists)
      sys.error(s"No ${sources.head}, run `git submodule update --init`")

    val changed = (checkout ** ("*.c" || "*.h")).get.map(_.lastModified).max

    targets(log).map { target =>
      val file = resources / "native" / target.platform / target.library(name)

      if (!file.exists || file.lastModified < changed) {
        log.info(s"Compiling ${file.getName} for ${target.platform}")
        IO.createDirectory(file.getParentFile)

        val command =
          Seq(target.compiler, "-O2", "-shared") ++ target.flags ++ flags ++
            includes.map(dir => s"-I${dir.getAbsolutePath}") ++
            sources.map(_.getAbsolutePath) ++
            Seq("-o", file.getAbsolutePath)

        if (Process(command).! != 0)
          sys.error(s"Cannot compile ${file.getName}: ${command.mkString(" ")}")
      }

      file
    }
  }
}
