import sbt._

import scala.sys.process.Process

object TreeSitter {

  val core = settingKey[File]("Checkout of tree-sitter, its lib/ becomes libtree-sitter")
  val rust = settingKey[File]("Checkout of tree-sitter-rust")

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
    val src     = checkout / "src"
    val sources = Seq(src / "parser.c") ++ Seq(src / "scanner.c").filter(_.exists)
    val library = this.library(s"tree-sitter-$name", checkout, sources, Seq(src), Nil, resources, log)
    val query   = resources / "queries" / name / "highlights.scm"

    IO.copyFile(checkout / "queries" / "highlights.scm", query)
    library :+ query
  }

  def platform: String = {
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

    if (platform.startsWith("windows")) {
      log.warn(s"lib$name is not built on Windows, syntax highlighting will be off")
      Nil
    } else {
      val target  = resources / "native" / platform / System.mapLibraryName(name)
      val changed = (checkout ** ("*.c" || "*.h")).get.map(_.lastModified).max

      if (!target.exists || target.lastModified < changed) {
        log.info(s"Compiling lib$name for $platform")
        IO.createDirectory(target.getParentFile)

        val command =
          Seq("cc", "-O2", "-fPIC", "-shared") ++ flags ++
            includes.map(dir => s"-I${dir.getAbsolutePath}") ++
            sources.map(_.getAbsolutePath) ++
            Seq("-o", target.getAbsolutePath)

        if (Process(command).! != 0)
          sys.error(s"Cannot compile lib$name: ${command.mkString(" ")}")
      }

      Seq(target)
    }
  }
}
