import sbt._

object Kebab {

  def version(repository: File): String =
    IO.readLines(repository / "gradle.properties")
      .collectFirst { case line if line.startsWith("version=") => line.stripPrefix("version=").trim }
      .getOrElse(sys.error(s"No version in ${repository / "gradle.properties"}"))

  def applicationProperties(module: File, out: File, version: String): File = {
    val source = module / "src" / "main" / "resources" / "application.properties"
    val target = out / "application.properties"
    IO.write(target, IO.read(source).replace("${version}", version))
    target
  }
}
