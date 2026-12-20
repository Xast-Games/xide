import java.net.URI
import java.nio.file.Files

import sbt._
import sbt.io.Using

import scala.sys.process.Process

object Dist {

  val installDist    = taskKey[File]("Puts the app, its libraries and launchers into target/install/xide")
  val syncDistLayout = taskKey[File]("Assembles dist/ with the app, libraries, plugins, launchers and bundled Temurin JDKs")
  val packageApp     = taskKey[File]("Builds target/package/xide for this OS: a native xide launcher with a trimmed Java runtime (jlink + jpackage)")

  val mainClass  = "org.xast.xide.app.Main"
  val jvmOptions = Seq(
    "--enable-native-access=ALL-UNNAMED",
    "--add-exports=java.base/java.lang=ALL-UNNAMED",
    "--add-exports=java.desktop/sun.awt=ALL-UNNAMED",
    "--add-exports=java.desktop/sun.java2d=ALL-UNNAMED",
    "-Xms128m",
    "-Xmx1024m",
    "-XX:MinHeapFreeRatio=10",
    "-XX:MaxHeapFreeRatio=30",
    "-XX:G1PeriodicGCInterval=30000",
  )

  private val extraModules = Seq("jdk.charsets", "jdk.crypto.ec", "jdk.localedata", "jdk.zipfs")
  private val locales      = Seq("en", "uk", "ru")
  private val jdkVersion = 25
  private val plugin     = "xide-.*-plugin-.*\\.jar".r

  def install(classpath: Seq[File], out: File): File = {
    IO.delete(out)
    classpath.foreach(jar => IO.copyFile(jar, out / "lib" / jar.getName))

    write(out / "bin" / "xide", unixLauncher, executable = true)
    write(out / "bin" / "xide.bat", windowsLauncher, executable = false)
    out
  }

  def packageImage(classpath: Seq[File], mainJar: File, version: String, packaging: File, work: File, log: Logger): File = {
    val input   = work / "input"
    val runtime = work / "runtime"
    val out     = work / "image"
    IO.delete(work)
    classpath.foreach(jar => IO.copyFile(jar, input / jar.getName))

    val jars    = IO.listFiles(input).map(_.getAbsolutePath).sorted
    val modules = Process(Seq(tool("jdeps"), "--ignore-missing-deps", "--print-module-deps", "--multi-release", jdkVersion.toString, "--class-path", jars.mkString(java.io.File.pathSeparator)) ++ jars).!!.trim.split(",").map(_.trim).filter(_.nonEmpty)
    val wanted  = (modules ++ extraModules).distinct.filter(module => java.lang.module.ModuleFinder.ofSystem().find(module).isPresent)
    log.info(s"Linking a Java runtime with ${wanted.mkString(", ")}")

    run(Seq(tool("jlink"), "--add-modules", wanted.mkString(","), "--include-locales", locales.mkString(","), "--strip-debug", "--no-header-files", "--no-man-pages", "--compress", "zip-6", "--output", runtime.getAbsolutePath))

    val icon = if (windows) packaging / "xide.ico" else packaging / "xide.png"
    val options = jvmOptions.flatMap(option => Seq("--java-options", option))

    run(Seq(
      tool("jpackage"), "--type", "app-image",
      "--name", "xide",
      "--app-version", version.takeWhile(char => char.isDigit || char == '.'),
      "--input", input.getAbsolutePath,
      "--main-jar", mainJar.getName,
      "--main-class", mainClass,
      "--runtime-image", runtime.getAbsolutePath,
      "--dest", out.getAbsolutePath,
    ) ++ (if (icon.exists) Seq("--icon", icon.getAbsolutePath) else Nil) ++ options)

    IO.delete(Seq(input, runtime))
    out / "xide"
  }

  private def javaHome: File =
    file(sys.props("java.home"))

  private def windows: Boolean =
    sys.props("os.name").toLowerCase.contains("win")

  private def tool(name: String): String = {
    val found = javaHome / "bin" / (if (windows) s"$name.exe" else name)
    if (!found.exists) sys.error(s"`$name` is missing in ${javaHome}: run sbt on a full JDK $jdkVersion")
    found.getAbsolutePath
  }

  def sync(dist: File, appJar: File, classpath: Seq[File], downloads: File, log: Logger): File = {
    IO.delete(Seq(dist / "app", dist / "lib", dist / "plugins", dist / "xide.sh", dist / "xide.bat"))
    prepareJdks(dist / "tools" / "jdk", downloads, log)

    IO.copyFile(appJar, dist / "app" / "xide.jar")

    classpath.filterNot(_ == appJar).foreach { jar =>
      val folder = if (plugin.pattern.matcher(jar.getName).matches) "plugins" else "lib"
      IO.copyFile(jar, dist / folder / jar.getName)
    }

    write(dist / "xide.sh", bundledUnixLauncher, executable = true)
    write(dist / "xide.bat", bundledWindowsLauncher, executable = false)
    dist
  }

  private def prepareJdks(jdks: File, downloads: File, log: Logger): Unit = {
    val linux   = jdks / "linux"
    val windows = jdks / "windows"

    if (!(linux / "bin" / "java").exists) {
      val archive = downloads / s"temurin-$jdkVersion-linux-x64.tar.gz"
      log.info(s"Downloading Temurin JDK $jdkVersion for linux/x64")
      download(temurinUrl("linux"), archive)

      IO.delete(linux)
      IO.createDirectory(linux)
      run(Seq("tar", "-xzf", archive.getAbsolutePath, "--strip-components=1", "-C", linux.getAbsolutePath))
    }

    if (!(windows / "bin" / "java.exe").exists) {
      val archive = downloads / s"temurin-$jdkVersion-windows-x64.zip"
      val unpacked = downloads / "windows"
      log.info(s"Downloading Temurin JDK $jdkVersion for windows/x64")
      download(temurinUrl("windows"), archive)

      IO.delete(Seq(windows, unpacked))
      IO.unzip(archive, unpacked)

      val root = IO.listFiles(unpacked).headOption.getOrElse(sys.error(s"$archive is empty"))
      IO.createDirectory(jdks)
      Files.move(root.toPath, windows.toPath)
      IO.delete(unpacked)
    }
  }

  private def temurinUrl(os: String): String =
    s"https://api.adoptium.net/v3/binary/latest/$jdkVersion/ga/$os/x64/jdk/hotspot/normal/eclipse?project=jdk"

  private def download(url: String, target: File): Unit = {
    IO.createDirectory(target.getParentFile)
    Using.urlInputStream(new URI(url).toURL)(IO.transfer(_, target))
  }

  private def run(command: Seq[String]): Unit =
    if (Process(command).! != 0) sys.error(s"Failed: ${command.mkString(" ")}")

  private def write(file: File, text: String, executable: Boolean): Unit = {
    IO.write(file, text)
    if (executable) file.setExecutable(true, false)
  }

  private def unixLauncher: String =
    s"""|#!/usr/bin/env sh
        |APP_HOME="$$(cd "$$(dirname "$$(readlink -f "$$0")")/.." && pwd)"
        |if [ -n "$$JAVA_HOME" ]; then JAVA="$$JAVA_HOME/bin/java"; else JAVA=java; fi
        |exec "$$JAVA" ${jvmOptions.mkString(" ")} $$JAVA_OPTS $$XIDE_OPTS -cp "$$APP_HOME/lib/*" $mainClass "$$@"
        |""".stripMargin

  private def windowsLauncher: String =
    s"""|@echo off
        |setlocal
        |set "APP_HOME=%~dp0.."
        |if defined JAVA_HOME (set "JAVA_EXE=%JAVA_HOME%\\bin\\java.exe") else (set "JAVA_EXE=java.exe")
        |"%JAVA_EXE%" ${jvmOptions.mkString(" ")} %JAVA_OPTS% %XIDE_OPTS% -cp "%APP_HOME%\\lib\\*" $mainClass %*
        |endlocal
        |""".stripMargin.replace("\n", "\r\n")

  private def bundledUnixLauncher: String =
    s"""|#!/usr/bin/env bash
        |DIR="$$(cd "$$(dirname "$$0")" && pwd)"
        |CLASSPATH="$$DIR/app/xide.jar:$$DIR/lib/*:$$DIR/plugins/*"
        |JAVA_EXE="$$DIR/tools/jdk/linux/bin/java"
        |if [ ! -x "$$JAVA_EXE" ]; then
        |  echo "Missing bundled JDK at $$JAVA_EXE. Run 'sbt xide-app/syncDistLayout' to download Temurin $jdkVersion" >&2
        |  exit 1
        |fi
        |exec "$$JAVA_EXE" ${jvmOptions.mkString(" ")} -cp "$$CLASSPATH" $mainClass "$$@"
        |""".stripMargin

  private def bundledWindowsLauncher: String =
    s"""|@echo off
        |setlocal
        |set "DIR=%~dp0"
        |set "CLASSPATH=%DIR%app\\xide.jar;%DIR%lib\\*;%DIR%plugins\\*"
        |set "JAVA_EXE=%DIR%tools\\jdk\\windows\\bin\\java.exe"
        |if not exist "%JAVA_EXE%" (
        |  echo Missing bundled JDK at "%JAVA_EXE%". Run "sbt xide-app/syncDistLayout" to download Temurin $jdkVersion
        |  exit /b 1
        |)
        |"%JAVA_EXE%" ${jvmOptions.mkString(" ")} -cp "%CLASSPATH%" $mainClass %*
        |endlocal
        |""".stripMargin.replace("\n", "\r\n")
}
