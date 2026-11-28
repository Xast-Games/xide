ThisBuild / organization := "org.xast.xide"
ThisBuild / version      := "0.1.0"
ThisBuild / scalaVersion := "3.7.1"

ThisBuild / scalacOptions ++= Seq(
  "-Wunused:all",
  "-Wnonunit-statement",
  "-Wvalue-discard",
  "-Wconf:id=E029:e,id=E175:e,id=E176:e",
)

ThisBuild / resolvers += "JetBrains IntelliJ dependencies" at "https://packages.jetbrains.team/maven/p/ij/intellij-dependencies"

val flatlafVersion  = "3.7"
val jeditermVersion = "3.61"

val munit = "org.scalameta" %% "munit" % "1.1.1" % Test

lazy val common = Seq(
  crossPaths := false,
  exportJars := true,
)

lazy val root = (project in file("."))
  .aggregate((Seq(core, pluginApi, ui, app) ++ plugins).map(Project.projectToRef): _*)
  .settings(
    name           := "xide",
    publish / skip := true,
  )

lazy val core = Project("xide-core", file("xide-core"))
  .settings(
    common,
    libraryDependencies ++= Seq(
      "com.moandjiezana.toml" % "toml4j"         % "0.7.2",
      "com.formdev"           % "flatlaf"        % flatlafVersion,
      "com.formdev"           % "flatlaf-extras" % flatlafVersion,
      munit,
    ),
  )

lazy val pluginApi = Project("xide-plugin-api", file("xide-plugin-api"))
  .dependsOn(core)
  .settings(
    common,
    libraryDependencies ++= Seq(
      "org.scala-lang.modules" %% "scala-swing" % "3.0.0",
      munit,
    ),
  )

lazy val ui = Project("xide-ui", file("xide-ui"))
  .dependsOn(core, pluginApi)
  .settings(
    common,
    libraryDependencies ++= Seq(
      "com.formdev"          % "flatlaf-intellij-themes" % flatlafVersion,
      "io.github.tree-sitter" % "jtreesitter"            % "0.26.1",
      munit,
    ),
    Test / fork        := true,
    Test / javaOptions += "-Djava.awt.headless=true",
  )

def plugin(name: String): Project =
  Project(s"xide-$name-plugin", file(s"xide-standard-plugins/xide-$name-plugin"))
    .dependsOn(pluginApi, ui)
    .settings(common)

lazy val folderTreePlugin = plugin("folder-tree")
lazy val logsPlugin       = plugin("logs")
lazy val rcPlugin         = plugin("rc")
lazy val rustFilePlugin   = plugin("rust-file")
lazy val searchPlugin     = plugin("search")
lazy val settingsPlugin   = plugin("settings")

lazy val terminalPlugin = plugin("terminal")
  .settings(
    libraryDependencies ++= Seq(
      "org.jetbrains.pty4j"    % "pty4j"         % "0.13.12",
      "org.jetbrains.jediterm" % "jediterm-ui"   % jeditermVersion,
      "org.jetbrains.jediterm" % "jediterm-core" % jeditermVersion,
    ),
  )

lazy val plugins = Seq(folderTreePlugin, logsPlugin, rcPlugin, rustFilePlugin, searchPlugin, settingsPlugin, terminalPlugin)

lazy val app = Project("xide-app", file("xide-app"))
  .dependsOn(core, ui)
  .dependsOn(plugins.map(plugin => plugin % "runtime->runtime"): _*)
  .settings(
    common,
    Compile / mainClass := Some(Dist.mainClass),
    run / fork           := true,
    run / javaOptions   ++= Dist.jvmOptions,
    run / outputStrategy := Some(StdoutOutput),

    Dist.installDist := Dist.install(
      (Runtime / fullClasspath).value.files,
      target.value / "install" / "xide",
    ),

    Dist.syncDistLayout := Dist.sync(
      (ThisBuild / baseDirectory).value / "dist",
      (Compile / packageBin).value,
      (Runtime / fullClasspath).value.files,
      target.value / "downloads" / "temurin",
      streams.value.log,
    ),
  )

addCommandAlias(
  "runDebug",
  """; set app / run / javaOptions += "-agentlib:jdwp=transport=dt_socket,server=y,suspend=y,address=5005" ; xide-app/run""",
)
