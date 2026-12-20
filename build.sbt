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

val flatlafVersion  = "3.7.2"
val jeditermVersion = "3.61"
val jacksonVersion  = "2.20.0"

val munit = "org.scalameta" %% "munit" % "1.1.1" % Test

ThisBuild / TreeSitter.core := (ThisBuild / baseDirectory).value / "vendor" / "tree-sitter"
ThisBuild / TreeSitter.rust := (ThisBuild / baseDirectory).value / "vendor" / "tree-sitter-rust"

lazy val common = Seq(
  crossPaths := false,
  exportJars := true,
)

lazy val root = (project in file("."))
  .aggregate((Seq(core, pluginApi, ui, app, kebabEditor) ++ plugins).map(Project.projectToRef): _*)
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
    Compile / resourceGenerators += Def.task {
      TreeSitter.coreLibrary(TreeSitter.core.value, (Compile / resourceManaged).value, streams.value.log)
    }.taskValue,
    Test / fork         := true,
    Test / javaOptions ++= Seq("-Djava.awt.headless=true", "--enable-native-access=ALL-UNNAMED"),
  )

def plugin(name: String): Project =
  Project(s"xide-$name-plugin", file(s"xide-standard-plugins/xide-$name-plugin"))
    .dependsOn(pluginApi, ui)
    .settings(common)

lazy val folderTreePlugin = plugin("folder-tree")
lazy val logsPlugin       = plugin("logs")
lazy val problemsPlugin   = plugin("problems").settings(libraryDependencies += munit)
lazy val rcPlugin         = plugin("rc")
lazy val rustFilePlugin   = plugin("rust-file")
  .settings(
    libraryDependencies ++= Seq(
      "com.fasterxml.jackson.core" % "jackson-databind" % jacksonVersion,
      munit,
    ),
    Test / fork         := true,
    Test / javaOptions  += "--enable-native-access=ALL-UNNAMED",
    Compile / resourceGenerators += Def.task {
      TreeSitter.grammar("rust", TreeSitter.rust.value, (Compile / resourceManaged).value, streams.value.log)
    }.taskValue,
  )
lazy val searchPlugin     = plugin("search").settings(libraryDependencies += munit)
lazy val settingsPlugin   = plugin("settings")

lazy val terminalPlugin = plugin("terminal")
  .settings(
    libraryDependencies ++= Seq(
      "org.jetbrains.pty4j"    % "pty4j"         % "0.13.12",
      "org.jetbrains.jediterm" % "jediterm-ui"   % jeditermVersion,
      "org.jetbrains.jediterm" % "jediterm-core" % jeditermVersion,
    ),
  )

lazy val kebabEditor = Project("kebab-editor", file("vendor/KebabEditor/editor"))
  .settings(
    crossPaths       := false,
    exportJars       := true,
    autoScalaLibrary := false,
    publish / skip   := true,
    target           := (ThisBuild / baseDirectory).value / "target" / "kebab-editor",
    version          := Kebab.version((ThisBuild / baseDirectory).value / "vendor" / "KebabEditor"),

    libraryDependencies ++= Seq(
      "com.formdev"               % "flatlaf"                 % flatlafVersion,
      "com.formdev"               % "flatlaf-extras"          % flatlafVersion,
      "com.formdev"               % "flatlaf-intellij-themes" % flatlafVersion,
      "com.fasterxml.jackson.core" % "jackson-databind"       % jacksonVersion,
      "com.google.guava"          % "guava"                   % "33.4.6-jre",
      "org.jogamp.jogl"           % "jogl-all-main"           % "2.6.0",
      "org.jogamp.gluegen"        % "gluegen-rt-main"         % "2.6.0",
      "org.projectlombok"         % "lombok"                  % "1.18.48" % Provided,
    ),

    Compile / javacOptions ++= Seq("-encoding", "UTF-8", "-proc:full"),
    Compile / doc / sources := Nil,
    Test / unmanagedSourceDirectories   := Nil,
    Test / unmanagedResourceDirectories := Nil,

    Compile / unmanagedResources / excludeFilter := "application.properties",
    Compile / resourceGenerators += Def.task {
      Seq(Kebab.applicationProperties(baseDirectory.value, (Compile / resourceManaged).value, version.value))
    }.taskValue,
  )

lazy val kebabPlugin = plugin("kebab").dependsOn(kebabEditor)

lazy val plugins = Seq(folderTreePlugin, kebabPlugin, logsPlugin, problemsPlugin, rcPlugin, rustFilePlugin, searchPlugin, settingsPlugin, terminalPlugin)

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

    Dist.packageApp := Dist.packageImage(
      (Runtime / fullClasspath).value.files,
      (Compile / packageBin).value,
      version.value,
      baseDirectory.value / "src" / "main" / "packaging",
      target.value / "package",
      streams.value.log,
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
