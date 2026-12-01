import Dependencies.*

ThisBuild / organization := "io.tyoras"
ThisBuild / scalaVersion := "3.10.1"

ThisBuild / tlBaseVersion    := "0.4"
ThisBuild / tlFatalWarnings  := false // no need for fatal warnings in this project
ThisBuild / tlJdkRelease     := Some(25)

lazy val commonSettings = Seq(
  update / evictionWarningOptions := EvictionWarningOptions.empty,
  scalafmtPrintDiff               := true
)

ThisBuild / coverageMinimumStmtTotal := 75
ThisBuild / coverageFailOnMinimum    := false

Global / lintUnusedKeysOnLoad := false

lazy val baklavaSettings = inConfig(Test)(
  BaklavaSbtPlugin.settings(Test) ++ Seq(
    fork := false,
    baklavaGenerateConfigs := Map(
      "openapi-info" ->
        s"""
           |{
           |  "openapi" : "3.0.1",
           |  "info" : {
           |    "title" : "Cards API",
           |    "version" : "${version.value}"
           |  },
           |  "servers" : [
           |    {
           |      "url" : "${sys.env.getOrElse("BASE_URL", "http://localhost:8080")}",
           |      "description" : "Resolved from BASE_URL at generation time; override per deployment"
           |    }
           |  ]
           |}
           |""".stripMargin,
      "views" -> """[{ "name": "client", "filter": "path-excludes:^/admin/" }]"""
    ),
    // Baklava's output dir is hardcoded to target/baklava: copy the generated OpenAPI spec to dev_env so the local Swagger UI
    // (dev_env/swagger-ui, which loads ../openapi.yml) can use it. sbt runs the cleanup hooks concurrently, so the copy is chained
    // inside the plugin's own cleanup hook (the one generating the docs) to be sure it runs after the generation
    Test / testOptions := (Test / testOptions).value.map {
      case Tests.Cleanup(generate) =>
        Tests.Cleanup { (loader: ClassLoader) =>
          generate(loader)
          val generated = new File("target/baklava/openapi/openapi.yml")
          if (generated.exists()) IO.copyFile(generated, new File("dev_env/openapi.yml"))
        }
      case other => other
    }
  )
)

lazy val cards = (project in file(".")).aggregate(core, persistence, cli, server, shared)

lazy val core = (project in file("modules/core"))
  .settings(
    commonSettings,
    libraryDependencies ++= coreDeps ++ coreTestDeps,
    buildInfoKeys    := Seq[BuildInfoKey](version),
    buildInfoPackage := "io.tyoras.cards",
    buildInfoOptions += BuildInfoOption.BuildTime,
    coverageExcludedPackages := ".*BuildInfo.scala",
    // needed by the circe golden codec tests
    Test / classLoaderLayeringStrategy := ClassLoaderLayeringStrategy.Flat
  )
  .enablePlugins(BuildInfoPlugin)

lazy val persistence = (project in file("modules/persistence"))
  .settings(
    commonSettings,
    libraryDependencies ++= persistenceDeps ++ persistenceTestDeps
  )
  .dependsOn(core)

lazy val cli = (project in file("modules/cli"))
  .settings(
    commonSettings,
    run / connectInput := true,
    run / fork := true,
    cliPackagingSettings,
    libraryDependencies ++= cliDeps ++ cliTestDeps,
    coverageExcludedPackages := "io\\.tyoras\\.cards\\.cli\\.local\\..*",
    // the remote cli configuration is read from env variables
    Test / fork     := true,
    Test / envVars  := Map(
      "CARDS_CLI_API_URI"   -> "http://localhost:1",
      "CARDS_CLI_WS_URI"    -> "ws://localhost:1",
      "CARDS_CLI_USER_NAME" -> "TestUser",
      "CARDS_CLI_PASSWORD"  -> "test-password"
    )
  )
  .enablePlugins(NativeImagePlugin)
  .dependsOn(core, shared)

lazy val server = (project in file("modules/server"))
  .settings(
    commonSettings,
    serverPackagingSettings,
    libraryDependencies ++= serverDeps ++ serverTestDeps,
    baklavaSettings
  )
  .enablePlugins(NativeImagePlugin, BaklavaSbtPlugin)
  .dependsOn(core, persistence, shared)

lazy val shared = (project in file("modules/shared"))
  .settings(
    commonSettings,
    libraryDependencies ++= sharedDeps ++ sharedTestDeps,
    // needed by the circe golden codec tests
    Test / classLoaderLayeringStrategy := ClassLoaderLayeringStrategy.Flat
  ).dependsOn(core % "compile->compile;test->test")

lazy val cliPackagingSettings = Seq(
  Compile / mainClass := Some("io.tyoras.cards.cli.remote.Launcher")
) ++ graalVMPackagingSettings

lazy val serverPackagingSettings = Seq(
  Compile / mainClass := Some("io.tyoras.cards.server.Main")
) ++ graalVMPackagingSettings

lazy val graalVMPackagingSettings = Seq(
  nativeImageOptions ++= Seq(
    "-H:+ReportExceptionStackTraces",
    "--initialize-at-run-time=scala.util.Random",
    "--initialize-at-run-time=org.slf4j.LoggerFactory",
    "--initialize-at-run-time=org.slf4j.MDC",
    "--initialize-at-build-time=scala.runtime.Statics$VM",
    "--initialize-at-build-time=ch.qos.logback,ch.qos.logback.classic.Logger",
    "--no-fallback",
    "--static",
    "--libc=musl",
    "--enable-http",
    "--enable-https",
    "-march=compatibility" //so it is compatible with low end machines architecture
  ),
  nativeImageVersion := "25.0.2",
  nativeImageJvm := "graalvm-java25",
  nativeImageReachabilityMetadata := true
)
