import org.scalajs.linker.interface.ESVersion

name := "league-plans"

ThisBuild / scalaVersion := "3.9.0"
ThisBuild / scalacOptions ++= List(
  "-deprecation",
  "-encoding", "utf-8",
  "-feature",
  "-unchecked",
  "-Wenum-comment-discard",
  "-Wimplausible-patterns",
  "-Wrecurse-with-default",
  "-Wsafe-init",
  "-Wunused:all",
  "-Wvalue-discard"
)

// Warns when sbt isn't running on the Java version that the workflows use
Global / onLoad := {
  val expected = IO.read((LocalRootProject / baseDirectory).value / ".java-version").trim
  val running = sys.props("java.specification.version")
  (Global / onLoad).value.andThen { state =>
    if (running != expected)
      state.log.warn(s"The build is tested on Java $expected, but this is Java $running")
    state
  }
}

lazy val root =
  (project in file("."))
    .aggregate(
      codec.jvm, codec.js,
      common.jvm, common.js,
      scrapeapplier.jvm, scrapeapplier.js,
      appdatabuilder,
      scraper,
      maprenderer,
      uicommon,
      planformat,
      shareworker,
      ui,
      taskimporter,
      scrapereviewer
    )

lazy val codec =
  crossProject(JVMPlatform, JSPlatform).in(file("codec"))
    .settings(
      libraryDependencies ++= List(
        "org.scalatest" %%% "scalatest" % "3.2.20" % "test",
        "org.scalatestplus" %%% "scalacheck-1-19" % "3.2.20.0" % "test"
      )
    )

val circeVersion = "0.14.16"

lazy val common =
  crossProject(JVMPlatform, JSPlatform).in(file("common"))
    .settings(
      libraryDependencies ++= List(
        "io.circe" %%% "circe-core" % circeVersion,
        "io.circe" %%% "circe-generic" % circeVersion,
        "io.circe" %%% "circe-parser" % circeVersion
      )
    )
    .dependsOn(codec % "compile->compile;test->test")

/** Applies what a scrape changed to the accepted data: what becomes of each item's ID, and what gets
  * written as a result.
  *
  * Built for the JVM as well as the browser, so that a scrape can be applied without the review
  * tool. Nothing in it reaches the app's bundle.
  */
lazy val scrapeapplier =
  crossProject(JVMPlatform, JSPlatform).in(file("scrapeapplier"))
    .dependsOn(codec % "test->test", common % "compile->compile;test->test")

/** Turns the accepted data into the files that the app loads, once it's been checked.
  *
  * Runs as part of the app's build: see `gameData`. Nothing in it reaches the app's bundle.
  */
lazy val appdatabuilder =
  project.in(file("appdatabuilder"))
    .dependsOn(scrapeapplier.jvm % "compile->compile;test->test")

val logbackVersion = "1.6.4"
val zioVersion = "2.1.26"
val zioLoggingVersion = "2.5.3"

lazy val scraper =
  project.in(file("scraper"))
    .settings(
      libraryDependencies ++= List(
        "ch.qos.logback" % "logback-classic" % logbackVersion,
        "dev.zio" %% "zio" % zioVersion,
        "dev.zio" %% "zio-streams" % zioVersion,
        "dev.zio" %% "zio-http" % "3.11.6",
        "dev.zio" %% "zio-logging" % zioLoggingVersion,
        "dev.zio" %% "zio-logging-slf4j2" % zioLoggingVersion,
        "org.parboiled" %% "parboiled" % "2.5.1"
      ),
      // Inside sbt, a scrape that fails would still count as a success, because its exit code is
      // lost. In a process of its own, sbt sees the code and fails too.
      run / fork := true,
      // sbt would otherwise start the process in scraper/, but its paths are from the root
      run / baseDirectory := (ThisBuild / baseDirectory).value,
      // Prints the output as it is, rather than as sbt's own log messages
      run / outputStrategy := Some(StdoutOutput)
    )
    .dependsOn(common.jvm % "compile->compile;test->test")

/** Renders the map's tiles from the game cache, for publishing to the map-tiles repository.
  *
  * A JVM tool. Nothing in it reaches the app's bundle.
  */
lazy val maprenderer =
  project.in(file("maprenderer"))
    .settings(
      resolvers += "RuneLite" at "https://repo.runelite.net",
      libraryDependencies ++= List(
        // Pinned: a game update can change the cache format, so this is bumped deliberately.
        // Its slf4j-simple is swapped for logback, which can filter out its noisiest warning.
        ("net.runelite" % "cache" % "1.13.6").exclude("org.slf4j", "slf4j-simple"),
        "ch.qos.logback" % "logback-classic" % logbackVersion
      )
    )
    .dependsOn(common.jvm % "compile->compile;test->test")

val fullLinkOutputDir = taskKey[String]("output directory for `npm run build`")

val scalaJSDomVersion = "2.8.1"

lazy val scalaJSSettings = List(
  scalaJSLinkerConfig ~= (
    _.withModuleKind(ModuleKind.ESModule)
      .withESFeatures(_.withESVersion(ESVersion.ES2017))
  )
)

lazy val viteSettings = List(
  scalaJSUseMainModuleInitializer := true,
  // `npm run dev` reads the bundle from here without asking sbt, because a second sbt can't
  // start while another is still loading. vite.shared.js names the same directory.
  Compile / fastLinkJS / scalaJSLinkerOutputDirectory := target.value / "fastopt",
  fullLinkOutputDir := {
    // Ensure that fullLinkJS has run, then return its output directory
    (Compile / fullLinkJS).value
    (Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value.getAbsolutePath
  }
)

/** Browser façades, their wrappers, and the Laminar components built on top of them.
  *
  * Holds nothing that knows about plans, players or scrapes, so both the app and the tools
  * that maintain its data can build on it.
  */
lazy val uicommon =
  project.in(file("uicommon"))
    .enablePlugins(ScalaJSPlugin)
    .settings(
      scalaJSSettings,
      libraryDependencies ++= List(
        "org.scala-js" %%% "scalajs-dom" % scalaJSDomVersion,
        ("org.scala-js" %%% "scalajs-java-securerandom" % "1.0.0").cross(CrossVersion.for3Use2_13),
        "org.scala-js" %%% "scala-js-macrotask-executor" % "1.1.1",
        "com.raquo" %%% "laminar" % "17.2.1",
        "io.circe" %%% "circe-core" % circeVersion,
        "io.circe" %%% "circe-parser" % circeVersion,
        "io.circe" %%% "circe-scalajs" % circeVersion
      )
    )
    .dependsOn(codec.js % "compile->compile;test->test")

/** What identifies a saved plan, the version of the format it's in, and how its file is read.
  *
  * Apart from the app so that a server can check the plans it's sent without including the app.
  */
lazy val planformat =
  project.in(file("planformat"))
    .enablePlugins(ScalaJSPlugin)
    .settings(
      scalaJSSettings,
      libraryDependencies += "org.scala-js" %%% "scalajs-dom" % scalaJSDomVersion
    )
    .dependsOn(codec.js % "compile->compile;test->test")

/** The server that shared plans are sent to, which runs as a Cloudflare Worker */
lazy val shareworker =
  project.in(file("shareworker"))
    .enablePlugins(ScalaJSPlugin)
    .settings(
      scalaJSSettings,
      // wrangler.jsonc and package.json name these directories
      Compile / fastLinkJS / scalaJSLinkerOutputDirectory := target.value / "fastopt",
      Compile / fullLinkJS / scalaJSLinkerOutputDirectory := target.value / "fullopt"
    )
    .dependsOn(planformat % "compile->compile;test->test")

val gameData = taskKey[File]("Works out the item data that the app loads, and returns the directory it's in")

lazy val gameDataSettings = List(
  gameData := {
    val log = streams.value.log
    val checkout = GameData.find((LocalRootProject / baseDirectory).value)
    val output = target.value / "game-data"
    val classpath = (appdatabuilder / Runtime / fullClasspath).value.files
    val runner = (appdatabuilder / Compile / run / Keys.runner).value

    val build =
      FileFunction.cached(streams.value.cacheDirectory, FilesInfo.hash) { _ =>
        runner
          .run(
            "com.leagueplans.appdatabuilder.AppDataBuilder",
            classpath,
            List(checkout.directory.getPath, output.getPath),
            log
          )
          .get
        Set(output / "items.json", output / "retiredItems.json")
      }

    // Built again if the data changes, or the code that reads it
    build(classpath.filter(_.isDirectory).flatMap(_.allPaths.get()).filter(_.isFile).toSet + checkout.items)

    val (commit, date) = checkout.version.getOrElse(("unknown", "unknown"))
    log.info(s"The game data is from $date (commit $commit), in ${checkout.directory}")
    // For vite.config.js
    IO.write(
      output / "source.json",
      s"""{"directory":"${checkout.directory.getPath.replace('\\', '/')}","commit":"$commit","date":"$date"}"""
    )
    output
  },
  // The app can't be run, tested, or built without the data
  Compile / fastLinkJS := (Compile / fastLinkJS).dependsOn(gameData).value,
  Compile / fullLinkJS := (Compile / fullLinkJS).dependsOn(gameData).value,
  Test / fastLinkJS := (Test / fastLinkJS).dependsOn(gameData).value
)

lazy val ui =
  project.in(file("ui"))
    .enablePlugins(ScalaJSPlugin)
    .settings(scalaJSSettings, viteSettings, gameDataSettings)
    .dependsOn(codec.js % "test->test", common.js, planformat, uicommon)

/** A tool for reconciling a new league's task list against the one already published. */
lazy val taskimporter =
  project.in(file("taskimporter"))
    .enablePlugins(ScalaJSPlugin)
    .settings(scalaJSSettings, viteSettings)
    .dependsOn(codec.js % "test->test", common.js, uicommon)

/** A tool for reviewing what a scrape changed before any of it reaches the app. */
lazy val scrapereviewer =
  project.in(file("scrapereviewer"))
    .enablePlugins(ScalaJSPlugin)
    .settings(scalaJSSettings, viteSettings)
    .dependsOn(codec.js % "test->test", common.js, scrapeapplier.js, uicommon)
