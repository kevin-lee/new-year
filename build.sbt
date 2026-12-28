import ProjectInfo.*
import org.scalajs.linker.interface.ModuleSplitStyle

ThisBuild / scalaVersion := props.ProjectScalaVersion
ThisBuild / organization := "io.kevinlee"
ThisBuild / scalacOptions ++= List("-deprecation", "-feature", "-unchecked", "-Wunused:all", "-Wvalue-discard")
// Each `Eq` and `Show` that kittens derives inlines code with a `@nowarn` that suppresses no warning
// here. Scala then warns with no source position, and `-Werror` fails the build. So this message is silent.
ThisBuild / scalacOptions += "-Wconf:msg=@nowarn annotation does not suppress any warnings:s"

lazy val testDeps = Def.setting(
  libs.tests.munit.value :: libs.tests.hedgehogLibs.value
)

/* Checks the language files in the folder `i18n`, and writes the Scala code of the languages for `core`. */
lazy val languages = project
  .in(file("modules/languages"))
  .settings(
    name := "languages",
    libraryDependencies ++= List(
      libs.catsCore.value,
      libs.kittens.value,
      libs.circeCore.value,
      libs.circeParser.value,
    ) ++ testDeps.value,
    testFrameworks += TestFramework("hedgehog.sbt.Framework"),
  )

// Runs again only when a language file or the generator changes. An error in a language file stops the build.
lazy val generateLanguages = Def.task {
  given FileConverter = fileConverter.value

  val folder    = (ThisBuild / baseDirectory).value / "i18n"
  val target    = (Compile / sourceManaged).value / "kevinlee" / "newyear" / "i18n" / "Languages.scala"
  val classpath = (languages / Compile / fullClasspath).value.files
  val runner    = (languages / Compile / run / Keys.runner).value
  val log       = streams.value.log
  val generate  = FileFunction.cached(streams.value.cacheDirectory / "languages", FileInfo.hash, FileInfo.exists) { _ =>
    runner
      .run("kevinlee.newyear.languages.GenerateLanguages", classpath, List(folder.getPath, target.getPath), log)
      .get
    Set(target)
  }
  val generator = (languages / Compile / classDirectory).value
  generate(((folder ** "*.json") +++ (generator ** "*.class")).get().toSet).toSeq
}

// The pure logic. The tests run on the JVM and in Node.js, because the browser runs the Scala.js build.
lazy val core = crossProject(JSPlatform, JVMPlatform)
  .withoutSuffixFor(JVMPlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/core"))
  .settings(
    name := "core",
    libraryDependencies ++= List(
      libs.catsCore.value,
      libs.kittens.value,
      libs.circeCore.value,
      libs.circeParser.value,
      libs.refined4sCore.value,
      libs.refined4sCats.value,
    ) ++ testDeps.value,
    Compile / sourceGenerators += generateLanguages.taskValue,
    testFrameworks += TestFramework("hedgehog.sbt.Framework"),
  )
  .jvmSettings(
    // The tests that compare the code with the libraries of Java.
    Test / unmanagedSourceDirectories += (ThisBuild / baseDirectory).value / "modules/core/src/test/scala-jvm"
  )

lazy val web = project
  .in(file("modules/web"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(core.js)
  .settings(
    name := "web",
    // `derives` in `Effect` inlines one step for each case, and the default limit of 32 is not sufficient.
    scalacOptions += "-Xmax-inlines:64",
    scalaJSUseMainModuleInitializer := true,
    Compile / mainClass := Some("kevinlee.newyear.Main"),
    // The tests run in Node.js with no page. They do not start the application.
    Test / scalaJSUseMainModuleInitializer := false,
    scalaJSLinkerConfig ~= {
      _.withModuleKind(ModuleKind.ESModule)
        .withModuleSplitStyle(ModuleSplitStyle.SmallModulesFor(List("kevinlee.newyear")))
    },
    libraryDependencies ++= List(
      libs.tyrianIo.value,
      libs.catsEffect.value,
      libs.scalaJsDom.value,
    ) ++ testDeps.value,
    testFrameworks += TestFramework("hedgehog.sbt.Framework"),
  )

// The names of the libraries that the script of the site is built with. `LicenseNoticesSpec` compares them with the notices.
lazy val listLibraries = Def.task {
  val target = (Test / resourceManaged).value / "web-libraries.txt"
  val jars   = (web / Runtime / externalDependencyClasspath).value.map(_.data.name)
  IO.write(target, jars.distinct.sorted.mkString("", "\n", "\n"))
  Seq(target)
}

/* Writes `index.html` on the JVM, with the Google tag when `GA_TRACKING_ID` is set (see `GenerateSite`). */
lazy val gen = project
  .in(file("modules/gen"))
  .dependsOn(core.jvm)
  .settings(
    name := "gen",
    libraryDependencies ++= libs.tyrianTags.value :: testDeps.value,
    Test / resourceGenerators += listLibraries.taskValue,
    testFrameworks += TestFramework("hedgehog.sbt.Framework"),
    Compile / mainClass := Some("kevinlee.newyear.gen.GenerateSite"),
    // `gen/run` runs in its own JVM, in the root folder of the repository, so it writes `index.html` there.
    Compile / run / fork := true,
    Compile / run / baseDirectory := (ThisBuild / baseDirectory).value,
  )

lazy val root = project
  .in(file("."))
  .enablePlugins(GitHubPagesPlugin)
  .aggregate(languages, core.jvm, core.js, web, gen)
  .settings(
    name := props.RepoName,
    gitHubPagesOrgName := props.GitHubUsername,
    gitHubPagesRepoName := props.RepoName,
    gitHubPagesSiteDir := baseDirectory.value / "dist",
    // GitHub can time out (422) on one "create a tree" request with many files, so the plugin uses smaller requests.
    gitHubPagesPublishTreeBatchMaxEntries := 50,
  )
