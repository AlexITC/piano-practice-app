import org.scalajs.linker.interface.ModuleKind

val munitVersion   = "1.3.6"
val laminarVersion = "17.2.1"
val domVersion     = "2.8.1"

// Scala 3.9.0, sbt 1.13.1 and JDK 25 are kept as the project was built with them;
// relaxing them is possible later (see ADR-006).
ThisBuild / scalaVersion := "3.9.0"
ThisBuild / organization := "com.alexitc.sightreading"

val dist = taskKey[File]("Assemble the static site (index.html, main.js, main.js.map, vexflow.js) into dist/")

// ---------------------------------------------------------------------------
// frontend: the whole app. A Scala.js single-page app (Laminar) plus pure logic
// (package sightreading.shared: no DOM, no Scala.js APIs). Tests run on Node.
// ---------------------------------------------------------------------------
lazy val frontend = project
  .in(file("frontend"))
  .enablePlugins(ScalaJSPlugin)
  .settings(
    name := "sightreading-frontend",
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.NoModule)),
    libraryDependencies ++= Seq(
      "com.raquo"     %%% "laminar"     % laminarVersion,
      "org.scala-js"  %%% "scalajs-dom" % domVersion,
      "org.scalameta" %%% "munit"       % munitVersion % Test
    ),
    dist := {
      val _      = (Compile / fastLinkJS).value
      val linked = (Compile / fastLinkJS / scalaJSLinkerOutputDirectory).value
      val static = (Compile / sourceDirectory).value / "static"
      val out    = (ThisBuild / baseDirectory).value / "dist"
      IO.delete(out)
      IO.copyDirectory(static, out)
      IO.delete(out / "VEXFLOW.md") // provenance note, not part of the site
      IO.copyFile(linked / "main.js", out / "main.js")
      IO.copyFile(linked / "main.js.map", out / "main.js.map")
      streams.value.log.info(s"Static site written to $out")
      out
    }
  )

// ---------------------------------------------------------------------------
// root: aggregates the frontend, publishes nothing
// ---------------------------------------------------------------------------
lazy val root = project
  .in(file("."))
  .aggregate(frontend)
  .settings(
    name           := "sightreading",
    publish / skip := true
  )

addCommandAlias("dist", "frontend/dist")
