scalaVersion := "3.10.1"

lazy val root = rootProject
  .settings(
    name := "advent-2026",
    libraryDependencies ++= Seq(
      "org.scala-lang.modules" %% "scala-parallel-collections" % "1.0.4",
      //You can add library dependencies here, for example,
      //"org.scalatest" %% "scalatest" % "3.2.19" % Test,
      //"org.scalameta" %% "munit" % "1.2.3" % Test
      "org.ejml" % "ejml-all" % "0.46.0"
    )
  )
