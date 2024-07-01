ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "3.3.3"

lazy val root = (project in file("."))
  .settings(
    name := "QuickbooksInvoiceBuilder"
  )

val Versions = new {
  val circeVersion = "0.14.7"
  val scalaTestScalaCheck = "3.2.18.0"
  val quickbooksOnline = "6.3.0"
}

libraryDependencies ++= {
  import Versions.*
  Seq(
    "io.circe" %% "circe-core" % circeVersion,
    "io.circe" %% "circe-generic" % circeVersion,
    "io.circe" %% "circe-parser" % circeVersion,
    //"com.intuit.quickbooks-online" % "ipp-v3-java-devkit" % quickbooksOnline,
    "com.intuit.quickbooks-online" % "oauth2-platform-api" % quickbooksOnline,

    // Tests
    "org.scalatestplus" %% "scalacheck-1-17" % scalaTestScalaCheck % Test,
    "org.scalatest" %% "scalatest" % "3.2.18" % Test

  )
}

scalacOptions ++= Seq(
  "-Xmax-inlines", "120"
)
