ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "2.13.15"
name := "QuickbooksInvoiceBuilder"

lazy val root = (project in file("."))
  .settings(
    name := "QuickbooksInvoiceBuilder"
  )

val Versions = new {
  val circeVersion = "0.14.9"
  val scalaTestScalaCheck = "3.2.18.0"
  val quickbooksOnline = "6.3.0"
  val cats = "3.5.4"
  val catsLogging = "2.7.0"
  val catsEffectTest = "1.5.0"
  val enumeratum = "1.7.4"
  val sttp = "3.9.7"
  val sttpOAuth2 = "0.19.1"
  val newType = "0.4.4"
  val logback = "1.5.6"
  val scalaTest = "3.2.19"
  val typeSafeConfig = "1.4.3"
  //val scalaLogging = "3.9.5"
  val wireMock = "3.8.0"
  val scalaxb = "1.12.0"
  val mockito = "1.17.37"
  val scalaCheckShapeless = "1.3.2"
  val quickLens = "1.9.7"
  val catsRetry = "3.1.3"
  val scaffeine = "5.3.0"
  val parallelCollections = "1.2.0"
}

scalacOptions ++= Seq("-Ymacro-annotations", "-deprecation", "-feature", "-language:implicitConversions")

libraryDependencies ++= {
  import Versions._
  Seq(
    "io.circe" %% "circe-core" % circeVersion,
    "io.circe" %% "circe-generic" % circeVersion,
    "io.circe" %% "circe-parser" % circeVersion,
    //"com.intuit.quickbooks-online" % "ipp-v3-java-devkit" % quickbooksOnline,
    //"com.intuit.quickbooks-online" % "oauth2-platform-api" % quickbooksOnline,
    "org.typelevel" %% "cats-effect" % cats,
    "org.typelevel" %% "log4cats-slf4j" % catsLogging,
    "com.beachape" %% "enumeratum-circe" % enumeratum,
    /*    "org.polyvariant" %% "sttp-oauth2-cache" % sttpOAuth2,
        "org.polyvariant" %% "sttp-oauth2" % sttpOAuth2,
        "org.polyvariant" %% "sttp-oauth2-circe" % sttpOAuth2,*/
    "com.softwaremill.sttp.client3" %% "async-http-client-backend-cats" % sttp,
    "com.softwaremill.sttp.client3" %% "circe" % sttp,
    "ch.qos.logback" % "logback-classic" % logback,
    "com.typesafe" % "config" % typeSafeConfig,
    "io.estatico" %% "newtype" % newType,
    //"com.typesafe.scala-logging" %% "scala-logging" % scalaLogging,
    "io.circe" %% "circe-literal" % circeVersion,
    "com.softwaremill.quicklens" %% "quicklens" % quickLens,
    "com.github.cb372" %% "cats-retry" % catsRetry intransitive(),
    "com.github.blemale" %% "scaffeine" % scaffeine,

    // Tests
    "org.scalatestplus" %% "scalacheck-1-18" % scalaTestScalaCheck % Test,
    "com.github.alexarchambault" %% "scalacheck-shapeless_1.18" % scalaCheckShapeless % Test,

    "org.scalatest" %% "scalatest" % scalaTest % Test,
    "org.typelevel" %% "cats-effect-testing-scalatest" % catsEffectTest % Test,
    "org.wiremock" % "wiremock" % wireMock % Test,
    "org.mockito" %% "mockito-scala" % mockito % Test,
    "org.mockito" %% "mockito-scala-cats" % mockito % Test,
    "org.scala-lang.modules" %% "scala-parallel-collections" % parallelCollections
  )
}
