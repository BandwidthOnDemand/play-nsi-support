name := "play-nsi-support"

organization := "nl.surfnet"

Global / onChangedBuildSource := ReloadOnSourceChanges

scalaVersion := "3.3.9"

scalacOptions ++= Seq(
  "-deprecation",
  "-feature",
  "-unchecked",
  "-Wunused:imports,privates,locals,params",
  "-release:21"
)

Test / publishArtifact := true

// Disable ScalaDoc generation
Compile / doc / sources := Seq.empty
Compile / packageDoc / publishArtifact := false

Test / doc / sources := Seq.empty
Test / packageDoc / publishArtifact := false

val playVersion = "3.0.12"

libraryDependencies ++= Seq(
  "nl.surfnet.bod" % "bod-nsi" % "3.0.1",
  "com.google.guava" % "guava" % "33.8.0-jre",
  "org.glassfish.jaxb" % "jaxb-runtime" % "4.0.9",
  "org.scala-lang.modules" %% "scala-xml" % "2.5.0",
  "org.playframework" %% "play" % playVersion,
  "org.playframework" %% "play-jdbc" % playVersion,
  "org.playframework" %% "play-json" % "3.0.6",
  "org.playframework.anorm" %% "anorm" % "3.1.0",
  // Play's test helpers load HtmlUnitDriver, but these tests do not use its WebSocket client.
  ("org.playframework" %% "play-specs2" % playVersion % "test")
    .exclude("org.eclipse.jetty.websocket", "websocket-client"),
  "org.specs2" %% "specs2-scalacheck" % "4.23.0" % "test",
  "org.postgresql" % "postgresql" % "42.7.15" % "test",
  // plexus-utils 4 moved its xml classes here; maven-model under play-test still needs them.
  "org.codehaus.plexus" % "plexus-xml" % "3.1.1" % "test"
)

// play-test's unused WithBrowser helper pulls Appium through FluentLenium.
ThisBuild / excludeDependencies += ExclusionRule("io.appium")

dependencyOverrides ++= Seq(
  "com.fasterxml.jackson.core" % "jackson-core" % "2.23.0",
  "com.fasterxml.jackson.core" % "jackson-databind" % "2.23.0",
  "com.fasterxml.jackson.core" % "jackson-annotations" % "2.23",
  "com.fasterxml.jackson.datatype" % "jackson-datatype-jdk8" % "2.23.0",
  "com.fasterxml.jackson.datatype" % "jackson-datatype-jsr310" % "2.23.0",
  "com.fasterxml.jackson.module" %% "jackson-module-scala" % "2.23.0",
  "commons-beanutils" % "commons-beanutils" % "1.11.0",
  "org.apache.commons" % "commons-lang3" % "3.22.0",
  "org.codehaus.plexus" % "plexus-utils" % "4.2.0",
  "ch.qos.logback" % "logback-core" % "1.6.8",
  "ch.qos.logback" % "logback-classic" % "1.6.8",
  "at.yawk.lz4" % "lz4-java" % "1.15.0",
  "org.jsoup" % "jsoup" % "1.24.1",
  // Scala 3 compiler/scaladoc toolchain only (scalaInstance), never on the app classpath.
  "org.jline" % "jline-reader" % "3.30.17",
  "org.jline" % "jline-terminal" % "3.30.17",
  "org.jline" % "jline-terminal-jni" % "3.30.17",
  "org.jline" % "jline-native" % "3.30.17",
  "io.opentelemetry" % "opentelemetry-api" % "1.68.0"
)

resolvers += Resolver.typesafeRepo("releases")

githubOwner := "BandwidthOnDemand"
githubRepository := "play-nsi-support"
resolvers += Resolver.githubPackages("BandwidthOnDemand")

Test / testFrameworks := Seq(TestFrameworks.Specs2)

organizationName := "SURFnet B.V."
startYear := Some(2012)
licenses += ("BSD-3-Clause", new URL("file:LICENSE"))
