// skillsjars.com: the server (this directory) and its pages' script (`client`, Scala.js, not published). sbt 2
// applies the bare settings here to every project; the server's own are in `root`'s settings, and the client's in
// client/build.sbt.

// Hack Alert: This is the default when not in buildpacks (i.e. `default`)
// In buildpacks it is javadoccentral which puts it alphabetically after dev.zio.zio-constraintless_3-0.3.1.jar
// This causes the wrong Main-Class to get picked up.
// https://github.com/paketo-buildpacks/executable-jar/issues/206
organization := "default"

// so we don't have to wait on Maven Central sync
//resolvers += "OSS Staging" at "https://oss.sonatype.org/content/groups/staging"

scalacOptions ++= Seq(
  //"-Yexplicit-nulls", // doesn't seem to work anymore
  "-language:strictEquality",
  // "-Xfatal-warnings", // doesn't seem to work anymore
)

scalaVersion := "3.10.1"

val zioVersion = "2.1.28"

lazy val client = project in file("client")

lazy val root = (project in file("."))
  .enablePlugins(JavaAppPackaging, Tailwind4sPlugin)
  .aggregate(client)
  .settings(
    name := "skillsjars",

    Test / fork := true,

    libraryDependencies ++= Seq(
      "dev.zio" %% "zio"                    % zioVersion,
      "dev.zio" %% "zio-concurrent"         % zioVersion,
      "dev.zio" %% "zio-cache"              % "0.4.1",
      "dev.zio" %% "zio-logging"            % "2.5.5",
      "dev.zio" %% "zio-direct"             % "1.0.0-RC7",
      "dev.zio" %% "zio-http"               % "3.12.1",
      "com.jamesward" %% "zio-http-mcp"     % "0.16.4",
      "com.jamesward" %% "zio-mavencentral" % "0.22.0",
      "com.jamesward" %% "zio-http-guard"   % "0.4.2",
      // Previously transitive via zio-mavencentral <= 0.5.4; now declared
      // directly because zio-mavencentral dropped its zip dep.
      "dev.zio" %% "zio-streams-compress-zip" % "3.0.2",

      "org.eclipse.jgit" % "org.eclipse.jgit" % "8.0.0.202612020050-r",

      "org.scala-lang.modules" %% "scala-xml" % "2.5.0",
      "org.virtuslab" %% "scala-yaml" % "0.3.3",
      "dev.zio" %% "zio-config"           % "4.1.3",
      "dev.zio" %% "zio-config-typesafe"  % "4.1.3",

      "dev.zio" %% "zio-logging-slf4j2-bridge" % "2.5.5",

      "dev.zio" %% "zio-test"           % zioVersion % Test,
      "dev.zio" %% "zio-test-sbt"       % zioVersion % Test,
      "dev.zio" %% "zio-test-magnolia"  % zioVersion % Test,
    ),

    Test / run / mainClass := Some("TestApp"),

    // Serial GC: on the 512 MB dyno, with heroku/jvm's -Xmx300m, G1's ~55 MB of native structures put the process at
    // the quota once the heap had grown to its max (R14, #95). Added to the buildpack's JAVA_OPTS by the launcher.
    Universal / javaOptions += "-J-XX:+UseSerialGC",

    // The pages' stylesheet: Tailwind compiled in the build (tailwind4s) from src/main/tailwind/skillsjars.css, for
    // the classes of the pages and of their script (the linked skillsjars.js, one of the resources), into the
    // resources served as /static
    tailwind4sTarget := (Compile / resourceManaged).value / "skillsjars",

    // The pages' script, linked for release from `client`, as the resource `skillsjars/skillsjars.js`
    Compile / unmanagedResourceDirectories +=
      (client / Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value.getParentFile,
    Compile / unmanagedResources := (Compile / unmanagedResources).dependsOn(client / Compile / fullLinkJS).value,

    // SkillsJars — Agent Skills unpacked onto the filesystem (see AGENTS.md).
    // Declared in the plugin's `Skills` config so they stay off the compile/runtime classpath.
    skillsJarsOutputDir := Some(file(".kiro/skills")),
    libraryDependencies += "com.jamesward" % "skills" % "0.0.35" % Skills,
  )
