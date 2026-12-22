// The pages' script, Scala.js, not published: a resource of the server's (`skillsjars/skillsjars.js`)
enablePlugins(ScalaJSPlugin, Tailwind4sPlugin)

name := "skillsjars-client"

libraryDependencies += "org.scala-js" % "scalajs-dom_sjs1_3" % "2.8.1"

// its classes checked against the server's theme, without a stylesheet of its own: the server's has their CSS, from
// the linked script (one of its resources)
tailwind4sSource := (LocalRootProject / baseDirectory).value / "src" / "main" / "tailwind"
tailwind4sCompile / skip := true

// one script, `skillsjars/skillsjars.js`, in a directory the server takes its resources from
Compile / scalaJSModuleInitializers +=
  org.scalajs.linker.interface.ModuleInitializer.mainMethodWithArgs("SkillsJars", "main").withModuleID("skillsjars")
// the release link (`fullLinkJS`, what goes in the server's jar): minified (Scala.js's own minifier), without a
// source map
Compile / fullLinkJS / scalaJSLinkerConfig ~= (_.withSourceMap(false).withMinify(true))
Compile / fullLinkJS / scalaJSLinkerOutputDirectory := target.value / "linked" / "skillsjars"

publish / skip := true
