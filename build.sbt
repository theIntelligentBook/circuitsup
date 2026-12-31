enablePlugins(ScalaJSPlugin)

name := "Circuits Up"

// Scala 3.9 is the current Long Term Support release line
scalaVersion := "3.9.0"

// This is an application with a main method
scalaJSUseMainModuleInitializer := true

// Needed while we depend on a -SNAPSHOT version of Veautiful
resolvers += Resolver.sonatypeCentralSnapshots

val veautifulVersion = "0.4.0-SNAPSHOT"

libraryDependencies ++= Seq(
  "com.wbillingsley" %% "doctacular" % veautifulVersion,
  "com.wbillingsley" %% "scatter" % veautifulVersion,
  "org.scalatest" %% "scalatest" % "3.2.19" % Test
)


val deployScript = taskKey[Unit]("Copies the fullOptJS script to deployscripts/")

// Used by GitHub Actions to get the script out from the .gitignored target directory
// Don't run it locally, or you'll find the script gets loaded twice in index.html!
// It mustn't be cached (sbt 2 caches tasks by default), or the file might not be copied.
deployScript := Def.uncached {
  val opt = (Compile / fullOptJS).value
  IO.copyFile(opt.data, new java.io.File("deployscripts/compiled.js"))
}