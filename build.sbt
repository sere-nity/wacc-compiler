val scala3Version = "3.6.3"

lazy val compileProject = taskKey[Unit]("Recompile project before running test suite.")

lazy val root = project
  .in(file("."))
  .settings(
    compileProject := {
      import scala.sys.process._
      println("Making project...")
      "scala --power package . -f -o wacc-compiler-test --assembly".!!
    },
    name := "wacc-tester",
    version := "0.1.0",
    scalaVersion := scala3Version,
    
    libraryDependencies ++= Seq(
      "org.scalatest" %% "scalatest" % "3.2.19" % Test,
      "com.lihaoyi" %% "os-lib" % "0.11.3"
    ),
    
    // Parallelise tests
    Test / parallelExecution := true,
    // Use custom test reporter
    Test / testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-C", "wacc.CustomTestReporter"),
    // Set max number of parallel tests
    Test / concurrentRestrictions += Tags.limit(Tags.Test, 4),
    // Add compileProject task as dependency to ensure code is recompiled
    Test / test := (Test / test).dependsOn(compileProject).value
  )
