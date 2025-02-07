package wacc

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scala.sys.process._
import org.scalatest.concurrent.TimeLimits._
import org.scalatest.time.{Span, Seconds}
import org.scalatest.concurrent.{Signaler, ThreadSignaler}
import org.scalatest.Payloads.withPayload
import org.scalatest.ParallelTestExecution

// doesn't actually do anything as of now; see
// https://www.scalatest.org/scaladoc/3.0.6/org/scalatest/concurrent/TimeLimits.html
// for why I tried putting this here
val signaler: Signaler = ThreadSignaler

trait WACCTestHelper extends AnyFlatSpec with Matchers with ParallelTestExecution {
  protected def runWACC(file: os.Path): (Int, String, String) = {
    val command = s"./wacc-compiler-test ${file}"
    val process = Process(command)
    val output = new StringBuilder
    val error = new StringBuilder
    val exitCode = process ! ProcessLogger(
      (o: String) => output.append(o + "\n"),
      (e: String) => error.append(e + "\n")
    )
    // println(s"Running command: $command")
    // println(s"Exit code: $exitCode")
    // println(s"Output: ${output.toString}")
    // println(s"Error: ${error.toString}")
    (exitCode, output.toString, error.toString)
  }

  protected def processWACCFiles(
    baseDir: String,
    splitPath: String,
    testDescription: String,
    expectedExitCode: Int,
    testCategory: String  // "valid", "syntax", or "semantic"
  ): Unit = {
    val basePath = os.pwd / os.RelPath(baseDir)
    if (!os.exists(basePath)) {
      println(s"Warning: Directory not found: $baseDir")
      return
    }

    // Get all subdirectories
    val subdirs = os.list(basePath)
      .filter(os.isDir(_))
      .map(_.last.toString)
      .toList

    // For each subdirectory, create a test class dynamically
    subdirs.foreach { subdir =>
      val subPath = basePath / subdir
      val files = os.walk.stream(subPath)
        .filter(path => os.isFile(path))
        .filter(_.toString.endsWith(".wacc"))
        .toList
        .sortBy(_.toString)

      // Only create test class if there are .wacc files
      if (files.nonEmpty) {
        // Create a behavior for this category-subdir test group
        behavior of s"$testCategory.$subdir"

        // Process files in the directory
        files.foreach { file =>
          val index = file.toString.indexOf(splitPath)
          val relativePath = if (index >= 0) file.toString.substring(index + splitPath.length) else file.toString
          it should s"$testDescription: $relativePath" in {
            failAfter(Span(100, Seconds)) { // FIXME this doesn't actually work because the
                                          // infinite loops that are caused sometimes
                                          // make it very difficult to kill the program
              val (exitCode, output, error) = runWACC(file)
              withPayload((output, error)) {
                exitCode should be (expectedExitCode)
              }
            }
          }
        }
      }
    }
  }
}