package wacc

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scala.sys.process._

trait WACCTestHelper extends AnyFlatSpec with Matchers {
  protected def runWACC(file: os.Path): (Int, String, String) = {
    // XXX we are passing the file name to our parser, not the string contained within the file!
    val command = s"./wacc-compiler-test ${file}"
    val process = Process(command)
    val output = new StringBuilder
    val error = new StringBuilder
    val exitCode = process ! ProcessLogger(
      (o: String) => output.append(o + "\n"),
      (e: String) => error.append(e + "\n")
    )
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
            val (exitCode, _, _) = runWACC(file)
            exitCode should be (expectedExitCode)
          }
        }
      }
    }
  }
}