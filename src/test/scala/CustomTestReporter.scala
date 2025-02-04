package wacc

import org.scalatest.Reporter
import org.scalatest.events._

class CustomTestReporter extends Reporter {
  def apply(event: Event): Unit = event match {
    case TestFailed(ordinal, message, suiteName, suiteId, suiteClassName, testName, testText, recordedEvents, analysis, throwable, duration, formatter, location, rerunner, payload, threadName, timeStamp) =>
      println("")
      println(s"$testName ${Console.RED}*** FAILED ***${Console.RESET} in ${duration.getOrElse("???")}ms")
      println(s"${Console.BOLD}  $message${Console.RESET}")
      println("")
      val (output, error) = payload.getOrElse("").asInstanceOf[(String, String)]
      println(s"${Console.YELLOW}${output}\n${Console.RED}${error}${Console.RESET}")
    case TestSucceeded(ordinal, suiteName, suiteId, suiteClassName, testName, testText, recordedEvents, duration, formatter, location, rerunner, payload, threadName, timeStamp) =>
      println(s"${Console.BLUE}$testName ${Console.GREEN}*** PASSED ***${Console.RESET}")
    case _ => // Ignore other events
  }
}
