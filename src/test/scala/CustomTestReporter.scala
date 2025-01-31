package wacc

import org.scalatest.Reporter
import org.scalatest.events._

class CustomTestReporter extends Reporter {
  def apply(event: Event): Unit = event match {
    case TestFailed(ordinal, message, suiteName, suiteId, suiteClassName, testName, testText, recordedEvents, analysis, throwable, duration, formatter, location, rerunner, payload, threadName, timeStamp) =>
      println("")
      println(s"$testName ${Console.RED}*** FAILED ***${Console.RESET}")
      println(s"  $message")
      println("")
    case TestSucceeded(ordinal, suiteName, suiteId, suiteClassName, testName, testText, recordedEvents, duration, formatter, location, rerunner, payload, threadName, timeStamp) =>
      println(s"${Console.BLUE}$testName ${Console.GREEN}*** PASSED ***${Console.RESET}")
    case _ => // Ignore other events
  }
}
