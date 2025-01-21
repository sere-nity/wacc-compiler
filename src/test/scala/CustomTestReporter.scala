package wacc

import org.scalatest.Reporter
import org.scalatest.events._

class CustomTestReporter extends Reporter {
  def apply(event: Event): Unit = event match {
    case TestFailed(ordinal, message, suiteName, suiteId, suiteClassName, testName, testText, recordedEvents, analysis, throwable, duration, formatter, location, rerunner, payload, threadName, timeStamp) =>
      println(s"$testName *** FAILED ***")
      println(s"  $message")
    case TestSucceeded(ordinal, suiteName, suiteId, suiteClassName, testName, testText, recordedEvents, duration, formatter, location, rerunner, payload, threadName, timeStamp) =>
      println(s"$testName *** PASSED ***")
    case _ => // Ignore other events
  }
}
