package nsu.turing

import TestsCommon._
import org.scalatest.funsuite.AnyFunSuite

import java.nio.file.{Files, Path}
import scala.util.matching.Regex

class TestRunnerSuite extends AnyFunSuite {

  private val INVERT_PROG =
    RunDescription(
      TuringMachineDescription(INVERT_PROGRAM, List(RightSidedTape(DEFAULT_SYMBOL))),
      START, STOP, Regex.quote("|"), None)

  private def run(content: String, maxIter: Int = 1000): (String, ExitCode, String) = {
    val (t, c) = output(traceEnabled = false, verboseEnabled = false)
    val path: Path = Files.createTempFile("testrunner-", ".test")
    try {
      Files.writeString(path, content)
      val code = TestRunner.runTests(c, path.toString, INVERT_PROG, maxIter)
      (t.string(), code, path.toString)
    } finally {
      Files.deleteIfExists(path): Unit
    }
  }

  test("Empty test file is an error") {
    val (out, code, file) = run("")
    assert(out == s"Cannot run tests: $file does not contain any tests\n")
    assert(code == ExitCode.Failure)
  }

  test("Test file with only comments and blanks is an error") {
    val (out, code, file) = run(
      """// a comment
        |
        |   // another
        |""".stripMargin)
    assert(out == s"Cannot run tests: $file does not contain any tests\n")
    assert(code == ExitCode.Failure)
  }

  test("Mismatched output fails the run") {
    val (out, code, _) = run("t1 : # -> #0#")

    assert(out.startsWith(
      """Running 1 tests:
        |  1 / 1: t1 ...failed!
        |Failure: Actual output differs from expected
        |Error trace:
        |============
        |""".stripMargin))
    assert(out.endsWith("============\n"))
    assert(code == ExitCode.Failure)
  }

  test("Termination while ERROR was expected fails the run") {
    val (out, code, _) = run("t1 : # -> ERROR")

    assert(out.contains("Failure: Reached termination state while expected ERROR."))
    assert(code == ExitCode.Failure)
  }

  test("Expected ERROR passes when a rule is missing") {
    val (out, code, _) = run("t1 : 0 -> ERROR")

    assert(out ==
      """Running 1 tests:
        |  1 / 1: t1 ...success in 2 iterations.
        |""".stripMargin)
    assert(code == ExitCode.Success)
  }

  test("Running out of iterations fails the run") {
    val (out, code, _) = run("t1 : # -> #", maxIter = 2)

    assert(out.contains(
      "Failure: Performed 2 transitions and not reached termination or error state. " +
        s"Maybe you should increase ${Config.MAX_TRANSITIONS_OPTION}?"))
    assert(code == ExitCode.Failure)
  }

  test("Input with wrong number of tapes is rejected") {
    val (out, code, _) = run("t1 : #|# -> #")

    assert(out == "Cannot run tests: Test t1 defines 2 tapes for input, but the program uses 1\n")
    assert(code == ExitCode.Failure)
  }

  test("Expected output with wrong number of tapes is rejected") {
    val (out, code, _) = run("t1 : # -> #|#")

    assert(out == "Cannot run tests: Test t1 defines 2 tapes for output, but the program uses 1\n")
    assert(code == ExitCode.Failure)
  }

  test("Failure stops the run before later tests") {
    val (out, code, _) = run(
      """t1 : # -> #
        |t2 : # -> #0#
        |t3 : # -> #
        |""".stripMargin)

    assert(out.contains("1 / 3: t1 ...success"))
    assert(out.contains("2 / 3: t2 ...failed!"))
    assert(!out.contains("3 / 3"))
    assert(code == ExitCode.Failure)
  }

  test("Comments and blank lines in the test file are ignored") {
    val (out, code, _) = run(
      """// leading comment
        |t1 : # -> # // trailing comment
        |
        |t2 : #0# -> #1#
        |""".stripMargin)

    assert(out ==
      """Running 2 tests:
        |  1 / 2: t1 ...success in 3 iterations.
        |  2 / 2: t2 ...success in 4 iterations.
        |""".stripMargin)
    assert(code == ExitCode.Success)
  }
}
