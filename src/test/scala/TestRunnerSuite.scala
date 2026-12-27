package nsu.turing

import TestsCommon._
import org.scalatest.funsuite.AnyFunSuite

class TestRunnerSuite extends AnyFunSuite {

  private val INVERT_PROG =
    RunDescription(
      TuringMachineDescription(INVERT_PROGRAM, List(RightSidedTape(DEFAULT_SYMBOL))),
      START, STOP)

  private val DEFAULT_MAX_ITER = 1000

  private val NO_TESTS_MESSAGE = "Cannot run tests: no tests provided\n"

  private val ONE_TAPE_PASS = description("t1 : # -> #",
    TestCase("t1", List(List(DEFAULT_SYMBOL)), Some(List(List(DEFAULT_SYMBOL)))))

  private val ONE_TAPE_MISMATCH = description("t1 : # -> #0#",
    TestCase("t1", List(List(DEFAULT_SYMBOL)), Some(List(List(DEFAULT_SYMBOL, l0, DEFAULT_SYMBOL)))))

  private val ONE_TAPE_EXPECTED_ERROR = description("t1 : # -> ERROR",
    TestCase("t1", List(List(DEFAULT_SYMBOL)), None))

  private val ONE_TAPE_MISSING_RULE = description("t1 : 0 -> ERROR",
    TestCase("t1", List(List(l0)), None))

  private val WRONG_INPUT_DIMENSION = description("t1 : #|# -> #",
    TestCase("t1", List(List(DEFAULT_SYMBOL), List(DEFAULT_SYMBOL)), Some(List(List(DEFAULT_SYMBOL)))))

  private val TWO_TAPE_CASE = description("t2 : #|# -> #|#",
    TestCase("t2",
      List(List(DEFAULT_SYMBOL), List(DEFAULT_SYMBOL)),
      Some(List(List(DEFAULT_SYMBOL), List(DEFAULT_SYMBOL)))))

  private val WRONG_OUTPUT_DIMENSION = description("t1 : # -> #|#",
    TestCase("t1", List(List(DEFAULT_SYMBOL)), Some(List(List(DEFAULT_SYMBOL), List(DEFAULT_SYMBOL)))))

  /** `t1 : 0 -> #` — the program has no rule for `0`, so it errors instead of finishing. */
  private val ERROR_WHILE_OUTPUT_EXPECTED = description("t1 : 0 -> #",
    TestCase("t1", List(List(l0)), Some(List(List(DEFAULT_SYMBOL)))))

  private def runCases(tests: TestCase*): (String, ExitCode) = runCases(DEFAULT_MAX_ITER, tests*)

  private def runCases(maxIter: Int, tests: TestCase*): (String, ExitCode) = {
    val (t, c) = output(trace = false, verbose = false)
    val code = TestRunner.runTests(c, tests.toList, INVERT_PROG, maxIter)
    (t.string(), code)
  }

  test("Empty test list is an error") {
    val (out, code) = runCases()
    assert(out == NO_TESTS_MESSAGE)
    assert(code == ExitCode.Failure)
  }

  test("Test case dimensions are validated against the program") {
    assert(ONE_TAPE_PASS.validateDimensions(1).isEmpty)

    assert(TWO_TAPE_CASE.validateDimensions(1)
      .contains("Test t2 defines 2 tapes for input, but the program uses 1"))
    assert(TWO_TAPE_CASE.validateDimensions(2).isEmpty)

    assert(WRONG_OUTPUT_DIMENSION.validateDimensions(1)
      .contains("Test t1 defines 2 tapes for output, but the program uses 1"))
  }

  test("Mismatched output fails the run") {
    val (out, code) = runCases(ONE_TAPE_MISMATCH)

    assert(out.startsWith(
      """Running 1 tests:
        |  1 / 1: t1 ... failed!
        |Failure: Actual output differs from expected: expected `#|0|#`, got `#|#|#`
        |Error trace:
        |============
        |""".stripMargin))
    assert(out.endsWith("============\n"))
    assert(out.contains("Failure: Actual output differs from expected: expected `#|0|#`, got `#|#|#`"))
    assert(code == ExitCode.Failure)
  }

  test("Termination while ERROR was expected fails the run") {
    val (out, code) = runCases(ONE_TAPE_EXPECTED_ERROR)

    assert(out.contains("Failure: Reached termination state while expected ERROR."))
    assert(code == ExitCode.Failure)
  }

  test("Expected ERROR passes when a rule is missing") {
    val (out, code) = runCases(ONE_TAPE_MISSING_RULE)

    assert(out ==
      """Running 1 tests:
        |  1 / 1: t1 ... success in 1 iterations.
        |""".stripMargin)
    assert(code == ExitCode.Success)
  }

  test("Running out of iterations fails the run") {
    val (out, code) = runCases(maxIter = 1, ONE_TAPE_PASS)

    assert(out.contains(
      "Failure: Performed 1 transitions and not reached termination or error state. " +
        s"Maybe you should increase ${Config.MAX_TRANSITIONS_OPTION}?"))
    assert(code == ExitCode.Failure)
  }

  test("Input with wrong number of tapes is rejected") {
    val (out, code) = runCases(WRONG_INPUT_DIMENSION)

    assert(out == "Cannot run tests: Test t1 defines 2 tapes for input, but the program uses 1\n")
    assert(code == ExitCode.Failure)
  }

  test("Expected output with wrong number of tapes is rejected") {
    val (out, code) = runCases(WRONG_OUTPUT_DIMENSION)

    assert(out == "Cannot run tests: Test t1 defines 2 tapes for output, but the program uses 1\n")
    assert(code == ExitCode.Failure)
  }

  test("Expected output while the run errors fails the run") {
    // `0` is not readable, so the program errors out; the test expects `#`.
    val (out, code) = runCases(ERROR_WHILE_OUTPUT_EXPECTED)

    assert(out.contains("Failure: Encountered error"))
    assert(out.contains("while expected to finish test"))
    assert(code == ExitCode.Failure)
  }

  test("Expected output longer than the used tape is not a false pass") {
    // The program leaves `#` at position 0; expecting `#x` used to pass because
    // only the tape's used range was compared.
    val caseWithTrailingSymbol = TestCase("t1", List(List(DEFAULT_SYMBOL)),
      Some(List(List(DEFAULT_SYMBOL, Symbol("x")))))
    val (out, code) = runCases(caseWithTrailingSymbol)

    assert(out.contains("Failure: Actual output differs from expected"), out)
    assert(out.contains("expected `#|x`, got `#|#`"), out)
    assert(code == ExitCode.Failure)
  }

  test("Expected output shorter than the used tape is not a false pass") {
    // The program writes `1` at position 0 but the test expects only `#`.
    val writesExtra = RunDescription(
      TuringMachineDescription(
        Program(BINARY_ALPHABET,
          Rule(START, STOP, List(DEFAULT_SYMBOL), List(l1), List(NoMove))),
        List(RightSidedTape(DEFAULT_SYMBOL))),
      START, STOP)
    val (t, c) = output(trace = false, verbose = false)
    val code = TestRunner.runTests(c, List(TestCase("t1", List(List(DEFAULT_SYMBOL)),
      Some(List(List(DEFAULT_SYMBOL))))), writesExtra, DEFAULT_MAX_ITER)

    assert(t.string().contains("Failure: Actual output differs from expected"), t.string())
    assert(code == ExitCode.Failure)
  }

  test("Failure stops the run before later tests") {
    val (out, code) = runCases(ONE_TAPE_PASS, ONE_TAPE_MISMATCH, ONE_TAPE_PASS)

    assert(out.contains("1 / 3: t1 ... success"))
    assert(out.contains("2 / 3: t1 ... failed!"))
    assert(!out.contains("3 / 3"))
    assert(code == ExitCode.Failure)
  }
}
