package nsu.turing

import ArgParser.parseInput

import scala.io.Source
import scala.util.Using

object TestRunner {

  private val ERROR_MARKER = "ERROR"

  private sealed trait TestResult
  private case class Passed(iterations: Int) extends TestResult
  private case class Failed(message: String, trace: List[ExecutionContext]) extends TestResult

  private case class TestCase(name: String, input: Array[List[Symbol]], expected: Option[Array[List[Symbol]]]) {
    def validateDimensions(programTapes: Int): Option[String] =
      Option
        .when(input.length != programTapes)(
          s"Test $name defines ${input.length} tapes for input, but the program uses $programTapes")
        .orElse(expected.collect {
          case data if data.length != programTapes =>
            s"Test $name defines ${data.length} tapes for output, but the program uses $programTapes"
        })
  }

  def runTests(interpreter: Interpreter, testFile: String, desc: RunDescription, maxIter: Int): ExitCode = {
    val tests = Using.resource(Source.fromFile(testFile)) { source =>
      FileParser.parseTestFile(source.getLines()).map { test =>
        TestCase(
          test.name,
          parseInput(test.input, desc.tapeSeparator, desc.cellSeparator),
          Option.when(test.expected != ERROR_MARKER)(parseInput(test.expected, desc.tapeSeparator, desc.cellSeparator))
        )
      }
    }
    val total = tests.size
    val programTapes = desc.td.tapes.length

    if (tests.isEmpty) {
      interpreter.logLine(s"Cannot run tests: $testFile does not contain any tests")
      return ExitCode.Failure
    }

    tests.iterator.flatMap(_.validateDimensions(programTapes)).nextOption() match {
      case Some(reason) =>
        interpreter.logLine(s"Cannot run tests: $reason")
        return ExitCode.Failure

      case None =>
    }

    interpreter.logLine(s"Running $total tests:")
    val allPassed = tests.zipWithIndex.forall { case (test, idx) =>
      interpreter.logRaw(s"  ${idx + 1} / $total: ${test.name} ...")
      runTest(interpreter, desc, maxIter, test.input, test.expected) match {
        case Passed(iterations) =>
          interpreter.logLine(s"success in $iterations iterations.")
          true

        case failure: Failed =>
          interpreter.logLine("failed!")
          interpreter.logLine("Failure: " + failure.message)
          interpreter.logLine("Error trace:")
          interpreter.logLine("============")
          failure.trace foreach { tr =>
            interpreter.logLine("")
            tr.tapes.zip(tr.head.positions).foreach { case (tape, pos) =>
              interpreter.logLine(PrettyPrint.computationState(tape, pos))
            }
          }
          interpreter.logLine("============")
          false
      }
    }

    if (allPassed) ExitCode.Success else ExitCode.Failure
  }

  private def runTest(
    interpreter: Interpreter,
    desc: RunDescription,
    maxIter: Int,
    input: Array[List[Symbol]],
    expected: Option[Array[List[Symbol]]]
  ): TestResult = {
    def matches(tape: Tape, expectedData: List[Symbol]): Boolean =
      Position.interval(tape.leftmostUsed(), tape.rightmostUsed()).forall { p =>
        val idx = p.offs
        val expected = Option
            .when(idx.isValidInt)(idx.toInt)
            .flatMap(expectedData.lift)
            .getOrElse(tape.defaultSymbol)
        tape.read(p) == expected
      }

    val emulation = interpreter.execute(
      Interpreter.initialContext(
        desc.td.program,
        desc.startState,
        desc.terminalState,
        Interpreter.tapesWithData(desc.td.tapes, input)
      ),
      maxIter
    )

    val trace = interpreter.fullTraceOf(emulation)
    emulation match {
      case Success(s) =>
        expected match {
          case Some(expectedData) if s.context.tapes.zip(expectedData).forall { case (t, d) => matches(t, d) } =>
            Passed(trace.length)

          case Some(_) =>
            Failed("Actual output differs from expected", trace)

          case None =>
            Failed("Reached termination state while expected ERROR.", trace)
        }

      case OutOfIterations(_) =>
        Failed(s"Performed ${trace.length} transitions and not reached termination or error state. Maybe you should increase ${Config.MAX_TRANSITIONS_OPTION}?", trace)

      case err @ (OutOfTape(_) | RuleNotFound(_)) =>
        expected match {
          case None => Passed(trace.length)
          case Some(_) => Failed(s"Encountered error $err while expected to finish test", trace)
        }
    }
  }
}
