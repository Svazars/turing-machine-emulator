package nsu.turing

object TestRunner {

  private sealed trait TestResult
  private case class Passed(iterations: Int) extends TestResult
  private case class Failed(message: String, trace: List[ExecutionContext]) extends TestResult

  def runTests(
    interpreter: Interpreter,
    tests: List[TestCase],
    desc: RunDescription,
    maxIter: Int
  ): ExitCode = {
    val total = tests.size
    val programTapes = desc.td.tapes.length

    if (tests.isEmpty) {
      interpreter.logLine("Cannot run tests: no tests provided")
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
      interpreter.logRaw(s"  ${idx + 1} / $total: ${test.name} ... ")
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

  private def comparedRange(tape: Tape, expected: List[Symbol]): Iterator[Position] = {
    val mentioned = tape.leftmostUsed() :: tape.rightmostUsed() :: expected.indices.map(tape.positionOf).toList
    Position.interval(mentioned.min, mentioned.max)
  }

  private def expectedAt(expected: List[Symbol], tape: Tape)(p: Position): Symbol =
    tape.indexOf(p).flatMap(expected.lift).getOrElse(tape.defaultSymbol)

  private def render(tapes: List[Tape], expected: List[List[Symbol]]): String =
    tapes.zip(expected).map { case (tape, expectedTape) =>
      comparedRange(tape, expectedTape)
        .toList
        .sortBy(p => tape.indexOf(p).getOrElse(Int.MaxValue))
        .map(p => tape.read(p).value)
        .mkString("|")
    }.mkString(" / ")

  private def renderExpected(expected: List[List[Symbol]]): String =
    expected.map(_.map(_.value).mkString("|")).mkString(" / ")

  private def runTest(
    interpreter: Interpreter,
    desc: RunDescription,
    maxIter: Int,
    input: List[List[Symbol]],
    expected: Option[List[List[Symbol]]]
  ): TestResult = {
    def matches(tape: Tape, expectedTape: List[Symbol]): Boolean =
      comparedRange(tape, expectedTape).forall(p =>
        tape.read(p) == expectedAt(expectedTape, tape)(p))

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
    val iterations = trace.length - 1
    emulation match {
      case Success(s) =>
        expected match {
          case Some(expectedData) if s.context.tapes.zip(expectedData).forall { case (t, d) => matches(t, d) } =>
            Passed(iterations)

          case Some(expectedData) =>
            val actual = render(s.context.tapes, expectedData)
            val wanted = renderExpected(expectedData)
            Failed(s"Actual output differs from expected: expected `$wanted`, got `$actual`", trace)

          case None =>
            Failed("Reached termination state while expected ERROR.", trace)
        }

      case OutOfIterations(_) =>
        Failed(s"Performed $iterations transitions and not reached termination or error state. Maybe you should increase ${Config.MAX_TRANSITIONS_OPTION}?", trace)

      case err @ (OutOfTape(_) | RuleNotFound(_)) =>
        expected match {
          case None => Passed(iterations)
          case Some(_) => Failed(s"Encountered error $err while expected to finish test", trace)
        }
    }
  }
}
