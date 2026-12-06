package nsu.turing

import scala.io.Source
import scala.util.Using
import scala.util.matching.Regex

case class RunDescription(
  td: TuringMachineDescription,
  startState: State,
  terminalState: State,
  tapeSeparator: String,
  cellSeparator: Option[String]
)

class ConsoleInterpreter(trace: Boolean, verbose: Boolean)
  extends ConsoleOutput(trace, verbose)
  with Interpreter

enum ExitCode(val value: Int) {
  case Success extends ExitCode(0)
  case Failure extends ExitCode(1)
}

object Main {

  def main(args: Array[String]): Unit =
    sys.exit(
      ArgParser.parseCmd(args)
        .map { config =>
          doMain(new ConsoleInterpreter(config.trace, config.verbose), config)
        }
        .getOrElse(ExitCode.Failure)
        .value
    )

  def helpString(): String = ArgParser.help()

  private def load[A](filePath: String)(parse: Iterator[String] => A): A =
    Using.resource(Source.fromFile(filePath))(source => parse(source.getLines()))

  def doMain(interpreter: Interpreter, config: Config): ExitCode = {
    val programFilePath = config.programPath match {
      case Some(path) => path
      case None =>
        interpreter.logLine(s"Program file not provided. Consider adding ${Config.PROGRAM_OPTION} option.")
        return ExitCode.Failure
    }

    interpreter.verboseLog(s"Start state: ${config.startState}")
    interpreter.verboseLog(s"Termination state: ${config.terminationState}")
    interpreter.verboseLog(s"Program path: $programFilePath")

    val description = load(programFilePath)(FileParser.parseProgram)
    interpreter.verboseLog(s"Parsed program from $programFilePath")
    interpreter.verboseLog(s"program: [${description.program}]")
    interpreter.verboseLog(s"tapes: [${description.tapes mkString ","}]")

    val maxIter = config.maxTransitions
    interpreter.verboseLog(s"maxIter: $maxIter")

    val tapeSeparator = Regex.quote(config.inputTapeSeparator)
    interpreter.verboseLog(s"tape-separator: $tapeSeparator")

    val cellSeparator = config.inputCellSeparator
    interpreter.verboseLog(s"cell-separator: $cellSeparator")

    val rdesc = RunDescription(description, config.startState, config.terminationState, tapeSeparator, cellSeparator)

    config.testPath match {
      case Some(testFile) =>
        interpreter.verboseLog(s"Running tests for $programFilePath from $testFile")
        val tests = load(testFile)(FileParser.parseTestCases(tapeSeparator, cellSeparator, _))
        return TestRunner.runTests(interpreter, tests, rdesc, maxIter)
      case _ =>
    }

    interpreter.verboseLog("Parsing input argument.")
    val input = config.input match {
      case Some(value) => value
      case _ =>
        interpreter.logLine(s"Cannot run turing machine: input is not provided. Consider adding ${Config.INPUT_OPTION}")
        return ExitCode.Failure
    }

    interpreter.verboseLog(s"Raw input: `$input`")
    val tapesContent = ArgParser.parseInput(input, tapeSeparator, cellSeparator)
    val alphabet = description.program.alphabet
    tapesContent.flatten.find(s => !alphabet.symbols.contains(s)) match {
      case Some(unexpectedSymbol) =>
        interpreter.logLine(s"Cannot run turing machine with input $input: $unexpectedSymbol is not compatible with alphabet $alphabet")
        return ExitCode.Failure
      case _ =>
    }

    val PRINTABLE_CELL_SEPARATOR = "|"
    interpreter.verboseLog(s"Input:")
    for (tape <- tapesContent) {
      interpreter.verboseLog(s"  ${PRINTABLE_CELL_SEPARATOR + (tape mkString PRINTABLE_CELL_SEPARATOR) + PRINTABLE_CELL_SEPARATOR}")
    }

    val ctx = Interpreter.initialContext(
      description.program,
      config.startState,
      config.terminationState,
      Interpreter.tapesWithData(description.tapes, tapesContent)
    )
    val (message, code) = interpreter.execute(ctx, maxIter) match {
      case Success(_)         => ("Reached terminal state successfully!", ExitCode.Success)
      case OutOfTape(_)       => ("Error: out-of-tape access", ExitCode.Failure)
      case RuleNotFound(_)    => ("Error: rule not found", ExitCode.Failure)
      case OutOfIterations(_) => (s"Error: not finished in $maxIter iterations", ExitCode.Failure)
    }
    interpreter.logLine(message)
    code
  }
}
