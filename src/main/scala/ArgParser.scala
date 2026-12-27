package nsu.turing

import scopt.{OParser, Read}

case class Config(
  verbose: Boolean = false,
  trace: Boolean = false,
  inputTapeSeparator: String = Config.DEFAULT_TAPE_SEPARATOR,
  inputCellSeparator: Option[String] = None,
  input: Option[String] = None,
  programPath: Option[String] = None,
  testPath: Option[String] = None,
  maxTransitions: Int = Config.DEFAULT_MAX_TRANSITIONS,
  startState: State = State(Config.DEFAULT_START_STATE),
  terminationState: State = State(Config.DEFAULT_TERMINATION_STATE)
)

object Config {
  val DEFAULT_MAX_TRANSITIONS: Int = 10 * 1000
  val DEFAULT_TAPE_SEPARATOR: String = "|"
  val DEFAULT_START_STATE: String = "START"
  val DEFAULT_TERMINATION_STATE: String = "STOP"

  val PROGRAM_NAME: String = "turing-machine-emulator"

  val HELP_OPTION: String = "--help"
  val VERBOSE_OPTION: String = "--verbose"
  val TRACE_OPTION: String = "--trace"
  val INPUT_OPTION: String = "--input"
  val INPUT_TAPE_SEPARATOR_OPTION: String = "--input-tape-separator"
  val INPUT_CELL_SEPARATOR_OPTION: String = "--input-cell-separator"
  val PROGRAM_OPTION: String = "--program"
  val TEST_OPTION: String = "--test"
  val MAX_TRANSITIONS_OPTION: String = "--max-transitions"
  val START_STATE_OPTION: String = "--start-state"
  val TERMINATION_STATE_OPTION: String = "--termination-state"
}

object ArgParser {

  /** Returns `None` when scopt rejects the command line; scopt has already
    * printed the error and usage to stderr by then. */
  def parseCmd(cmd: Array[String]): Option[Config] =
    OParser.parse(parser, cmd, Config())

  def help(): String = OParser.usage(parser)

  /** Decodes an `--input`/test value into per-tape symbol lists. */
  def parseInput(raw: String, tapeSeparator: String, cellSeparator: Option[String]): List[List[Symbol]] =
    Text.splitLiterally(raw, tapeSeparator).map { tape =>
      (cellSeparator match {
        case Some(separator) => Text.splitLiterally(tape, separator)
        case None => tape.toCharArray.map(_.toString).toList
      }).map(Symbol.apply)
    }

  private given Read[State] = Read.reads(State.apply)

  private val builder = OParser.builder[Config]
  import builder._

  private def bareName(name: String): String = name.stripPrefix("--")

  private def flag(name: String, help: String, set: Config => Config): OParser[?, Config] =
    opt[Unit](bareName(name))
      .action((_, c) => set(c))
      .text(help)

  private def argument[A: Read](name: String, help: String, set: (A, Config) => Config): OParser[?, Config] =
    opt[A](bareName(name))
      .action((v, c) => set(v, c))
      .text(help)

  private lazy val parser: OParser[?, Config] = OParser.sequence(
    programName(Config.PROGRAM_NAME),
    head(Config.PROGRAM_NAME),
    builder.help(bareName(Config.HELP_OPTION)).abbr("h").text("Prints this help."),
    flag(Config.VERBOSE_OPTION, "Enables internal emulator logging. Intended for debug only.", _.copy(verbose = true)),
    flag(Config.TRACE_OPTION, "Logs every transition executed by a program. Intended for debug only.", _.copy(trace = true)),
    argument[String](Config.INPUT_TAPE_SEPARATOR_OPTION,
      "Input is split by given separator and resulting strings are " +
        s"considered to be the content of tapes. By default is equal to '${Config.DEFAULT_TAPE_SEPARATOR}'.",
      (v, c) => c.copy(inputTapeSeparator = v)),
    argument[String](Config.INPUT_CELL_SEPARATOR_OPTION,
      "Tape content is split by given separator and resulting strings are " +
        s"considered to be the symbols of tapes. By default separator is empty." +
        s"\nExample #1:\n" +
        s"""    ${Config.INPUT_OPTION} "ff,ss,tt" ${Config.INPUT_CELL_SEPARATOR_OPTION} ","\n""" +
        "corresponds to\n" +
        "| ff | ss | tt | # | # |...\n" +
        s"\nExample #2:\n" +
        s"""    ${Config.INPUT_OPTION} "ff::ss::tt" ${Config.INPUT_CELL_SEPARATOR_OPTION} "::"\n""" +
        "corresponds to\n" +
        "| ff | ss | tt | # | # |...\n" +
        "The separator can be any literal string, including a multi-character one.",
      (v, c) => c.copy(inputCellSeparator = Some(v))),
    argument[String](Config.INPUT_OPTION,
      "Input to the program as a string. " +
        "By default, each character assumed to be a separate symbol " +
        s"(1-char alphabets are the most common case), special symbol '${Config.DEFAULT_TAPE_SEPARATOR}' " +
        "treated as a tape separator.\n" +
        s"For example, `#01##01#` corresponds to the following 1-tape configuration:\n" +
        "| # | 0 | 1 | # | # | 0 | 1 | # | # | # | ...\n\n" +
        s"and '#01#|#01#' corresponds to the following 2-tape configuration:\n" +
        s"| # | 0 | 1 | # | # ...\n" +
        s"| # | 0 | 1 | # | # ...\n\n" +
        s"Read help for ${Config.INPUT_TAPE_SEPARATOR_OPTION} and ${Config.INPUT_CELL_SEPARATOR_OPTION} " +
        "if you are interested in alphabets with multi-char symbols.",
      (v, c) => c.copy(input = Some(v))),
    argument[String](Config.PROGRAM_OPTION,
      "Relative or absolute path to the file with Turing machine program.",
      (v, c) => c.copy(programPath = Some(v))),
    argument[String](Config.TEST_OPTION,
      "Relative or absolute path to the test file.",
      (v, c) => c.copy(testPath = Some(v))),
    opt[Int](bareName(Config.MAX_TRANSITIONS_OPTION))
      .validate(v => if (v > 0) success else failure("expected a positive integer"))
      .action((v, c) => c.copy(maxTransitions = v))
      .text(
        "Positive integer value defining max number of transitions for emulation. " +
          s"Default value is ${Config.DEFAULT_MAX_TRANSITIONS}."),
    argument[State](Config.START_STATE_OPTION,
      s"Start state of emulation. Default value is ${Config.DEFAULT_START_STATE}.",
      (v, c) => c.copy(startState = v)),
    argument[State](Config.TERMINATION_STATE_OPTION,
      s"Termination state of emulation. Default value is ${Config.DEFAULT_TERMINATION_STATE}.",
      (v, c) => c.copy(terminationState = v))
  )
}
