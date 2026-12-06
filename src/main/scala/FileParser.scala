package nsu.turing

import scala.annotation.tailrec

case class TuringMachineDescription(program: Program, tapes: List[Tape])

case class TestCase(name: String, input: List[List[Symbol]], expected: Option[List[List[Symbol]]]) {
  def validateDimensions(programTapes: Int): Option[String] =
    Option
      .when(input.length != programTapes)(
        s"Test $name defines ${input.length} tapes for input, but the program uses $programTapes")
      .orElse(expected.collect {
        case data if data.length != programTapes =>
          s"Test $name defines ${data.length} tapes for output, but the program uses $programTapes"
      })
}

object FileParser {

  private val COMMENT_MARKER = "//"
  private val ERROR_MARKER = "ERROR"
  private val ALPHABET_KEY = "alphabet"
  private val TAPES_KEY = "tapes"

  /** Parses test lines (e.g. `t1 : #0# -> #1#`, `t2 : 0 -> ERROR`) and decodes
    * them with the given separators. */
  def parseTestCases(tapeSeparator: String, cellSeparator: Option[String], content: Iterator[String]): List[TestCase] = {
    def decode(raw: String): List[List[Symbol]] =
      ArgParser.parseInput(raw, tapeSeparator, cellSeparator)

    content.flatMap(cleanLine).map { line =>
      val (name, input, expected) = parseTestLine(line)
      TestCase(
        name,
        decode(input),
        Option.when(expected != ERROR_MARKER)(decode(expected)))
    }.toList
  }

  def parseTestCases(tapeSeparator: String, cellSeparator: Option[String], content: String*): List[TestCase] =
    parseTestCases(tapeSeparator, cellSeparator, content.iterator)

  private def parseTestLine(line: String): (String, String, String) = line.split(":", 2).map(_.trim) match {
    case Array(name, rest) =>
      rest.split("->", 2).map(_.trim) match {
        case Array(input, output) => (name, input, output)
        case _ => throw new IllegalArgumentException(s"$line is not a valid test")
      }
    case _ => throw new IllegalArgumentException(s"$line is not a valid test")
  }

  def parseProgram(content: Iterator[String]): TuringMachineDescription = {
    val lines = content.flatMap(cleanLine).toList

    val (alphabetLine, rest) = nextLine(lines, "First non-blank line should define alphabet")
    val alphabet = Atoms.parseAlphabet(alphabetLine)

    val (tapesLine, programLines) = nextLine(rest, "Second non-blank line should define tapes")
    val tapes = Atoms.parseTapes(tapesLine, alphabet.defaultSymbol)

    require(programLines.nonEmpty, "File does not contain any program rule")
    val rules = blockLines(programLines).flatMap { case (header, body) =>
      val from = State(header.stripSuffix(":"))
      body.map(Atoms.parseRule(from, _))
    }

    TuringMachineDescription(Program(alphabet, requireUnique(rules)), tapes)
  }

  private def nextLine(lines: List[String], message: String): (String, List[String]) = lines match {
    case head :: tail => (head, tail)
    case Nil => throw new IllegalArgumentException(message)
  }

  @tailrec
  private def blockLines(lines: List[String], acc: List[(String, List[String])] = Nil): List[(String, List[String])] =
    lines match {
      case Nil => acc.reverse
      case header :: tail =>
        require(Atoms.isBlockStart(header), s"$header is not a valid block start")
        val (body, rest) = tail.span(!Atoms.isBlockStart(_))
        blockLines(rest, (header, body) :: acc)
    }

  private def requireUnique[T](elements: List[T]): Set[T] =
    elements.groupBy(identity).collectFirst {
      case (value, occurrences) if occurrences.sizeIs > 1 => value
    } match {
      case Some(duplicate) => throw new IllegalArgumentException(s"Duplicated $duplicate")
      case None => elements.toSet
    }

  private def trimToOption(value: String): Option[String] =
    Option(value.trim).filter(_.nonEmpty)

  /** Splits at the last character matching `separator`, like Python's
    * `rsplit` with `maxsplit=1`. Returns `None` when none matches. */
  private def rsplit(value: String)(separator: Char => Boolean): Option[(String, String)] = {
    val at = value.lastIndexWhere(separator)
    Option.when(at >= 0)((value.substring(0, at), value.substring(at + 1)))
  }

  private def cleanLine(line: String): Option[String] =
    trimToOption(line.split(COMMENT_MARKER, 2).head)

  private object Atoms {

    def parseAlphabet(line: String): Alphabet = {
      val symbols = parseArray(valueOf(line, ALPHABET_KEY)).map(Symbol.apply)
      require(symbols.nonEmpty, "Alphabet must not be empty")
      Alphabet(requireUnique(symbols), symbols.head)
    }

    def parseTapes(line: String, defaultSymbol: Symbol): List[Tape] =
      parseArray(valueOf(line, TAPES_KEY)).map(parseTape(defaultSymbol))

    /** Parses one transition line such as `#, # -> #L, #R PRINT_1`:
      *
      *     #, #  ->  #L, #R  PRINT_1
      *     ~~~~       ~~~~~  ~~~~~~~
      *     read       writes  target state
      *
      * Read symbols are `,`-separated. Each write is a symbol immediately
      * followed by a one-character direction (`L`/`R`/`H`); writes are
      * `,`-separated and may contain spaces (`#L, #R`). The final
      * whitespace-separated token is the target state.
      */
    def parseRule(from: State, line: String): Rule = line.split("->", 2).map(_.trim) match {
      case Array(readPart, writeAndState) =>
        val read = readPart.split(',').flatMap(trimToOption).map(Symbol.apply).toList

        val (writeSection, state) = rsplit(writeAndState)(_.isWhitespace)
          .getOrElse(throw new IllegalArgumentException(s"$line is not a valid rule"))

        val toState = State(state)
        val writes = writeSection.split(',').flatMap(trimToOption)

        // Each write is a symbol followed by a one-character direction: `#L` -> `#`, `L`.
        val writeSymbols = writes.map(part => Symbol(part.dropRight(1))).toList
        val directions = writes.map(part => parseDirection(part.takeRight(1))).toList

        Rule(from, toState, read, writeSymbols, directions)

      case _ => throw new IllegalArgumentException(s"$line is not a valid rule")
    }

    def isBlockStart(line: String): Boolean = line.endsWith(":")

    private def valueOf(line: String, key: String): String = line.split("=", 2) match {
      case Array(lhs, rhs) if lhs.trim == key => rhs
      case _ => throw new IllegalArgumentException(s"$line is not a valid assignment to $key")
    }

    private def parseArray(raw: String): List[String] = {
      val open = raw.indexOf('[')
      val close = raw.indexOf(']')
      if (open < 0) throw new IllegalArgumentException(s"$raw is not a valid array: '[' missing")
      if (close < 0) throw new IllegalArgumentException(s"$raw is not a valid array: ']' missing")
      if (close < open) throw new IllegalArgumentException(s"$raw is not a valid array")
      raw.substring(open + 1, close).split(',').flatMap(trimToOption).toList
    }

    private def parseTape(default: Symbol)(str: String): Tape = str match {
      case "left" => LeftSidedTape(default)
      case "right" => RightSidedTape(default)
      case "dual" => InfiniteTape(default)
      case _ => throw new IllegalArgumentException(s"$str is not a valid tape type")
    }

    private def parseDirection(c: String): Direction = c match {
      case "R" => MoveRight
      case "L" => MoveLeft
      case "H" => NoMove
      case _ => throw new IllegalArgumentException(s"Unexpected direction <$c>")
    }
  }
}
