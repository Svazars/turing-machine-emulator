package nsu.turing

import TestsCommon.{description, DEFAULT_SYMBOL, INVERT_PROGRAM, START, STOP}

import org.scalatest.funsuite.AnyFunSuite

class ParserSuite extends AnyFunSuite {

  private val TAPE_SEPARATOR = "|"
  private val COMMA = Some(",")
  private def parseTests(lines: String*): List[TestCase] =
    FileParser.parseTestCases(TAPE_SEPARATOR, None, lines*)

  private val MULTI_TAPE_CASE = description("t1 : #01|# -> #10|#",
    TestCase("t1",
      List(List(Symbol("#"), Symbol("0"), Symbol("1")), List(Symbol("#"))),
      Some(List(List(Symbol("#"), Symbol("1"), Symbol("0")), List(Symbol("#"))))))

  private val ERROR_CASE = description("t2 : 0 -> ERROR",
    TestCase("t2", List(List(Symbol("0"))), None))

  private val CELL_SEPARATED_CASE = description("t1 : ff,ss -> ff",
    TestCase("t1",
      List(List(Symbol("ff"), Symbol("ss"))),
      Some(List(List(Symbol("ff"))))))

  private val IDENTITY_CASE = description("t1 : # -> #",
    TestCase("t1", List(List(DEFAULT_SYMBOL)), Some(List(List(DEFAULT_SYMBOL)))))

  private val TRAILING_COMMENT_CASE = description("t2 : #0# -> #1#",
    TestCase("t2",
      List(List(DEFAULT_SYMBOL, Symbol("0"), DEFAULT_SYMBOL)),
      Some(List(List(DEFAULT_SYMBOL, Symbol("1"), DEFAULT_SYMBOL)))))

  test("Invert from samples") {
    val SOURCE =
      """
        |alphabet = [ #, 0, 1]
        |tapes = [ right ]
        |
        |START:
        |    # -> #R INVERT
        |    0 -> #H ERROR
        |    1 -> #H ERROR
        |
        |INVERT:
        |    # -> #H STOP
        |    0 -> 1R INVERT
        |    1 -> 0R INVERT
        |
        |""".stripMargin

    val desc = FileParser.parseProgram(SOURCE.split("\n").iterator)
    assert(desc.program == INVERT_PROGRAM)
    assert(desc.tapes == List(RightSidedTape(DEFAULT_SYMBOL)))
  }

  test("Empty source") {
    assertThrows[IllegalArgumentException] {
      FileParser.parseProgram(Iterator.empty)
    }
  }

  test("Blank source") {
    assertThrows[IllegalArgumentException] { FileParser.parseProgram(List("", "        ", "").iterator) }
    assertThrows[IllegalArgumentException] { FileParser.parseProgram(List("", "// commented        ", "            // dsdf  //").iterator) }
  }

  test("No tapes") {
    assertThrows[IllegalArgumentException] { FileParser.parseProgram(List("alphabet = [x, y, z]").iterator) }
  }

  test("No program") {
    assertThrows[IllegalArgumentException] { FileParser.parseProgram(List("alphabet = [x, y, z]", "tapes = [left]").iterator) }
  }

  test("Alphabet & tapes switch") {
    assertThrows[IllegalArgumentException] { FileParser.parseProgram(List("tapes = [left]", "alphabet = [x, y, z]").iterator) }
  }

  test("Forbid duplicate alphabet symbols") {
    assertThrows[IllegalArgumentException] {
      FileParser.parseProgram(List("alphabet = [ #, 0, #]", "tapes = [ right ]", "START:", "# -> #R START").iterator)
    }
  }

  test("Unique program rules") {
    assertThrows[IllegalArgumentException] {
      FileParser.parseProgram(List("alphabet = [ #, 0, 1]", "tapes = [ right ]", "START:", "# -> #R START", "# -> #R START").iterator)
    }
  }

  test("Invalid alphabet definitions") {
    assertThrows[IllegalArgumentException] { FileParser.parseProgram(List("alphabet = [ #, 0, 1").iterator) }
    assertThrows[IllegalArgumentException] { FileParser.parseProgram(List("alphabet =  #, 0, 1").iterator) }
    assertThrows[IllegalArgumentException] { FileParser.parseProgram(List("alphabet =  #, 0, 1]").iterator) }
    assertThrows[IllegalArgumentException] { FileParser.parseProgram(List("alphabet = ] #, 0, 1 [").iterator) }
  }

  test("Help Example #2 uses symbols that are actually allowed") {
    val desc = FileParser.parseProgram(List(
      "alphabet = [ #, ff, ss, tt]",
      "tapes = [ right ]",
      "START:",
      "ff -> ssR S1",
      "S1:",
      "ss -> ttR S2",
      "S2:",
      "tt -> #H STOP").iterator)
    assert(desc.program.alphabet.symbols.map(_.value).contains("ff"))
  }

  test("Invalid tape type") {
    assertThrows[IllegalArgumentException] { FileParser.parseProgram(List("alphabet = [ #, 0, 1]", "tapes = [ infty ]", "START:", "# -> #R START", "# -> #R START").iterator) }
  }

  test("Dual tape is parsed") {
    val desc = FileParser.parseProgram(List("alphabet = [ #, 0, 1]", "tapes = [ dual ]", "START:", "# -> #R STOP").iterator)
    assert(desc.tapes == List(InfiniteTape(DEFAULT_SYMBOL)))
  }

  test("Empty alphabet is rejected") {
    assertThrows[IllegalArgumentException] { FileParser.parseProgram(List("alphabet = []", "tapes = [ right ]", "START:", "# -> #R STOP").iterator) }
  }

  test("Rule without a target state is rejected") {
    assertThrows[IllegalArgumentException] {
      FileParser.parseProgram(List("alphabet = [ #, 0, 1]", "tapes = [ right ]", "START:", "# -> #R").iterator)
    }
  }

  test("Corrupted rule") {
    assertThrows[IllegalArgumentException] { FileParser.parseProgram(List("alphabet = [ #, 0, 1]", "tapes = [ left ]", "START:", "# -> #R START", "# -> # END").iterator) }
    assertThrows[IllegalArgumentException] { FileParser.parseProgram(List("alphabet = [ #, 0, 1]", "tapes = [ left ]", "START:", "# -> #R START", "#  #R END").iterator) }
  }

  test("A rule with mismatched arity names the counts") {
    val e = intercept[IllegalArgumentException] {
      Rule(START, STOP, List(Symbol("#")), List(Symbol("#"), Symbol("0")), List(NoMove))
    }
    assert(e.getMessage.contains("reads 1 symbols but writes 2"))
  }

  test("Test cases are decoded with the given separators") {
    val cases = parseTests(
      "t1 : #01|# -> #10|#",
      "t2 : 0 -> ERROR")

    assert(cases == List(MULTI_TAPE_CASE, ERROR_CASE))
  }

  test("Test cases honour a cell separator") {
    val cases = FileParser.parseTestCases(TAPE_SEPARATOR, COMMA, "t1 : ff,ss -> ff")

    assert(cases == List(CELL_SEPARATED_CASE))
  }

  test("Separators are literal, not regular expressions") {
    // `.` and `+` are regex metacharacters; both must be split literally.
    val cases = FileParser.parseTestCases(".", Some("+"), "t1 : a+b -> a+b")

    assert(cases == List(TestCase("t1", List(List(Symbol("a"), Symbol("b"))), Some(List(List(Symbol("a"), Symbol("b")))))))
  }

  test("Literal splitting keeps empty parts and multi-character separators") {
    assert(Text.splitLiterally("a.b", ".") == List("a", "b"))
    assert(Text.splitLiterally("a..b", "..") == List("a", "b"))
    assert(Text.splitLiterally("a||b", "|") == List("a", "", "b"))
    assert(Text.splitLiterally("ab|", "|") == List("ab", ""))
    assert(Text.splitLiterally("abc", "") == List("a", "b", "c"))
  }

  test("Malformed test line is rejected") {
    assertThrows[IllegalArgumentException] { parseTests("t1 # -> #") }
    assertThrows[IllegalArgumentException] { parseTests("t1 : #") }
  }

  test("Comments and blank lines are ignored") {
    val cases = parseTests(
      "// leading comment",
      "t1 : # -> # // trailing comment",
      "",
      "   // another",
      "t2 : #0# -> #1#")

    assert(cases == List(IDENTITY_CASE, TRAILING_COMMENT_CASE))
  }

  test("File with only comments and blanks yields no test cases") {
    val cases = parseTests("// a comment", "", "   // another")
    assert(cases.isEmpty)
  }
}
