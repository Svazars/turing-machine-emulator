package nsu.turing

import TestsCommon.{DEFAULT_SYMBOL, INVERT_PROGRAM}
import base.RightSidedTape
import parser.Parser

import org.scalatest.funsuite.AnyFunSuite

class ParserSuite extends AnyFunSuite {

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

    val desc = Parser.parse(SOURCE.split("\n").iterator)
    assert(desc.program == INVERT_PROGRAM)
    assert(desc.tapes == List(RightSidedTape(DEFAULT_SYMBOL)))
  }

  test("Empty source") {
    assertThrows[IllegalArgumentException] {
      Parser.parse(Iterator.empty)
    }
  }

  test("Blank source") {
    assertThrows[IllegalArgumentException] { Parser.parse(List("", "        ", "").iterator) }
    assertThrows[IllegalArgumentException] { Parser.parse(List("", "// commented        ", "            // dsdf  //").iterator) }
  }

  test("No tapes") {
    assertThrows[IllegalArgumentException] { Parser.parse(List("alphabet = [x, y, z]").iterator) }
  }

  test("No program") {
    assertThrows[IllegalArgumentException] { Parser.parse(List("alphabet = [x, y, z]", "tapes = [left]").iterator) }
  }

  test("Alphabet & tapes switch") {
    assertThrows[IllegalArgumentException] { Parser.parse(List("tapes = [left]", "alphabet = [x, y, z]").iterator) }
  }

  test("Forbid duplicate alphabet symbols") {
    assertThrows[IllegalArgumentException] {
      Parser.parse(List("alphabet = [ #, 0, #]", "tapes = [ right ]", "START:", "# -> #R START").iterator)
    }
  }

  test("Unique program rules") {
    assertThrows[IllegalArgumentException] {
      Parser.parse(List("alphabet = [ #, 0, 1]", "tapes = [ right ]", "START:", "# -> #R START", "# -> #R START").iterator)
    }
  }

  test("Invalid alphabet definitions") {
    assertThrows[IllegalArgumentException] { Parser.parse(List("alphabet = [ #, 0, 1").iterator) }
    assertThrows[IllegalArgumentException] { Parser.parse(List("alphabet =  #, 0, 1").iterator) }
    assertThrows[IllegalArgumentException] { Parser.parse(List("alphabet =  #, 0, 1]").iterator) }
    assertThrows[IllegalArgumentException] { Parser.parse(List("alphabet = ] #, 0, 1 [").iterator) }
  }

  test("Invalid tape type") {
    assertThrows[IllegalArgumentException] { Parser.parse(List("alphabet = [ #, 0, 1]", "tapes = [ infty ]", "START:", "# -> #R START", "# -> #R START").iterator) }
  }

  test("Corrupted rule") {
    assertThrows[IllegalArgumentException] { Parser.parse(List("alphabet = [ #, 0, 1]", "tapes = [ left ]", "START:", "# -> #R START", "# -> # END").iterator) }
    assertThrows[IllegalArgumentException] { Parser.parse(List("alphabet = [ #, 0, 1]", "tapes = [ left ]", "START:", "# -> #R START", "#  #R END").iterator) }
  }
}
