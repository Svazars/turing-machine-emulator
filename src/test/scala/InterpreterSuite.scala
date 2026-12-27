package nsu.turing

import TestsCommon._

import org.scalatest.funsuite.AnyFunSuite

class InterpreterSuite_Stepping extends AnyFunSuite {

  private val interpreter = new TestInterpreterOutput(trace = false, verbose = false)

  test("Input is placed left-to-right on right and dual tapes") {
    val data = List(List(l0, l1, DEFAULT_SYMBOL))
    val right = Interpreter.tapesWithData(List(RightSidedTape(DEFAULT_SYMBOL)), data).next()

    assert(PrettyPrint.tapeSegment(right, 0, 3) == "0|1|#|#")
    assert(right.leftmostUsed() == Position.ZERO)
    assert(right.rightmostUsed() == Position(2))
  }

  test("Input is placed in mirror order on left tapes") {
    val data = List(List(l0, l1, DEFAULT_SYMBOL))
    val left = Interpreter.tapesWithData(List(LeftSidedTape(DEFAULT_SYMBOL)), data).next()

    assert(PrettyPrint.tapeSegment(left, -2, 0) == "#|1|0")
    assert(left.read(Position.ZERO) == l0)
    assert(left.read(Position(-1)) == l1)
    assert(left.read(Position(-2)) == DEFAULT_SYMBOL)
    assert(left.rightmostUsed() == Position.ZERO)
    assert(left.leftmostUsed() == Position(-2))
  }

  test("A left tape accepts multi-cell input") {
    val tapes = Interpreter.tapesWithData(List(LeftSidedTape(DEFAULT_SYMBOL)), List(List(l1, l0, l1))).toList
    val ctx = Interpreter.initialContext(INVERT_PROGRAM, START, STOP, tapes.iterator)

    assert(PrettyPrint.tapeSegment(ctx.tapes.head, -3, 0) == "#|1|0|1")
  }

  test("Left-tape cell layout is a mirror of the index") {
    val left = LeftSidedTape(DEFAULT_SYMBOL)
    assert(left.positionOf(0) == Position.ZERO)
    assert(left.positionOf(3) == Position(-3))
    assert(left.indexOf(Position(-2)).contains(2))
    assert(left.indexOf(Position.ZERO).contains(0))
    assert(left.indexOf(Position(1)).isEmpty)

    val right = RightSidedTape(DEFAULT_SYMBOL)
    assert(right.positionOf(3) == Position(3))
    assert(right.indexOf(Position(-1)).isEmpty)
  }

  test("Always left on right-infinite tape") {
    val e1 = Interpreter.initialContext(ALWAYS_LEFT_PROGRAM, START, STOP, RightSidedTape(DEFAULT_SYMBOL))
    (interpreter.step(e1): @unchecked) match {
      case Stepping.OutOfTape(_, e2) =>
        assert(e2 == e1)
    }
  }

  test("Invert on empty tape") {
    val e1 = Interpreter.initialContext(INVERT_PROGRAM, START, STOP, RightSidedTape(DEFAULT_SYMBOL))

    (interpreter.step(e1): @unchecked) match {
      case Stepping.Success(_, e2) =>
        assert(e2.prevContext.get == e1)
        (interpreter.step(e2): @unchecked) match {
          case Stepping.Terminated(_, e3) =>
            assert(e3.prevContext.get == e2)
        }
    }
  }

  test("Invert on 101") {
    val initialTape = RightSidedTape(DEFAULT_SYMBOL)
      .withModifiedMemory(Position(1), l1)
      .withModifiedMemory(Position(2), l0)
      .withModifiedMemory(Position(3), l1)

    val e1 = Interpreter.initialContext(INVERT_PROGRAM, START, STOP, initialTape)

    assert(PrettyPrint.tapeSegment(e1.tapes.head, 0, 4) == "#|1|0|1|#")

    (interpreter.step(e1): @unchecked) match {
      case Stepping.Success(_, e2) =>
        assert(PrettyPrint.tapeSegment(e2.tapes.head, 0, 4) == "#|1|0|1|#")
        (interpreter.step(e2): @unchecked) match {
          case Stepping.Success(_, e3) =>
            assert(PrettyPrint.tapeSegment(e3.tapes.head, 0, 4) == "#|0|0|1|#")
            (interpreter.step(e3): @unchecked) match {
              case Stepping.Success(_, e4) =>
                assert(PrettyPrint.tapeSegment(e4.tapes.head, 0, 4) == "#|0|1|1|#")
                (interpreter.step(e4): @unchecked) match {
                  case Stepping.Success(_, e5) =>
                    assert(PrettyPrint.tapeSegment(e5.tapes.head, 0, 4) == "#|0|1|0|#")
                    (interpreter.step(e5): @unchecked) match {
                      case Stepping.Terminated(_, e6) =>
                        assert(PrettyPrint.tapeSegment(e6.tapes.head, 0, 4) == "#|0|1|0|#")
                    }
                }
            }
        }
    }
  }

  test("Not found rule with empty program") {
    val EMPTY_PROGRAM = Program(BINARY_ALPHABET)
    val e1 = Interpreter.initialContext(EMPTY_PROGRAM, START, STOP)
    (interpreter.step(e1): @unchecked) match {
      case Stepping.RuleNotFound(e2) =>
        assert(e1 == e2)
    }
  }

  test("Not found rule on first step") {
    val PARTIAL_PROGRAM = Program(BINARY_ALPHABET,
      Rule(START, STOP, List(l0), List(l0), List(NoMove))
    )

    val e1 = Interpreter.initialContext(PARTIAL_PROGRAM, START, STOP, InfiniteTape(DEFAULT_SYMBOL))
    (interpreter.step(e1): @unchecked) match {
      case Stepping.RuleNotFound(e2) =>
        assert(e1 == e2)
    }
  }

  test("Not found rule on second step") {
    val PARTIAL_PROGRAM = Program(BINARY_ALPHABET,
      Rule(START, START, List(DEFAULT_SYMBOL), List(l0), List(NoMove))
    )
    val e1 = Interpreter.initialContext(PARTIAL_PROGRAM, START, STOP, InfiniteTape(DEFAULT_SYMBOL))
    assert(PrettyPrint.tapeSegment(e1.tapes.head, 0, 2) == "#|#|#")
    (interpreter.step(e1): @unchecked) match {
      case Stepping.Success(_, e2) =>
        assert(PrettyPrint.tapeSegment(e2.tapes.head, 0, 2) == "0|#|#")
        (interpreter.step(e2): @unchecked) match {
          case Stepping.RuleNotFound(e3) =>
            assert(e2 == e3)
        }
    }
  }
}

class InterreterSuite_Execution extends AnyFunSuite {

  private val interpreter = new TestInterpreterOutput(trace = false, verbose = false)

  test("Busy beaver 3") {
    val A = State("A")
    val B = State("B")
    val C = State("C")

    val BB = Program(BINARY_ALPHABET,
      Rule(A, B, List(l0), List(l1), List(MoveRight)),
      Rule(A, C, List(l1), List(l1), List(MoveLeft)),
      Rule(B, A, List(l0), List(l1), List(MoveLeft)),
      Rule(B, B, List(l1), List(l1), List(MoveRight)),
      Rule(C, B, List(l0), List(l1), List(MoveLeft)),
      Rule(C, STOP, List(l1), List(l1), List(MoveRight)),
    )

    val r = interpreter.execute(
      Interpreter.initialContext(BB, A, STOP, InfiniteTape(l0)),
      20
    ).asInstanceOf[Success]

    val t = interpreter.fullTraceOf(r)
    assert(t.length == 14)
    assert(PrettyPrint.tapeSegment(r.lastStep.context.tapes.head, Position(-5), Position(5)) == "0|0|1|1|1|1|1|1|0|0|0")
  }

  test("Program and tapes have different dimensions") {
    assertThrows[IllegalArgumentException] {
      val p = Program(BINARY_ALPHABET, Rule(START, START, List(DEFAULT_SYMBOL, DEFAULT_SYMBOL), List(DEFAULT_SYMBOL, DEFAULT_SYMBOL), List(NoMove, NoMove)))
      val rtape = RightSidedTape(DEFAULT_SYMBOL, Map.empty)
      interpreter.execute(
        Interpreter.initialContext(p, START, STOP, rtape), 10
      )
    }
  }

  test("Head positions must match the program dimension") {
    val twoTapeProgram = Program(BINARY_ALPHABET,
      Rule(START, START, List(DEFAULT_SYMBOL, DEFAULT_SYMBOL), List(DEFAULT_SYMBOL, DEFAULT_SYMBOL), List(NoMove, NoMove)))

    assertThrows[IllegalArgumentException] {
      ExecutionContext(
        twoTapeProgram,
        Head(START, List(Position.ZERO)),
        STOP,
        List(RightSidedTape(DEFAULT_SYMBOL), RightSidedTape(DEFAULT_SYMBOL)),
        None)
    }
  }

  test("Out of iterations: 0") { assertThrows[IllegalArgumentException] { testOoIN(0) } }
  test("Out of iterations: 1") { testOoIN(1) }
  test("Out of iterations: 3  ") { testOoIN(3) }
  test("Out of iterations: 10 ") { testOoIN(10) }
  test("Out of iterations: 100") { testOoIN(100) }

  test("Exactly max-transitions steps are allowed") {
    val mid = State("MID")
    val twoStepProgram = Program(BINARY_ALPHABET,
      Rule(START, mid, List(DEFAULT_SYMBOL), List(DEFAULT_SYMBOL), List(MoveRight)),
      Rule(mid, STOP, List(DEFAULT_SYMBOL), List(DEFAULT_SYMBOL), List(NoMove)),
    )
    val ctx = Interpreter.initialContext(twoStepProgram, START, STOP, InfiniteTape(DEFAULT_SYMBOL))

    assert(interpreter.execute(ctx, 2).isInstanceOf[Success])
    assert(interpreter.execute(ctx, 1).isInstanceOf[OutOfIterations])
  }

  private def testOoIN(N: Int): Unit = {
    val SPIN_PROGRAM = Program(BINARY_ALPHABET,
      Rule(START, START, List(DEFAULT_SYMBOL), List(DEFAULT_SYMBOL), List(MoveRight))
    )

    val e1 = Interpreter.initialContext(SPIN_PROGRAM, START, STOP, InfiniteTape(DEFAULT_SYMBOL))
    (interpreter.execute(e1, N): @unchecked) match {
      case ooi: OutOfIterations =>
        val trace = interpreter.fullTraceOf(ooi)
        assert(trace.length == N + 1)
        for ((e, i) <- trace.zipWithIndex) {
          assert(e.head.currentState == START)
          assert(e.head.positions.head == Position(i))
          assert(PrettyPrint.tapeSegment(e.tapes.head, 0, N) == PrettyPrint.tapeSegment(InfiniteTape(DEFAULT_SYMBOL), 0, N))
        }
    }
  }
}

