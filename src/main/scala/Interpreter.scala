package nsu.turing

import ExecutionContext.isOutOfTape
import Stepping.StepResult

import scala.annotation.tailrec
import scala.collection.mutable

case class ExecutionContext(program: Program, head: Head, terminalState: State, tapes: List[Tape], prevContext: Option[ExecutionContext]) {
  require(head.positions.length == dimension,
    s"Head has ${head.positions.length} positions, but the program has $dimension tapes")
  require(!isOutOfTape(head.positions, tapes),
    s"Head is out of tape: positions = ${head.positions.mkString(", ")}")
  require(tapes.length == dimension,
    s"Program uses $dimension tapes, but ${tapes.length} tapes were provided")
  require(prevContext.forall(_.program == program),
    "Previous context belongs to a different program")
  require(prevContext.forall(_.terminalState == terminalState),
    s"Previous context has terminal state ${prevContext.map(_.terminalState).orNull}, expected $terminalState")

  def dimension: Int = program.dimension
}

object ExecutionContext {
  def isOutOfTape(positions: List[Position], tapes: List[Tape]): Boolean = positions.zip(tapes).exists {case (p, t) => !t.isValidPosition(p) }
}

object Stepping {
  sealed trait StepResult {
    def context: ExecutionContext
  }
  case class Success(rule: Rule, context: ExecutionContext) extends StepResult
  case class Terminated(rule: Rule, context: ExecutionContext) extends StepResult
  case class OutOfTape(rule: Rule, context: ExecutionContext) extends StepResult
  case class RuleNotFound(context: ExecutionContext) extends StepResult
}

sealed trait ExecutionResult { def lastStep: Stepping.StepResult }
case class Success(lastStep: Stepping.Terminated) extends ExecutionResult
case class OutOfTape(lastStep: Stepping.OutOfTape) extends ExecutionResult
case class RuleNotFound(lastStep: Stepping.RuleNotFound) extends ExecutionResult
case class OutOfIterations(lastStep: Stepping.Success) extends ExecutionResult

object Interpreter {

  def tapesWithData(tapes: List[Tape], data: List[List[Symbol]]): Iterator[Tape] =
    tapes.zip(data).iterator.map { case (tape, cells) =>
      cells.zipWithIndex.foldLeft(tape) { case (acc, (cell, index)) =>
        acc.withModifiedMemory(tape.positionOf(index), cell)
      }
    }

  def initialContext(p: Program, s: State, t: State, tapes: Tape*): ExecutionContext = initialContext(p, s, t, tapes.iterator)
  def initialContext(p: Program, s: State, t: State, tapesI: Iterator[Tape]): ExecutionContext = {
    val dim = p.dimension
    val tapes = tapesI.toList
    require(p.dimension == tapes.length, s"Program $p uses ${p.dimension}-tape rules but provided ${tapes.length} tapes")
    val positions = (0 until dim).map(_ => Position.ZERO).toList

    ExecutionContext(p, Head(s, positions), t, tapes, Option.empty)
  }

}

trait Interpreter extends Output {

  def step(context: ExecutionContext): StepResult = {
    val (state, positions, tapes, program, terminalState) = (context.head.currentState, context.head.positions, context.tapes, context.program, context.terminalState)
    assert(state != terminalState)

    val currentSymbols = positions.zipWithIndex.map { case (pos, tapeNum) => tapes(tapeNum).read(pos) }

    program.findRule(state, currentSymbols) match {
      case Some(rule) =>
        assert(state == rule.from)
        assert(rule.read == currentSymbols)
        assert(positions.length == rule.dimension)
        assert(tapes.length == rule.dimension)

        val newTapes = tapes.zip(positions).zip(rule.write).map {
          case ((tape, pos), writeSymbol) => tape.withModifiedMemory(pos, writeSymbol)
        }

        val newPositions = rule.move.zip(positions).map {
          case (direction, oldPosition) => direction.computePosition(oldPosition)
        }

        traceLog(rule.toString)
        trace(newTapes, newPositions)

        if (isOutOfTape(newPositions, newTapes)) {
          assert(isOutOfTape(newPositions, tapes)) // paranoia: out-of-tape property should be the same on every iteration (do not allow rules that change left-infinite tape to right-infinite)
          return Stepping.OutOfTape(rule, context)
        }

        val newHead = Head(rule.to, newPositions)
        val newContext = ExecutionContext(
          program = program,
          head = newHead,
          terminalState = terminalState,
          tapes = newTapes,
          prevContext = Some(context)
        )

        if (rule.to == terminalState) {
          Stepping.Terminated(rule, newContext)
        } else {
          Stepping.Success(rule, newContext)
        }

      case None => Stepping.RuleNotFound(context)
    }
  }

  def fullTraceOf(result: ExecutionResult): List[ExecutionContext] = {
    val stack = mutable.Stack[ExecutionContext]()
    traceOf(result.lastStep.context, stack)
    stack.toList
  }

  @tailrec
  private def traceOf(context: ExecutionContext, stack: mutable.Stack[ExecutionContext]): Unit = {
    stack.push(context)
    context.prevContext match {
      case Some(prev) => traceOf(prev, stack)
      case None =>
    }
  }

  private def trace(e: ExecutionContext): Unit = trace(e.tapes, e.head.positions)

  private def trace(ts: List[Tape], ps: List[Position]): Unit = ts.zip(ps).foreach {
    case (t, p) => traceLog(PrettyPrint.computationState(t, p))
  }

  def execute(startContext: ExecutionContext, maxTransitions: Int): ExecutionResult = {
    require(maxTransitions >= 1,
      s"Max transitions must be a positive integer, got $maxTransitions")
    traceLog(s"Start execution from state: ${startContext.head.currentState.name}")
    trace(startContext)
    executeImpl(startContext, maxTransitions)
  }

  /** Performs at most `remaining` steps. Termination is accepted on any step,
    * including the very last one, so `--max-transitions N` allows N steps. */
  @tailrec
  private def executeImpl(context: ExecutionContext, remaining: Int): ExecutionResult = {
    require(remaining >= 1, s"Internal error: remaining = $remaining")

    step(context) match {
      case s @ Stepping.Success(rule, next) =>
        if (remaining == 1) {
          OutOfIterations(s)
        } else {
          executeImpl(next, remaining - 1)
        }

      case t: Stepping.Terminated => Success(t)
      case oot: Stepping.OutOfTape => OutOfTape(oot)
      case rnf: Stepping.RuleNotFound => RuleNotFound(rnf)
    }
  }
}

