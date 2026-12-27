package nsu.turing

import scala.collection.immutable

case class Symbol(value: String) extends AnyVal
case class State(name: String) extends AnyVal

case class Alphabet(symbols: immutable.Set[Symbol], defaultSymbol: Symbol) {
  require(symbols.contains(defaultSymbol))
  override def toString: String = PrettyPrint.alphabet(this)
}
object Alphabet { def apply(defaultSymbol: Symbol, restSymbols: Symbol*): Alphabet = Alphabet(restSymbols.appended(defaultSymbol).toSet, defaultSymbol) }

case class Position(offs: Long) extends AnyVal with Ordered[Position] {
  override def compare(that: Position): Int = java.lang.Long.compare(this.offs, that.offs)

  def inc: Position = Position(Math.addExact(offs, 1L))
  def dec: Position = Position(Math.subtractExact(offs, 1L))
  def shifted(delta: Int): Position = Position(Math.addExact(offs, delta.toLong))
}

object Position {
  val ZERO: Position = Position(0)

  def apply(value: Int): Position = new Position(value.toLong)

  def min(xs: Position*): Position = xs.min
  def max(xs: Position*): Position = xs.max

  def interval(fromInclusive: Position, toInclusive: Position): Iterator[Position] =
    Iterator.iterate(fromInclusive)(_.inc).takeWhile(_ <= toInclusive)
}

case class Head(currentState: State, positions: List[Position])

abstract class Tape(val defaultSymbol: Symbol, private val memoryState: Map[Position, Symbol]) {
  def read(pos: Position): Symbol = {
    requireValid(pos)
    memoryState.getOrElse(pos, defaultSymbol)
  }

  def withModifiedMemory(pos: Position, newValue: Symbol): Tape = {
    requireValid(pos)
    this.withMemory(pos, newValue)
  }

  private def requireValid(pos: Position): Unit =
    if (!isValidPosition(pos)) throw new IllegalArgumentException(s"idx $pos is not valid")

  def leftmostUsed(): Position = memoryState.keys.min
  def rightmostUsed(): Position = memoryState.keys.max

  def positionOf(index: Int): Position = Position(index)
  def indexOf(pos: Position): Option[Int] = Option.when(pos.offs.isValidInt && pos.offs >= 0)(pos.offs.toInt)
  def isValidPosition(pos: Position): Boolean
  protected def withMemory(pos: Position, sym: Symbol): Tape
}

case class InfiniteTape(override val defaultSymbol: Symbol, memoryState: Map[Position, Symbol]) extends Tape(defaultSymbol, memoryState) {
  override def isValidPosition(pos: Position): Boolean = true
  override protected def withMemory(pos: Position, sym: Symbol): Tape = InfiniteTape(defaultSymbol, memoryState + (pos -> sym))
}

object InfiniteTape {
  def apply(defaultSymbol: Symbol): InfiniteTape = InfiniteTape(defaultSymbol, Map(Position.ZERO -> defaultSymbol))
}

// infinite to the right
case class RightSidedTape(override val defaultSymbol: Symbol, memoryState: Map[Position, Symbol]) extends Tape(defaultSymbol, memoryState) {
  override def isValidPosition(pos: Position): Boolean = pos >= Position.ZERO
  override protected def withMemory(pos: Position, sym: Symbol): Tape = RightSidedTape(defaultSymbol, memoryState + (pos -> sym))
}

object RightSidedTape {
  def apply(defaultSymbol: Symbol): RightSidedTape = RightSidedTape(defaultSymbol, Map(Position.ZERO -> defaultSymbol))
}

// infinite to the left
case class LeftSidedTape(override val defaultSymbol: Symbol, memoryState: Map[Position, Symbol]) extends Tape(defaultSymbol, memoryState) {
  override def isValidPosition(pos: Position): Boolean = pos <= Position.ZERO
  override def positionOf(index: Int): Position = Position(-index)
  override def indexOf(pos: Position): Option[Int] =
    Option.when(pos.offs.isValidInt && pos.offs <= 0)((-pos.offs).toInt)

  override protected def withMemory(pos: Position, sym: Symbol): Tape = LeftSidedTape(defaultSymbol, memoryState + (pos -> sym))
}

object LeftSidedTape {
  def apply(defaultSymbol: Symbol): LeftSidedTape = LeftSidedTape(defaultSymbol, Map(Position.ZERO -> defaultSymbol))
}

sealed abstract class Direction(val name: String) {     def computePosition(p: Position): Position }
case object MoveRight extends Direction("R") { override def computePosition(p: Position): Position = p.inc }
case object MoveLeft extends Direction("L")  { override def computePosition(p: Position): Position = p.dec }
case object NoMove extends Direction("H")    { override def computePosition(p: Position): Position = p }

case class Rule(from: State, to: State, read: List[Symbol], write: List[Symbol], move: List[Direction]) {
  require(dimension > 0, s"Rule must read at least one symbol (one per tape): ${from.name}")
  require(write.length == dimension, s"Rule reads $dimension symbols but writes ${write.length}: ${from.name}")
  require(move.length == dimension, s"Rule reads $dimension symbols but moves ${move.length}: ${from.name}")

  def dimension: Int = read.length

  override def toString: String = PrettyPrint.rule(this)
}

case class Program(alphabet: Alphabet, rules: immutable.Set[Rule]) {
  require(rules.flatMap(_.read).forall(alphabet.symbols.contains),
    s"Program reads symbols not from an alphabet." +
    s"\nAlphabet = $alphabet. " +
    s"\nError rules = ${PrettyPrint.rules(rules.filter {!_.read.forall(alphabet.symbols.contains)})}")

  require(rules.flatMap(_.write).forall(alphabet.symbols.contains),
    s"Program writes symbols not from an alphabet." +
    s"\nAlphabet = $alphabet. " +
    s"\nError rules = ${PrettyPrint.rules(rules.filter {!_.write.forall(alphabet.symbols.contains)})}")

  require(rules.forall(_.dimension == dimension), "Program contains rules with different dimensions.")

  def dimension: Int = rules.headOption.map(_.dimension).getOrElse(0)

  private val searchMap = Program.buildSearchMap(rules)

  def findRule(currentState: State, currentSymbols: List[Symbol]): Option[Rule] = searchMap.get((currentState, currentSymbols))
}

object Program {

  def apply(alphabet: Alphabet, rules: Rule*): Program = Program(alphabet, rules.toSet)

  private def buildSearchMap(rules: immutable.Set[Rule]): immutable.Map[(State, List[Symbol]), Rule] =
    rules.foldLeft(Map.empty[(State, List[Symbol]), Rule]) { case (acc, r) =>
      val key = (r.from, r.read)
      if (acc.contains(key)) throw new IllegalArgumentException(s"Conflicting rules: $r and ${acc(key)}")
      acc + (key -> r)
    }
}
object Text {

  /** Splits `value` at every non-overlapping occurrence of `separator`, which
    * is taken literally (regex metacharacters have no special meaning).
    *
    * Unlike `String.split`:
    *  - a trailing separator yields a trailing empty part;
    *  - `limit` is the maximum number of parts (like Python's `maxsplit + 1`),
    *    so `limit = 2` splits at most once;
    *  - an empty separator splits into single characters. */
  def splitLiterally(value: String, separator: String, limit: Int = Int.MaxValue): List[String] =
    if (limit <= 1) List(value)
    else if (separator.isEmpty) value.toCharArray.map(_.toString).toList
    else {
      val parts = List.newBuilder[String]
      var from = 0
      var splits = 0
      var at = value.indexOf(separator)
      while (at >= 0 && splits < limit - 1) {
        parts += value.substring(from, at)
        from = at + separator.length
        splits += 1
        at = value.indexOf(separator, from)
      }
      parts += value.substring(from)
      parts.result()
    }
}
