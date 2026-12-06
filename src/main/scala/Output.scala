package nsu.turing

trait Output {

  /** Whether per-transition diagnostics are emitted. */
  def trace: Boolean

  /** Whether internal state diagnostics are emitted. */
  def verbose: Boolean

  /** Writes text without a trailing newline, continuing the current line. */
  def logRaw(s: String): Unit

  /** Writes a complete line, terminated by a newline. */
  final def logLine(s: String): Unit = logRaw(s + "\n")

  /** Per-transition diagnostic, emitted only when tracing is enabled. */
  final def traceLog(s: String): Unit = if (trace) logLine(s)

  /** Internal state diagnostic, emitted only when verbose mode is enabled. */
  final def verboseLog(s: String): Unit = if (verbose) logLine(s)
}

class ConsoleOutput(val trace: Boolean, val verbose: Boolean) extends Output {
  override def logRaw(s: String): Unit = print(s)
}
