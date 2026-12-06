package nsu.turing

/**
 * Sink for all emulator output.
 *
 * `logLine` / `logRaw` are user-facing output (always emitted); `trace` / `verbose`
 * are diagnostics gated by the corresponding CLI flags. Implementations decide
 * whether a diagnostic is enabled, so callers never branch on flags themselves.
 */
trait Output {

  /** Writes a complete line, terminated by a newline. */
  def logLine(s: String): Unit

  /** Writes text without a trailing newline, continuing the current line. */
  def logRaw(s: String): Unit

  /** Per-transition diagnostic, emitted only when tracing is enabled. */
  def trace(s: String): Unit

  /** Internal state diagnostic, emitted only when verbose mode is enabled. */
  def verbose(s: String): Unit
}

/** Writes to standard out, honouring the `--trace` / `--verbose` flags. */
class ConsoleOutput(traceEnabled: Boolean, verboseEnabled: Boolean) extends Output {
  override def logLine(s: String): Unit = println(s)
  override def logRaw(s: String): Unit = print(s)
  override def trace(s: String): Unit = if (traceEnabled) println(s)
  override def verbose(s: String): Unit = if (verboseEnabled) println(s)
}
