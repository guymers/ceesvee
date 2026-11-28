package ceesvee.fs2

import _root_.fs2.Chunk
import _root_.fs2.Pipe as fs2Pipe
import _root_.fs2.Pull
import _root_.fs2.RaiseThrowable
import _root_.fs2.Stream
import ceesvee.CsvParser

import scala.collection.immutable.ArraySeq

object Fs2CsvParser {
  import CsvParser.Error
  import CsvParser.State
  import CsvParser.canIgnoreLines
  import CsvParser.ignoreLine
  import CsvParser.parseLine
  import CsvParser.splitStrings

  /**
   * Turns a stream of strings into a stream of CSV records.
   *
   * The input strings must contain new lines as they are split on them. Use a
   * stream that preserves them, for example `Files[F].readUtf8` from `fs2-io`,
   * not a line oriented stream such as `fs2.text.lines`.
   *
   * Raises a [[CsvParser.Error.LineTooLong]] if a line is longer than
   * `maximumLineLength`.
   */
  def parse[F[_]: RaiseThrowable](
    options: CsvParser.Options,
  ): fs2Pipe[F, String, ArraySeq[String]] = {
    val withoutIgnoredLines: fs2Pipe[F, String, String] =
      if (canIgnoreLines(options)) {
        _.filter(str => !ignoreLine(str, options))
      } else {
        identity
      }

    _.through(splitLines(options))
      .through(withoutIgnoredLines)
      .map(parseLine[ArraySeq](_, options))
  }

  /**
   * Split strings into CSV lines using both '\n' and '\r\n' as delimiters.
   *
   * Delimiters within double-quotes are ignored.
   *
   * Each input chunk is expected to contain the new lines that terminate its
   * lines: a chunk without a new line is carried over and joined with the next
   * one.
   *
   * Raises a [[CsvParser.Error.LineTooLong]] if a line is longer than
   * `maximumLineLength`.
   */
  def splitLines[F[_]: RaiseThrowable](
    options: CsvParser.Options,
  ): fs2Pipe[F, String, String] = {

    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    def go(stream: Stream[F, String], state: State, first: Boolean): Pull[F, String, Unit] =
      stream.pull.uncons.flatMap {
        case None if first => Pull.done // fs2.text.lines does this so I assume it is important

        case None =>
          if (state.leftover.length > options.maximumLineLength) {
            Pull.raiseError[F](Error.LineTooLong(options.maximumLineLength))
          } else if (state.leftover.isEmpty) {
            Pull.output(Chunk.empty)
          } else {
            Pull.output1(state.leftover)
          }

        case Some((chunk, stream)) =>
          if (state.pendingLineLength > options.maximumLineLength) {
            Pull.raiseError[F](Error.LineTooLong(options.maximumLineLength))
          } else {
            val (newState, lines) = splitStrings(chunk.toArraySeq, state)

            if (lines.exists(_.length > options.maximumLineLength)) {
              Pull.raiseError[F](Error.LineTooLong(options.maximumLineLength))
            } else {
              Pull.output(Chunk.from(lines)) >> go(stream, newState, first = false)
            }
          }
      }

    s => Stream.suspend(go(s, State.initial, first = true).stream)
  }
}
