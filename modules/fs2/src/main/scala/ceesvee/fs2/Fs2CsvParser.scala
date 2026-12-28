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
  import CsvParser.LineSplitter
  import CsvParser.canIgnoreLines
  import CsvParser.ignoreLine
  import CsvParser.parseLine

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
    val maxLineLength = options.maximumLineLength

    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    def drain(it: Iterator[String], rest: Stream[F, String], splitter: LineSplitter): Pull[F, String, Unit] =
      splitter.splitNext[ArraySeq](it, CsvParser.MaxLinesPerChunk) match {
        case None => Pull.raiseError[F](Error.LineTooLong(maxLineLength))
        case Some(lines) if splitter.hasPending || it.hasNext =>
          Pull.output(Chunk.from(lines)) >> drain(it, rest, splitter)
        case Some(lines) if lines.isEmpty =>
          go(rest, splitter, first = false)
        case Some(lines) =>
          Pull.output(Chunk.from(lines)) >> go(rest, splitter, first = false)
      }

    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    def go(stream: Stream[F, String], splitter: LineSplitter, first: Boolean): Pull[F, String, Unit] =
      stream.pull.uncons.flatMap {
        case None if first => Pull.done // fs2.text.lines does this so I assume it is important

        case None =>
          if (splitter.leftoverLength > maxLineLength) {
            Pull.raiseError[F](Error.LineTooLong(maxLineLength))
          } else if (!splitter.hasLeftover) {
            Pull.output(Chunk.empty)
          } else {
            Pull.output1(splitter.finish())
          }

        case Some((chunk, rest)) =>
          drain(chunk.iterator, rest, splitter)
      }

    s => Stream.suspend(go(s, new LineSplitter(maxLineLength.toLong), first = true).stream)
  }
}
