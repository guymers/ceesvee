package ceesvee.zio

import _root_.zio.Chunk
import _root_.zio.Ref
import _root_.zio.Trace as ZIOTrace
import _root_.zio.ZIO
import _root_.zio.stream.ZPipeline
import ceesvee.CsvParser

object ZioCsvParser {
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
   * stream that preserves them, for example `ZStream.fromInputStream` decoded
   * with `ZPipeline.utfDecode`, not a line oriented stream.
   */
  def parse(
    options: CsvParser.Options,
  )(using ZIOTrace): ZPipeline[Any, Error, String, Chunk[String]] = {
    val withoutIgnoredLines = if (canIgnoreLines(options)) {
      ZPipeline.filter[String](str => !ignoreLine(str, options))
    } else {
      ZPipeline.identity[String]
    }

    splitLines(options) >>>
      withoutIgnoredLines >>>
      ZPipeline.map(parseLine[Chunk](_, options))
  }

  /**
   * Split strings into CSV lines using both '\n' and '\r\n' as delimiters.
   *
   * Delimiters within double-quotes are ignored.
   *
   * Each input chunk is expected to contain the new lines that terminate its
   * lines: a chunk without a new line is carried over and joined with the next
   * one.
   */
  def splitLines(
    options: CsvParser.Options,
  )(using ZIOTrace): ZPipeline[Any, CsvParser.Error, String, String] = ZPipeline.fromPush {
    val maxLineLength = options.maximumLineLength

    Ref.make(State.initial).map { stateRef => (chunk: Option[Chunk[String]]) =>
      (chunk match {
        case None =>
          stateRef.getAndSet(State.initial).map { case State(leftover, _, _) =>
            if (leftover.isEmpty) Chunk.empty else Chunk(leftover)
          }

        case Some(strings) =>
          stateRef.get.flatMap { state =>
            if (state.pendingLineLength > maxLineLength) {
              ZIO.fail(Error.LineTooLong(maxLineLength))
            } else {
              stateRef.modify(splitStrings(strings, _).swap)
            }
          }

      }).flatMap { lines =>
        if (lines.exists(_.length > maxLineLength)) {
          ZIO.fail(Error.LineTooLong(maxLineLength))
        } else {
          ZIO.succeed(lines)
        }
      }
    }
  }
}
