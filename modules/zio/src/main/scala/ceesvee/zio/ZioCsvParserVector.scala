package ceesvee.zio

import _root_.zio.Chunk
import _root_.zio.Ref
import _root_.zio.Trace as ZIOTrace
import _root_.zio.ZIO
import _root_.zio.stream.ZPipeline
import ceesvee.CsvParser
import ceesvee.CsvParserVector

import java.nio.charset.StandardCharsets

object ZioCsvParserVector {
  import CsvParser.Error
  import CsvParserVector.State
  import CsvParserVector.parseLine
  import CsvParserVector.splitBytesWithLimit

  /**
   * Turns a stream of bytes into a stream of CSV records.
   *
   * The bytes are interpreted as UTF-8 and may be split across chunks at any
   * point.
   *
   * Requires the Java vector API to be available at runtime:
   * `--add-modules=jdk.incubator.vector`.
   */
  def parse(
    options: CsvParser.Options,
  )(using ZIOTrace): ZPipeline[Any, Error, Byte, Chunk[String]] = {
    val withoutIgnoredLines = if (CsvParser.canIgnoreLines(options)) {
      val predicate = CsvParserVector.ignoreLinePredicate(options)
      ZPipeline.filter[Array[Byte]](bytes => !predicate(bytes))
    } else {
      ZPipeline.identity[Array[Byte]]
    }

    _splitLines(options) >>>
      withoutIgnoredLines >>>
      ZPipeline.map(parseLine[Chunk](_, options))
  }

  /**
   * Split strings into CSV lines using both '\n' and '\r\n' as delimiters.
   *
   * Delimiters within double-quotes are ignored.
   *
   * Requires the Java vector API to be available at runtime:
   * `--add-modules=jdk.incubator.vector`.
   */
  def splitLines(
    options: CsvParser.Options,
  )(using ZIOTrace): ZPipeline[Any, Error, Byte, String] = {
    _splitLines(options).map(new String(_, StandardCharsets.UTF_8))
  }

  private def _splitLines(
    options: CsvParser.Options,
  )(using ZIOTrace) = ZPipeline.fromPush {
    val maxLineLength = options.maximumLineLength

    Ref.make((State.initial, false)).map { stateRef => (chunk: Option[Chunk[Byte]]) =>
      chunk match {
        case None =>
          stateRef.getAndSet((State.initial, false)).flatMap {
            case (_, true) =>
              ZIO.fail(Error.LineTooLong(maxLineLength))
            case (s, false) =>
              if (s.leftover.length > maxLineLength) {
                ZIO.fail(Error.LineTooLong(maxLineLength))
              } else if (s.leftover.isEmpty) {
                ZIO.succeed(Chunk.empty)
              } else {
                ZIO.succeed(Chunk(s.leftover))
              }
          }

        case Some(bytes) =>
          stateRef.modify {
            case (s, true) =>
              (Left(Error.LineTooLong(maxLineLength)), (s, true))
            case (s, false) if s.pendingLineLength > maxLineLength =>
              (Left(Error.LineTooLong(maxLineLength)), (s, true))
            case (s, false) =>
              val (newState, lines, exceeded) =
                splitBytesWithLimit[Chunk](bytes.toArray, s, maxLineLength, cloneBytes = false)
              if (exceeded && lines.isEmpty) {
                (Left(Error.LineTooLong(maxLineLength)), (newState, true))
              } else {
                (Right(lines), (newState, exceeded))
              }
          }.flatMap(ZIO.fromEither(_))
      }
    }
  }
}
