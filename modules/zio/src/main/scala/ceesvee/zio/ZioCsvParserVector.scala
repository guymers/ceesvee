package ceesvee.zio

import _root_.zio.Chunk
import _root_.zio.Trace as ZIOTrace
import _root_.zio.stream.ZChannel
import _root_.zio.stream.ZPipeline
import ceesvee.CsvParser
import ceesvee.CsvParserVector

import java.nio.charset.StandardCharsets

object ZioCsvParserVector {
  import CsvParser.Error
  import CsvParserVector.LineSplitter
  import CsvParserVector.parseLine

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
      ZPipeline.filter[Array[Byte]](bytes => !CsvParser.ignoreLine(new String(bytes, StandardCharsets.UTF_8), options))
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
  )(using ZIOTrace): ZPipeline[Any, Error, Byte, Array[Byte]] = {
    val maxLineLength = options.maximumLineLength

    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    def drain(splitter: LineSplitter): ZChannel[Any, Nothing, Chunk[Byte], Any, Error, Chunk[Array[Byte]], Unit] =
      splitter.splitNext[Chunk](CsvParser.MaxLinesPerChunk) match {
        case None => ZChannel.fail(Error.LineTooLong(maxLineLength))
        case Some(lines) if splitter.hasPending =>
          ZChannel.write(lines) *> drain(splitter)
        case Some(lines) if lines.isEmpty =>
          loop(splitter)
        case Some(lines) =>
          ZChannel.write(lines) *> loop(splitter)
      }

    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    def loop(splitter: LineSplitter): ZChannel[Any, Nothing, Chunk[Byte], Any, Error, Chunk[Array[Byte]], Unit] =
      ZChannel.readWithCause(
        in = (bytes: Chunk[Byte]) => {
          if (bytes.isEmpty) {
            loop(splitter)
          } else {
            splitter.load(bytes.toArray)
            drain(splitter)
          }
        },
        halt = cause => ZChannel.refailCause(cause),
        done = _ => {
          if (splitter.leftoverLength > maxLineLength) {
            ZChannel.fail(Error.LineTooLong(maxLineLength))
          } else if (!splitter.hasLeftover) {
            ZChannel.unit
          } else {
            ZChannel.write(Chunk.single(splitter.finish()))
          }
        },
      )

    ZPipeline.fromChannel(ZChannel.suspend(loop(new LineSplitter(maxLineLength))))
  }
}
