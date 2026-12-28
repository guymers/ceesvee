package ceesvee.zio

import _root_.zio.Chunk
import _root_.zio.Trace as ZIOTrace
import _root_.zio.stream.ZChannel
import _root_.zio.stream.ZPipeline
import ceesvee.CsvParser

object ZioCsvParser {
  import CsvParser.Error
  import CsvParser.LineSplitter
  import CsvParser.canIgnoreLines
  import CsvParser.ignoreLine
  import CsvParser.parseLine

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
  )(using ZIOTrace): ZPipeline[Any, CsvParser.Error, String, String] = {
    val maxLineLength = options.maximumLineLength

    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    def drain(
      it: Iterator[String],
      splitter: LineSplitter,
    ): ZChannel[Any, Nothing, Chunk[String], Any, CsvParser.Error, Chunk[String], Unit] =
      splitter.splitNext[Chunk](it, CsvParser.MaxLinesPerChunk) match {
        case None => ZChannel.fail(Error.LineTooLong(maxLineLength))
        case Some(lines) if splitter.hasPending || it.hasNext =>
          ZChannel.write(lines) *> drain(it, splitter)
        case Some(lines) if lines.isEmpty =>
          loop(splitter)
        case Some(lines) =>
          ZChannel.write(lines) *> loop(splitter)
      }

    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    def loop(splitter: LineSplitter): ZChannel[Any, Nothing, Chunk[String], Any, CsvParser.Error, Chunk[String], Unit] =
      ZChannel.readWithCause(
        in = (strings: Chunk[String]) => drain(strings.iterator, splitter),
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

    ZPipeline.fromChannel(ZChannel.suspend(loop(new LineSplitter(maxLineLength.toLong))))
  }
}
