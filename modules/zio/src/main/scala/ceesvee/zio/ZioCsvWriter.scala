package ceesvee.zio

import _root_.zio.Trace as ZIOTrace
import _root_.zio.stream.ZStream
import ceesvee.CsvRecordEncoder
import ceesvee.CsvWriter

object ZioCsvWriter {
  import CsvWriter.fieldsToLine

  /**
   * Encode rows into CSV lines prepending the given header.
   */
  def encodeWithHeader[R, E, A](
    header: Iterable[String],
    rows: ZStream[R, E, A],
  )(using CsvRecordEncoder[A], ZIOTrace): ZStream[R, E, String] = {
    ZStream.succeed(fieldsToLine(header)) ++ encode(rows)
  }

  /**
   * Encode rows into CSV lines.
   */
  def encode[R, E, A](
    rows: ZStream[R, E, A],
  )(using encoder: CsvRecordEncoder[A], trace: ZIOTrace): ZStream[R, E, String] = {
    rows.mapChunks { chunk =>
      val builder = CsvWriter.newLineBuilder(encoder)
      chunk.map(CsvWriter.encodeRowInto(_, encoder, builder))
    }
  }
}
