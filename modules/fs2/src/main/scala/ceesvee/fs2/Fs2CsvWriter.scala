package ceesvee.fs2

import _root_.fs2.Stream
import ceesvee.CsvRecordEncoder
import ceesvee.CsvWriter

object Fs2CsvWriter {
  import CsvWriter.fieldsToLine

  /**
   * Encode rows into CSV lines prepending the given header.
   */
  def encodeWithHeader[F[_], A](
    header: Iterable[String],
    rows: Stream[F, A],
  )(using CsvRecordEncoder[A]): Stream[F, String] = {
    Stream.emit(fieldsToLine(header)) ++ encode(rows)
  }

  /**
   * Encode rows into CSV lines.
   */
  def encode[F[_], A](
    rows: Stream[F, A],
  )(using E: CsvRecordEncoder[A]): Stream[F, String] = {
    rows.mapChunks { chunk =>
      val builder = CsvWriter.newLineBuilder(E)
      chunk.map(CsvWriter.encodeRowInto(_, E, builder))
    }
  }
}
