package ceesvee.fs2

import _root_.fs2.Chunk
import _root_.fs2.Pipe
import _root_.fs2.Pull
import _root_.fs2.RaiseThrowable
import _root_.fs2.Stream
import ceesvee.CsvHeader
import ceesvee.CsvReader
import ceesvee.CsvRecordDecoder

import scala.collection.immutable.ArraySeq

object Fs2CsvReader {
  import Fs2CsvParser.parse

  /**
   * Turns a stream of strings into a stream of decoded CSV records.
   *
   * CSV lines are reordered based on the given headers.
   *
   * The input strings must contain new lines as they are split on them. Use a
   * stream that preserves them, for example `Files[F].readUtf8` from `fs2-io`,
   * not a line oriented stream such as `fs2.text.lines`.
   *
   * Raises a [[ceesvee.CsvParser.Error.LineTooLong]] if a line is longer than
   * `maximumLineLength`.
   *
   * Blank and comment lines are skipped according to `options` before reading
   * the header; quote the first column if it starts with `commentPrefix`.
   *
   * Raises a [[CsvHeader.MissingHeaders]] if the header record does not contain
   * all the headers, including when the input is empty.
   */
  def decodeWithHeader[F[_]: RaiseThrowable, T](
    header: CsvHeader[T],
    options: CsvReader.Options,
  ): Pipe[F, String, Either[CsvHeader.Errors, T]] = {

    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    def go(
      stream: Stream[F, ArraySeq[String]],
      decoder: Option[CsvHeader.Decoder[T]],
    ): Pull[F, Either[CsvHeader.Errors, T], Unit] =
      stream.pull.uncons.flatMap {

        case None =>
          if (decoder.isEmpty) {
            Pull.raiseError[F](CsvHeader.MissingHeaders.from(header.headers))
          } else {
            Pull.output(Chunk.empty)
          }

        case Some((chunk, stream)) =>
          decoder.map(d => Right((chunk, d))).orElse {
            chunk.head.map { headerFields =>
              header.create(headerFields).map { decoder =>
                (chunk.drop(1), decoder)
              }
            }
          } match {
            case None => go(stream, decoder)
            case Some(Left(e)) => Pull.raiseError[F](e)
            case Some(Right((records, decoder))) =>
              Pull.output(records.map(decoder.decode(_))) >> go(stream, Some(decoder))
          }
      }

    s => {
      val _s = s.through(parse(options))

      Stream.suspend(go(_s, None).stream)
    }
  }

  /**
   * Turns a stream of strings into a stream of decoded CSV records.
   *
   * The input strings must contain new lines as they are split on them. Use a
   * stream that preserves them, for example `Files[F].readUtf8` from `fs2-io`,
   * not a line oriented stream such as `fs2.text.lines`.
   *
   * Raises a [[ceesvee.CsvParser.Error.LineTooLong]] if a line is longer than
   * `maximumLineLength`.
   */
  def decode[F[_], T](
    options: CsvReader.Options,
  )(using F: RaiseThrowable[F], D: CsvRecordDecoder[T]): Pipe[F, String, Either[CsvRecordDecoder.Errors, T]] = {
    _.through(parse(options)).map(D.decode(_))
  }
}
