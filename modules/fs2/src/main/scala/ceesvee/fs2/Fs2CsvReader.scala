package ceesvee.fs2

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
   * Raises a [[CsvHeader.MissingHeaders]] if the first line does not contain
   * all the headers, including when the input is empty.
   */
  def decodeWithHeader[F[_]: RaiseThrowable, T](
    header: CsvHeader[T],
    options: CsvReader.Options,
  ): Pipe[F, String, Either[CsvHeader.Errors, T]] = {

    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    def awaitingHeader(
      stream: Stream[F, ArraySeq[String]],
    ): Pull[F, Either[CsvHeader.Errors, T], Unit] =
      stream.pull.uncons.flatMap {
        case None =>
          Pull.raiseError[F](CsvHeader.MissingHeaders.from(header.headers))

        case Some((chunk, tail)) =>
          chunk.head match {
            case None =>
              awaitingHeader(tail)
            case Some(headerFields) =>
              header.create(headerFields) match {
                case Left(e) =>
                  Pull.raiseError[F](e)
                case Right(decoder) =>
                  val records = chunk.drop(1)
                  val emit = if (records.isEmpty) Pull.done else Pull.output(records.map(decoder.decode(_)))
                  emit >> decoding(tail, decoder)
              }
          }
      }

    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    def decoding(
      stream: Stream[F, ArraySeq[String]],
      decoder: CsvHeader.Decoder[T],
    ): Pull[F, Either[CsvHeader.Errors, T], Unit] =
      stream.pull.uncons.flatMap {
        case None =>
          Pull.done
        case Some((chunk, tail)) =>
          Pull.output(chunk.map(decoder.decode(_))) >> decoding(tail, decoder)
      }

    s => {
      val _s = s.through(parse(options))

      Stream.suspend(awaitingHeader(_s).stream)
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
