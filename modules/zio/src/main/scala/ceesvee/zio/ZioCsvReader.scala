package ceesvee.zio

import _root_.zio.Chunk
import _root_.zio.Trace as ZIOTrace
import _root_.zio.stream.ZChannel
import _root_.zio.stream.ZPipeline
import _root_.zio.stream.ZStream
import ceesvee.CsvHeader
import ceesvee.CsvParser
import ceesvee.CsvReader
import ceesvee.CsvRecordDecoder

object ZioCsvReader {

  type Error = CsvParser.Error.LineTooLong | CsvHeader.MissingHeaders
  object Error {
    type LineTooLong = CsvParser.Error.LineTooLong
    val LineTooLong: CsvParser.Error.LineTooLong.type = CsvParser.Error.LineTooLong

    type MissingHeaders = CsvHeader.MissingHeaders
    val MissingHeaders: CsvHeader.MissingHeaders.type = CsvHeader.MissingHeaders
  }

  /**
   * Turns a stream of strings into a stream of decoded CSV records.
   *
   * CSV lines are reordered based on the given headers.
   *
   * The input strings must contain new lines as they are split on them. Do not
   * feed line oriented streams directly.
   *
   * Blank and comment lines are skipped according to `options` before reading
   * the header; quote the first column if it starts with `commentPrefix`.
   *
   * Fails with [[Error.MissingHeaders]] if the header record does not contain
   * all the headers, including when the input is empty.
   */
  def decodeWithHeader[R, E, T](
    stream: ZStream[R, E, String],
    header: CsvHeader[T],
    options: CsvReader.Options,
  )(using ZIOTrace): ZStream[R, Either[E, Error], Either[CsvHeader.Errors, T]] = {
    decodeWithHeader_(stream, header)(ZioCsvParser.parse(options))
  }

  private[zio] def decodeWithHeader_[R, E, A, T](
    stream: ZStream[R, E, A],
    header: CsvHeader[T],
  )(
    parse: ZPipeline[Any, CsvParser.Error, A, Chunk[String]],
  )(using ZIOTrace): ZStream[R, Either[E, Error], Either[CsvHeader.Errors, T]] = {
    type DecodeChannel =
      ZChannel[Any, Either[E, Error], Chunk[Chunk[String]], Any, Either[E, Error], Chunk[Either[CsvHeader.Errors, T]], Unit]

    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    def awaitingHeader: DecodeChannel = ZChannel.readWithCause(
      in = (chunk: Chunk[Chunk[String]]) =>
        chunk.headOption match {
          case None => awaitingHeader
          case Some(headerFields) =>
            header.create(headerFields) match {
              case Left(missing) => ZChannel.fail(Right(missing))
              case Right(decoder) =>
                val rest = chunk.drop(1)
                val out = if (rest.isEmpty) ZChannel.unit else ZChannel.write(rest.map(decoder.decode(_)))
                out *> decoding(decoder)
            }
        },
      halt = cause => ZChannel.refailCause(cause),
      done = _ => ZChannel.fail(Right(CsvHeader.MissingHeaders.from(header.headers))),
    )

    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    def decoding(decoder: CsvHeader.Decoder[T]): DecodeChannel = ZChannel.readWithCause(
      in = (chunk: Chunk[Chunk[String]]) => ZChannel.write(chunk.map(decoder.decode(_))) *> decoding(decoder),
      halt = cause => ZChannel.refailCause(cause),
      done = _ => ZChannel.unit,
    )

    stream
      .mapError(Left(_))
      .via {
        parse.mapError {
          case e: CsvParser.Error.LineTooLong => Right(e)
        }
      }
      .via(ZPipeline.fromChannel(awaitingHeader))
  }

  /**
   * Turns a stream of strings into a stream of decoded CSV records.
   *
   * The input strings must contain new lines as they are split on them. Do not
   * feed line oriented streams directly.
   */
  def decode[T](
    options: CsvReader.Options,
  )(using D: CsvRecordDecoder[T], trace: ZIOTrace): ZPipeline[Any, CsvParser.Error, String, Either[CsvRecordDecoder.Errors, T]] = {
    ZioCsvParser.parse(options) >>> ZPipeline.map(D.decode(_))
  }
}
