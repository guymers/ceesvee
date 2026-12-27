package ceesvee

import scala.collection.immutable.ArraySeq

object CsvReader {
  import CsvParser.parse

  trait Options extends CsvParser.Options
  object Options {

    val Defaults: Impl = apply(
      commentPrefix = CsvParser.Options.Defaults.commentPrefix,
      maximumLineLength = CsvParser.Options.Defaults.maximumLineLength,
      skipBlankRows = CsvParser.Options.Defaults.skipBlankRows,
      trim = CsvParser.Options.Defaults.trim,
      delimiter = CsvParser.Options.Defaults.delimiter,
    )

    case class Impl(
      commentPrefix: Option[String],
      maximumLineLength: Int,
      skipBlankRows: Boolean,
      trim: CsvParser.Options.Trim,
      delimiter: CsvParser.Options.Delimiter,
    ) extends Options {
      CsvParser.Options.validate(this)
    }

    def apply(
      commentPrefix: Option[String],
      maximumLineLength: Int,
      skipBlankRows: Boolean,
      trim: CsvParser.Options.Trim,
      delimiter: CsvParser.Options.Delimiter,
    ): Impl = Impl(
      commentPrefix = commentPrefix,
      maximumLineLength = maximumLineLength,
      skipBlankRows = skipBlankRows,
      trim = trim,
      delimiter = delimiter,
    )
  }

  /**
   * Turns a stream of strings into a stream of decoded CSV records.
   *
   * CSV lines are reordered based on the given headers.
   *
   * The first record is consumed as the header when this method is called.
   *
   * Blank and comment lines are skipped according to `options` before reading
   * the header; quote the first column if it starts with `commentPrefix`.
   *
   * The input strings must contain new lines as they are split on them. Line
   * oriented streams such as `Files.lines` or `Source.getLines` must not be
   * used directly: their chunks do not contain a new line and every line is
   * joined into a single record.
   *
   * A UTF-8 BOM is not stripped: remove it before calling this method.
   */
  @throws[CsvParser.Error.LineTooLong]("if a line is longer than `maximumLineLength`")
  def decodeWithHeader[T](
    in: Iterator[String],
    header: CsvHeader[T],
    options: Options,
  ): Either[CsvHeader.MissingHeaders, Iterator[Either[CsvHeader.Errors, T]]] = {
    val records = parse[ArraySeq](in, options)

    if (!records.hasNext) {
      Left(CsvHeader.MissingHeaders.from(header.headers))
    } else {
      header.create(records.next()).map(decoder => records.map(decoder.decode))
    }
  }

  /**
   * Turns a stream of strings into a stream of decoded CSV records.
   *
   * The given strings must contain new lines as this method splits on them.
   *
   * Blank lines and comment lines are ignored according to `options`.
   *
   * A UTF-8 BOM is not stripped: remove it before calling this method.
   */
  @throws[CsvParser.Error.LineTooLong]("if a line is longer than `maximumLineLength`")
  def decode[T](
    in: Iterator[String],
    options: Options,
  )(using D: CsvRecordDecoder[T]): Iterator[Either[CsvRecordDecoder.Errors, T]] = {
    parse[ArraySeq](in, options).map(fields => D.decode(fields))
  }
}
