package ceesvee

object CsvWriter {

  trait Options {

    /**
     * Comment line prefix used when reading the output.
     *
     * When set to a non-empty string, the first field of a row is quoted if
     * leaving it unquoted would make the line start with this prefix.
     */
    def commentPrefix: Option[String]
  }
  object Options {

    val Defaults: Impl = apply(
      commentPrefix = None,
    )

    case class Impl(
      commentPrefix: Option[String],
    ) extends Options {
      commentPrefix.filter(_.nonEmpty).foreach { prefix =>
        require(!prefix.startsWith("\""), "commentPrefix must not start with '\"'")
        require(!prefix.contains('\n') && !prefix.contains('\r'), "commentPrefix must not contain line breaks")
      }
    }

    def apply(
      commentPrefix: Option[String],
    ): Impl = Impl(
      commentPrefix = commentPrefix,
    )
  }

  /**
   * Encode rows into CSV lines prepending the given header.
   */
  def encodeWithHeader[T](
    header: Iterable[String],
    rows: Iterator[T],
    options: Options,
  )(using CsvRecordEncoder[T]): Iterator[String] = {
    Iterator(fieldsToLine(header, options)) ++ encode(rows, options)
  }

  private val DefaultLineCapacity = 64

  /**
   * Encode rows into CSV lines.
   */
  def encode[T](
    rows: Iterator[T],
    options: Options,
  )(using E: CsvRecordEncoder[T]): Iterator[String] = {
    rows.map(encodeRow(_, E, options))
  }

  @SuppressWarnings(Array("org.wartremover.warts.Var", "org.wartremover.warts.While"))
  private[ceesvee] def encodeRow[T](row: T, E: CsvRecordEncoder[T], options: Options): String = {
    val numFields = E.numFields
    val fields = new Array[String](numFields)
    E.encodeInto(row, fields, 0)
    if (numFields == 0) {
      ""
    } else {
      val builder = new java.lang.StringBuilder(DefaultLineCapacity)
      appendFirstField(builder, fields(0), hasMoreFields = numFields > 1, options)
      var i = 1
      while (i < numFields) {
        val _ = builder.append(',')
        appendField(builder, fields(i))
        i += 1
      }
      builder.toString
    }
  }

  /**
   * Encode fields into a single CSV line.
   */
  @SuppressWarnings(Array("org.wartremover.warts.While"))
  def fieldsToLine(fields: Iterable[String], options: Options): String = {
    val builder = new java.lang.StringBuilder(DefaultLineCapacity)
    val it = fields.iterator

    if (it.hasNext) {
      val first = it.next()
      appendFirstField(builder, first, hasMoreFields = it.hasNext, options)
      while (it.hasNext) {
        val _ = builder.append(',')
        appendField(builder, it.next())
      }
    }

    builder.toString
  }

  def quoteField(field: String): String = {
    if (needsQuoting(field)) {
      val builder = new java.lang.StringBuilder(field.length + 2)
      appendQuotedField(builder, field)
      builder.toString
    } else {
      field
    }
  }

  def needsQuoting(s: String): Boolean = {
    s.nonEmpty && (
      CsvParser.isWhitespace(s.charAt(0)) ||
      CsvParser.isWhitespace(s.charAt(s.length - 1)) ||
      containsSpecialCharacter(s)
    )
  }

  private def appendFirstField(
    builder: java.lang.StringBuilder,
    field: String,
    hasMoreFields: Boolean,
    options: Options,
  ): Unit = {
    if (needsFirstFieldQuoting(field, hasMoreFields, options)) {
      appendQuotedField(builder, field)
    } else {
      val _ = builder.append(field)
    }
  }

  private def needsFirstFieldQuoting(
    field: String,
    hasMoreFields: Boolean,
    options: Options,
  ): Boolean = {
    needsQuoting(field) ||
    (options.commentPrefix match {
      case Some(prefix) if prefix.nonEmpty =>
        field.startsWith(prefix) ||
        (hasMoreFields && field.length < prefix.length && prefix.charAt(field.length) == ',' && prefix.startsWith(field))
      case _ => false
    })
  }

  private def appendField(builder: java.lang.StringBuilder, field: String): Unit = {
    if (needsQuoting(field)) {
      appendQuotedField(builder, field)
    } else {
      val _ = builder.append(field)
    }
  }

  @SuppressWarnings(Array(
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  private def appendQuotedField(builder: java.lang.StringBuilder, field: String): Unit = {
    val _ = builder.append('"')

    val len = field.length
    var start = 0
    var quoteIdx = field.indexOf('"', start)
    while (quoteIdx >= 0) {
      val _ = builder.append(field, start, quoteIdx)
      val _ = builder.append("\"\"")
      start = quoteIdx + 1
      quoteIdx = field.indexOf('"', start)
    }
    if (start < len) {
      val _ = builder.append(field, start, len)
    }

    val _ = builder.append('"')
  }

  private val SpecialCharMask: Long = (1L << '\n') | (1L << '\r') | (1L << '"') | (1L << ',')

  @SuppressWarnings(Array("org.wartremover.warts.Var", "org.wartremover.warts.While"))
  private def containsSpecialCharacter(s: String): Boolean = {
    val len = s.length
    var i = 0
    var contains = false

    while (i < len) {
      val c = s.charAt(i)
      if (c <= ',' && ((SpecialCharMask & (1L << c)) != 0L)) {
        contains = true
        i = len
      } else {
        i += 1
      }
    }

    contains
  }

}
