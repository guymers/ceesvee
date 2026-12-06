package ceesvee

object CsvWriter {

  /**
   * Encode rows into CSV lines prepending the given header.
   */
  def encodeWithHeader[T](
    header: Iterable[String],
    rows: Iterator[T],
  )(using CsvRecordEncoder[T]): Iterator[String] = {
    Iterator(fieldsToLine(header)) ++ encode(rows)
  }

  private val DefaultLineCapacity = 64

  /**
   * Encode rows into CSV lines.
   */
  def encode[T](
    rows: Iterator[T],
  )(using E: CsvRecordEncoder[T]): Iterator[String] = {
    rows.map(encodeRow(_, E))
  }

  @SuppressWarnings(Array("org.wartremover.warts.Var", "org.wartremover.warts.While"))
  private[ceesvee] def encodeRow[T](row: T, E: CsvRecordEncoder[T]): String = {
    val numFields = E.numFields
    val fields = new Array[String](numFields)
    E.encodeInto(row, fields, 0)
    if (numFields == 0) {
      ""
    } else {
      val builder = new java.lang.StringBuilder(DefaultLineCapacity)
      appendField(builder, fields(0))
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
  def fieldsToLine(fields: Iterable[String]): String = {
    val builder = new java.lang.StringBuilder(DefaultLineCapacity)
    val it = fields.iterator

    if (it.hasNext) {
      appendField(builder, it.next())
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
