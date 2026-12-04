package ceesvee

import scala.annotation.switch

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
  private val MaxReusableCapacity = 4096

  /**
   * Encode rows into CSV lines.
   */
  def encode[T](
    rows: Iterator[T],
  )(using E: CsvRecordEncoder[T]): Iterator[String] = {
    val builder = newLineBuilder(E)
    rows.map(encodeRowInto(_, E, builder))
  }

  private[ceesvee] def newLineBuilder[T](E: CsvRecordEncoder[T]): java.lang.StringBuilder = {
    new java.lang.StringBuilder(Math.max(DefaultLineCapacity, E.numFields * 16))
  }

  private[ceesvee] def encodeRowInto[T](
    row: T,
    E: CsvRecordEncoder[T],
    builder: java.lang.StringBuilder,
  ): String = {
    builder.setLength(0)
    val _ = E.appendTo(row, builder, hasField = false)
    val line = builder.toString
    if (builder.capacity() > MaxReusableCapacity) {
      builder.setLength(0)
      builder.trimToSize()
    }
    line
  }

  private[ceesvee] def encodeRow[T](row: T, E: CsvRecordEncoder[T]): String = {
    val builder = newLineBuilder(E)
    val _ = E.appendTo(row, builder, hasField = false)
    builder.toString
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
    val len = field.length
    if (len == 0) {
      field
    } else if (Character.isWhitespace(field.charAt(0)) || Character.isWhitespace(field.charAt(len - 1))) {
      val builder = new java.lang.StringBuilder(len + 2)
      appendQuotedField(builder, field, 0)
      builder.toString
    } else {
      val idx = firstSpecialChar(field)
      if (idx < 0) {
        field
      } else {
        val builder = new java.lang.StringBuilder(len + 2)
        appendQuotedField(builder, field, idx)
        builder.toString
      }
    }
  }

  def needsQuoting(s: String): Boolean = {
    s.nonEmpty && (
      Character.isWhitespace(s.charAt(0)) ||
      Character.isWhitespace(s.charAt(s.length - 1)) ||
      firstSpecialChar(s) >= 0
    )
  }

  private[ceesvee] def appendField(builder: java.lang.StringBuilder, field: String): Unit = {
    val len = field.length
    if (len == 0) {
      ()
    } else if (Character.isWhitespace(field.charAt(0)) || Character.isWhitespace(field.charAt(len - 1))) {
      appendQuotedField(builder, field, 0)
    } else {
      val idx = firstSpecialChar(field)
      if (idx < 0) {
        val _ = builder.append(field)
      } else {
        appendQuotedField(builder, field, idx)
      }
    }
  }

  @SuppressWarnings(Array(
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  private def appendQuotedField(builder: java.lang.StringBuilder, field: String, searchFrom: Int): Unit = {
    val _ = builder.append('"')

    var quoteIdx = field.indexOf('"', searchFrom)
    if (quoteIdx < 0) {
      val _ = builder.append(field)
    } else {
      val len = field.length
      var start = 0
      while (quoteIdx >= 0) {
        val _ = builder.append(field, start, quoteIdx)
        val _ = builder.append("\"\"")
        start = quoteIdx + 1
        quoteIdx = field.indexOf('"', start)
      }
      if (start < len) {
        val _ = builder.append(field, start, len)
      }
    }

    val _ = builder.append('"')
  }

  @SuppressWarnings(Array("org.wartremover.warts.Var", "org.wartremover.warts.While"))
  private def firstSpecialChar(s: String): Int = {
    val len = s.length
    var i = 0
    var found = -1

    while (i < len) {
      (s.charAt(i): @switch) match {

        case '"' | ',' | '\n' | '\r' =>
          found = i
          i = len

        case _ =>
          i += 1
      }
    }

    found
  }

}
