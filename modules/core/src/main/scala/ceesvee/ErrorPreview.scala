package ceesvee

private[ceesvee] object ErrorPreview {

  private[ceesvee] val MaxLength = 64

  @SuppressWarnings(Array("org.wartremover.warts.While"))
  def formatFields(fields: Iterable[String]): String = {
    val sb = new java.lang.StringBuilder(MaxLength)
    val it = fields.iterator

    if (it.hasNext) {
      appendBounded(sb, it.next())
      while (it.hasNext && sb.length() < MaxLength) {
        val _ = sb.append(',')
        if (sb.length() < MaxLength) {
          appendBounded(sb, it.next())
        }
      }
    }

    sb.toString
  }

  @SuppressWarnings(Array("org.wartremover.warts.While"))
  def formatMap(fields: Map[String, String]): String = {
    val sb = new java.lang.StringBuilder(MaxLength)
    val it = fields.iterator

    if (it.hasNext) {
      val (k, v) = it.next()
      appendEntry(sb, k, v)
      while (it.hasNext && sb.length() < MaxLength) {
        val _ = sb.append(',')
        if (sb.length() < MaxLength) {
          val (k, v) = it.next()
          appendEntry(sb, k, v)
        }
      }
    }

    sb.toString
  }

  private def appendEntry(sb: java.lang.StringBuilder, key: String, value: String): Unit = {
    appendBounded(sb, key)
    appendBounded(sb, " -> ")
    appendBounded(sb, value)
  }

  private def appendBounded(sb: java.lang.StringBuilder, str: String): Unit = {
    val remaining = MaxLength - sb.length()
    if (remaining > 0) {
      val len = math.min(str.length, remaining)
      val _ = sb.append(str, 0, len)
    }
  }
}
