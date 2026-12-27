package ceesvee

import scala.annotation.tailrec
import scala.collection.Factory
import scala.collection.mutable

object CsvParser {

  trait Options {
    def commentPrefix: Option[String]

    /**
     * Maximum length of a line.
     *
     * Counted in UTF-16 code units for string based parsers and in UTF-8 bytes
     * for byte based parsers. For ASCII input both lengths will be the same.
     */
    def maximumLineLength: Int
    def skipBlankRows: Boolean
    def trim: Options.Trim
    def delimiter: Options.Delimiter
  }
  object Options {

    val Defaults: Impl = apply(
      commentPrefix = None,
      maximumLineLength = 10_000,
      skipBlankRows = false,
      trim = Trim.True,
      delimiter = Options.Delimiter.Comma,
    )

    case class Impl(
      commentPrefix: Option[String],
      maximumLineLength: Int,
      skipBlankRows: Boolean,
      trim: Trim,
      delimiter: Options.Delimiter,
    ) extends Options {
      require(maximumLineLength >= 0, s"maximumLineLength must be non-negative, got ${maximumLineLength.toString}")
    }

    def apply(
      commentPrefix: Option[String],
      maximumLineLength: Int,
      skipBlankRows: Boolean,
      trim: Trim,
      delimiter: Options.Delimiter,
    ): Impl = Impl(
      commentPrefix = commentPrefix,
      maximumLineLength = maximumLineLength,
      skipBlankRows = skipBlankRows,
      trim = trim,
      delimiter = delimiter,
    )

    enum Delimiter extends Serializable with Product {
      case Comma, Tab
    }

    enum Trim extends Serializable with Product {
      case True, False, Start, End

      def strip(str: String): String = this match {
        case True => str.strip
        case False => str
        case Start => str.stripLeading
        case End => str.stripTrailing
      }
    }
  }

  /**
   * Parses the given strings into CSV fields.
   *
   * The given strings must contain new lines as this method splits on them.
   *
   * Blank lines and comment lines are ignored according to `options`.
   */
  @throws[Error.LineTooLong]("if a line is longer than `maximumLineLength`")
  def parse[C[_]](
    in: Iterator[String],
    options: Options,
  )(using f: Factory[String, C[String]]): Iterator[C[String]] = {
    val lines = splitLines(in, options)
    val withoutIgnoredLines = if (canIgnoreLines(options)) {
      lines.filter(str => !ignoreLine(str, options))
    } else {
      lines
    }
    withoutIgnoredLines.map(parseLine(_, options))
  }

  private[ceesvee] def canIgnoreLines(options: Options): Boolean = {
    options.skipBlankRows || options.commentPrefix.exists(_.nonEmpty)
  }

  def ignoreLine(line: String, options: Options): Boolean = {
    val l = options.delimiter match {
      case Options.Delimiter.Comma => options.trim.strip(line)
      case Options.Delimiter.Tab => stripLineExcludingTab(line, options.trim)
    }
    ignoreTrimmedLine(l, options)
  }

  @SuppressWarnings(Array("org.wartremover.warts.Var", "org.wartremover.warts.While"))
  private def stripLineExcludingTab(line: String, trim: Options.Trim): String = {
    if (trim == Options.Trim.False) {
      line
    } else {
      var s = 0
      var e = line.length
      if (trim == Options.Trim.True || trim == Options.Trim.Start) {
        while (s < e && isNonTabWhitespace(line.charAt(s))) s += 1
      }
      if (trim == Options.Trim.True || trim == Options.Trim.End) {
        while (e > s && isNonTabWhitespace(line.charAt(e - 1))) e -= 1
      }
      if (s == 0 && e == line.length) line
      else if (s == e) ""
      else line.substring(s, e)
    }
  }

  private inline def isNonTabWhitespace(c: Char): Boolean = c != '\t' && isWhitespace(c)

  private[ceesvee] def ignoreTrimmedLine(line: String, options: Options): Boolean = {
    isBlank(line, options) || isComment(line, options)
  }

  private def isBlank(line: String, options: Options): Boolean = {
    options.skipBlankRows && line.isEmpty
  }

  private def isComment(line: String, options: Options): Boolean = {
    options.commentPrefix.filter(_.nonEmpty).exists(line.startsWith(_))
  }

  /**
   * Splits the given strings into CSV lines by splitting on either '\r\n' or
   * '\n'.
   *
   * '"' is the only valid escape for nested double quotes.
   */
  @throws[Error.LineTooLong]("if a line is longer than `maximumLineLength`")
  def splitLines(in: Iterator[String], options: Options): Iterator[String] = new SplitLinesIterator(in, options)
  @SuppressWarnings(Array(
    "org.wartremover.warts.MutableDataStructures",
    "org.wartremover.warts.Throw",
    "org.wartremover.warts.Var",
  ))
  private final class SplitLinesIterator(in: Iterator[String], options: Options) extends Iterator[String] {
    // empty strings cannot produce a line, filtering them here keeps hasNext consistent
    private var chunks = in.filter(_.nonEmpty)
    private val toOutput = mutable.Queue.empty[String]
    private val splitter = new LineSplitter(options.maximumLineLength.toLong)

    override def hasNext = toOutput.nonEmpty || splitter.hasLeftover || chunks.hasNext

    @tailrec override def next() = {
      if (toOutput.nonEmpty) {
        toOutput.dequeue()
      } else if (chunks.hasNext) {
        if (!splitter.split(chunks.next(), toOutput)) {
          toOutput.clear()
          splitter.reset()
          chunks = Iterator.empty
          throw Error.LineTooLong(options.maximumLineLength)
        } else {
          next()
        }
      } else if (splitter.leftoverLength > options.maximumLineLength) {
        splitter.reset()
        throw Error.LineTooLong(options.maximumLineLength)
      } else if (splitter.hasLeftover) {
        splitter.finish()
      } else {
        throw new NoSuchElementException("next on empty iterator")
      }
    }
  }

  sealed trait Error
  object Error {
    final case class LineTooLong(maximum: Int) extends RuntimeException(
        s"CSV line exceeded maximum length of ${maximum.toString}",
      ) with Error
  }

  case class State(
    leftover: String,
    insideQuoteIndex: Int,
    previousCarriageReturn: Boolean,
  ) {
    // A trailing '\r' outside quotes may be the start of a '\r\n' split across chunks.
    private[ceesvee] def pendingLineLength: Int = {
      if (previousCarriageReturn && insideQuoteIndex < 0 && leftover.nonEmpty) {
        leftover.length - 1
      } else {
        leftover.length
      }
    }
  }
  object State {
    val initial: State = State(
      leftover = "",
      insideQuoteIndex = -1,
      previousCarriageReturn = false,
    )
  }

  @SuppressWarnings(Array(
    "org.wartremover.warts.MutableDataStructures",
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  private[ceesvee] final class LineSplitter(maxLineLength: Long) {
    private val leftover = new java.lang.StringBuilder
    private var insideQuote = false
    private var previousCarriageReturn = false
    private var lineTooLong = false

    def hasLeftover: Boolean = leftover.length > 0
    def leftoverLength: Int = leftover.length

    def finish(): String = {
      val result = leftover.toString
      reset()
      result
    }

    def reset(): Unit = {
      leftover.setLength(0)
      insideQuote = false
      previousCarriageReturn = false
      lineTooLong = false
    }

    def initFrom(state: State): Unit = {
      val _ = leftover.append(state.leftover)
      insideQuote = state.insideQuoteIndex >= 0
      previousCarriageReturn = state.previousCarriageReturn
      lineTooLong = pendingLineLength > maxLineLength
    }

    def toState: State = State(
      leftover = leftover.toString,
      insideQuoteIndex = if (insideQuote) 0 else -1,
      previousCarriageReturn = previousCarriageReturn,
    )

    private def pendingLineLength: Long = {
      val len = leftover.length
      if (previousCarriageReturn && !insideQuote && len > 0) (len - 1).toLong else len.toLong
    }

    def splitAll[C[S] <: Iterable[S]](
      strings: IterableOnce[String],
    )(using f: Factory[String, C[String]]): Option[C[String]] = {
      if (lineTooLong) {
        None
      } else {
        val builder = f.newBuilder
        val it = strings.iterator
        while (it.hasNext && !lineTooLong) {
          val _ = split(it.next(), builder)
        }
        if (lineTooLong) None else Some(builder.result())
      }
    }

    def split(string: String, out: mutable.Growable[String]): Boolean = {
      if (lineTooLong) {
        false
      } else if (string.isEmpty) {
        true
      } else {
        val len = string.length
        var i = 0
        var sliceStart = 0

        if (leftover.length > 0 && !insideQuote && previousCarriageReturn && string.charAt(0) == '\n') {
          val lineLen = (leftover.length - 1).toLong
          if (lineLen > maxLineLength) {
            lineTooLong = true
          } else {
            leftover.setLength(leftover.length - 1)
            val _ = out.addOne(leftover.toString)
            leftover.setLength(0)
            i = 1
            sliceStart = 1
          }
        }

        while (i < len && !lineTooLong) {
          val c = string.charAt(i)
          if (c > '"') {
            i += 1
          } else if (c == '"') {
            insideQuote = !insideQuote
            i += 1
          } else if (c == '\n') {
            if (insideQuote) {
              i += 1
            } else {
              emitLine(string, sliceStart, i, out)
              i += 1
              sliceStart = i
            }
          } else if (c == '\r') {
            if (insideQuote || (i + 1) == len) {
              i += 1
            } else if (string.charAt(i + 1) == '\n') {
              emitLine(string, sliceStart, i, out)
              i += 2
              sliceStart = i
            } else {
              i += 1
            }
          } else {
            i += 1
          }
        }

        if (!lineTooLong) {
          if (sliceStart < len) {
            val newLen = leftover.length.toLong + (len - sliceStart)
            val nextPreviousCarriageReturn = string.charAt(len - 1) == '\r'
            val nextPendingLen = if (nextPreviousCarriageReturn && !insideQuote) newLen - 1L else newLen
            if (nextPendingLen > maxLineLength) {
              lineTooLong = true
            } else {
              val _ = leftover.append(string, sliceStart, len)
              previousCarriageReturn = nextPreviousCarriageReturn
            }
          } else {
            previousCarriageReturn = false
          }
        }

        !lineTooLong
      }
    }

    private def emitLine(string: String, sliceStart: Int, end: Int, out: mutable.Growable[String]): Unit = {
      val lineLen = leftover.length.toLong + (end - sliceStart)
      if (lineLen > maxLineLength) {
        lineTooLong = true
      } else if (leftover.length > 0) {
        val _ = leftover.append(string, sliceStart, end)
        val _ = out.addOne(leftover.toString)
        leftover.setLength(0)
      } else {
        val _ = out.addOne(string.substring(sliceStart, end))
      }
    }
  }

  @SuppressWarnings(Array(
    "org.wartremover.warts.MutableDataStructures",
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  def splitStrings[C[S] <: Iterable[S]](
    strings: C[String],
    state: State,
  )(using f: Factory[String, C[String]]): (State, C[String]) = {
    val builder = f.newBuilder
    val splitter = new LineSplitter(Long.MaxValue)
    splitter.initFrom(state)
    var anyNonEmpty = false

    val it = strings.iterator
    while (it.hasNext) {
      val s = it.next()
      if (s.nonEmpty) {
        anyNonEmpty = true
        val _ = splitter.split(s, builder)
      }
    }

    val finalState = if (anyNonEmpty) splitter.toState else state
    (finalState, builder.result())
  }

  private[ceesvee] def splitStringsWithLimit[C[S] <: Iterable[S]](
    strings: IterableOnce[String],
    state: State,
    maxLineLength: Int,
  )(using f: Factory[String, C[String]]): Option[(State, C[String])] = {
    val splitter = new LineSplitter(maxLineLength.toLong)
    splitter.initFrom(state)
    splitter.splitAll(strings).map(lines => (splitter.toState, lines))
  }

  /**
   * Parse a line into a collection of CSV fields.
   */
  @SuppressWarnings(Array(
    "org.wartremover.warts.MutableDataStructures",
    "org.wartremover.warts.NonUnitStatements",
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  def parseLine[C[_]](
    line: String,
    options: Options,
  )(using f: Factory[String, C[String]]): C[String] = {
    val fields = f.newBuilder
    val delimiter = options.delimiter match {
      case Options.Delimiter.Comma => ','
      case Options.Delimiter.Tab => '\t'
    }
    val trim = options.trim
    val len = line.length
    var sliceStart = 0
    var i = 0
    var insideQuote = false
    var quoteCount = 0

    while (i < len) {
      val char = line.charAt(i)
      if (char > ',') {
        i += 1
      } else if (char == delimiter && !insideQuote) {
        fields.addOne(extractField(line, sliceStart, i, quoteCount, trim))
        i += 1
        sliceStart = i
        quoteCount = 0
      } else if (char == '"') {
        insideQuote = !insideQuote
        quoteCount += 1
        i += 1
      } else {
        i += 1
      }
    }

    fields.addOne(extractField(line, sliceStart, i, quoteCount, trim))

    fields.result()
  }

  // quoteCount < 0 means the number of quotes in the slice is unknown
  @SuppressWarnings(Array("org.wartremover.warts.Var", "org.wartremover.warts.While"))
  private def extractField(
    line: String,
    start: Int,
    end: Int,
    quoteCount: Int,
    trim: Options.Trim,
  ): String = {
    if (quoteCount == 0) {
      var s = start
      var e = end
      if (trim == Options.Trim.True || trim == Options.Trim.Start) {
        while (s < e && isWhitespace(line.charAt(s))) s += 1
      }
      if (trim == Options.Trim.True || trim == Options.Trim.End) {
        while (e > s && isWhitespace(line.charAt(e - 1))) e -= 1
      }
      if (s == e) "" else line.substring(s, e)
    } else {
      // always ignore whitespace around a quoted cell
      var ts = start
      var te = end
      while (ts < te && isWhitespace(line.charAt(ts))) ts += 1
      while (te > ts && isWhitespace(line.charAt(te - 1))) te -= 1

      if (te - ts >= 2 && line.charAt(ts) == '"' && line.charAt(te - 1) == '"') {
        val innerStart = ts + 1
        val innerEnd = te - 1
        if (innerStart == innerEnd) {
          ""
        } else if (quoteCount == 2) {
          line.substring(innerStart, innerEnd)
        } else {
          // only a quoted field has doubled quotes that need unescaping
          line.substring(innerStart, innerEnd).replace("\"\"", "\"")
        }
      } else if (ts == te) {
        if (trim == Options.Trim.False) line.substring(start, end) else ""
      } else {
        trim match {
          case Options.Trim.True => line.substring(ts, te)
          case Options.Trim.False => line.substring(start, end)
          case Options.Trim.Start => line.substring(ts, end)
          case Options.Trim.End => line.substring(start, te)
        }
      }
    }
  }

  private[ceesvee] def trimStringAndUnescape(options: Options, str: String): String = {
    extractField(str, 0, str.length, quoteCount = -1, options.trim)
  }

  // All ASCII whitespace is <= ' '; the first non-ASCII Character.isWhitespace code point is U+1680.
  private[ceesvee] inline def isWhitespace(c: Char): Boolean =
    if (c > ' ') c >= 0x1680 && Character.isWhitespace(c)
    else c == ' ' || (c >= '\t' && c <= '\r') || c >= 0x1c

  private[ceesvee] inline def isAsciiWhitespace(b: Byte): Boolean =
    b <= ' ' && b >= 0 &&
    (b == ' ' || (b >= '\t' && b <= '\r') || b >= 0x1c)
}
