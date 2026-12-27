package ceesvee

import java.nio.charset.StandardCharsets
import jdk.incubator.vector.ByteVector
import scala.annotation.tailrec
import scala.collection.Factory
import scala.collection.mutable

@SuppressWarnings(Array(
  "org.wartremover.warts.MutableDataStructures",
  "org.wartremover.warts.Throw",
  "org.wartremover.warts.Var",
  "org.wartremover.warts.While",
))
object CsvParserVector {
  import CsvParser.Error
  import CsvParser.Options

  /**
   * @see
   *   [[CsvParser.parse]]
   */
  @throws[Error.LineTooLong]("if a line is longer than `maximumLineLength`")
  def parse[C[_]](
    in: Iterator[Array[Byte]],
    options: Options,
  )(using f: Factory[String, C[String]]): Iterator[C[String]] = {
    val lines = splitLines(in, options)
    val withoutIgnoredLines = if (CsvParser.canIgnoreLines(options)) {
      lines.filter(bytes => !CsvParser.ignoreLine(new String(bytes, Utf8), options))
    } else {
      lines
    }
    withoutIgnoredLines.map(parseLine(_, options))
  }

  /**
   * Splits the given byte arrays into CSV lines using the Vector API by
   * splitting on either '\r\n' or '\n'.
   *
   * '"' is the only valid escape for nested double quotes.
   */
  @throws[Error.LineTooLong]("if a line is longer than `maximumLineLength`")
  private def splitLines(in: Iterator[Array[Byte]], options: Options): Iterator[Array[Byte]] = new SplitLinesVectorIterator(in, options)
  private final class SplitLinesVectorIterator(in: Iterator[Array[Byte]], options: Options) extends Iterator[Array[Byte]] {
    // empty chunk has no line and would otherwise be returned as one at EOF
    private var chunks = in.filter(_.nonEmpty)
    private val toOutput = mutable.Queue.empty[Array[Byte]]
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

  private[ceesvee] final class LineSplitter(maxLineLength: Long) {
    private var leftoverBuf: Array[Byte] = Array.emptyByteArray
    private var leftoverLen: Int = 0
    private var insideQuote: Boolean = false
    private var prevCarriageReturn: Boolean = false
    private var lineTooLong: Boolean = false

    def hasLeftover: Boolean = leftoverLen > 0
    def leftoverLength: Int = leftoverLen

    def finish(): Array[Byte] = {
      val result = arraySlice(leftoverBuf, 0, leftoverLen)
      reset()
      result
    }

    def reset(): Unit = {
      leftoverBuf = Array.emptyByteArray
      leftoverLen = 0
      insideQuote = false
      prevCarriageReturn = false
      lineTooLong = false
    }

    def splitChunk[C[S] <: Iterable[S]](
      bytes: Array[Byte],
    )(using f: Factory[Array[Byte], C[Array[Byte]]]): Option[C[Array[Byte]]] = {
      if (lineTooLong) {
        None
      } else {
        val builder = f.newBuilder
        if (split(bytes, builder)) Some(builder.result()) else None
      }
    }

    def splitAll[C[S] <: Iterable[S]](
      chunks: IterableOnce[Array[Byte]],
    )(using f: Factory[Array[Byte], C[Array[Byte]]]): Option[C[Array[Byte]]] = {
      if (lineTooLong) {
        None
      } else {
        val builder = f.newBuilder
        val it = chunks.iterator
        while (it.hasNext && !lineTooLong) {
          val _ = split(it.next(), builder)
        }
        if (lineTooLong) None else Some(builder.result())
      }
    }

    def split(
      bytes: Array[Byte],
      out: mutable.Growable[Array[Byte]],
    ): Boolean = {
      if (lineTooLong) {
        false
      } else if (bytes.isEmpty) {
        true
      } else {
        var sliceStart = 0
        val loopBound = ByteVectorSpecies.loopBound(bytes.length)

        var i = 0
        while (i < bytes.length && !lineTooLong) {
          val vector = if (i >= loopBound) {
            val m = ByteVectorSpecies.indexInRange(i, bytes.length)
            ByteVector.fromArray(ByteVectorSpecies, bytes, i, m)
          } else {
            ByteVector.fromArray(ByteVectorSpecies, bytes, i)
          }

          val quotes = vector.eq(Quote).toLong
          val quoteMask = setAllBitsBetweenQuotes(quotes, insideQuote)
          if ((java.lang.Long.bitCount(quotes) & 1) != 0) insideQuote = !insideQuote

          val crIgnoringWithinQuotes = vector.eq(CarriageReturn).toLong & ~quoteMask
          var nlIgnoringWithinQuotes = vector.eq(NewLine).toLong & ~quoteMask

          /* \ = \r, | = \n
              a\|b\c|"d\|e"|f
              000000010000100 = quotes
              000000011111100 = quoteMask
              010010000100000 = crChars
              010010000000000 = crIgnoringWithinQuotes
              001000100010010 = nlChars
              001000100000010 = nlIgnoringWithinQuotes
           */

          while (nlIgnoringWithinQuotes != 0L && !lineTooLong) {
            val r = java.lang.Long.numberOfTrailingZeros(nlIgnoringWithinQuotes)
            nlIgnoringWithinQuotes &= nlIgnoringWithinQuotes - 1L

            val isPrevCr = (r == 0 && prevCarriageReturn) || (r > 0 && ((crIgnoringWithinQuotes & (1L << (r - 1))) != 0L))

            val sliceTo = i + r
            val crFromPreviousChunk = i == 0 && r == 0 && isPrevCr
            emitLine(bytes, sliceStart, sliceTo, isPrevCr, crFromPreviousChunk, out)
            sliceStart = sliceTo + 1
          }

          val vectorLength = Math.min(ByteVectorSpecies.length, bytes.length - i)
          prevCarriageReturn = (crIgnoringWithinQuotes & (1L << (vectorLength - 1))) != 0L
          if (!lineTooLong) {
            val processedEnd = i + vectorLength
            val currentLen = leftoverLen.toLong + (processedEnd - sliceStart)
            // A trailing '\r' outside quotes may be the start of a '\r\n' split across vectors or chunks.
            val currentPendingLen = if (prevCarriageReturn && currentLen > 0L) currentLen - 1L else currentLen
            if (currentPendingLen > maxLineLength) {
              lineTooLong = true
            }
          }
          i = i + ByteVectorSpecies.length
        }

        if (!lineTooLong && sliceStart < bytes.length) {
          appendLeftover(bytes, sliceStart, bytes.length - sliceStart)
        }

        !lineTooLong
      }
    }

    private def emitLine(
      bytes: Array[Byte],
      sliceStart: Int,
      sliceTo: Int,
      isPrevCr: Boolean,
      crFromPreviousChunk: Boolean,
      out: mutable.Growable[Array[Byte]],
    ): Unit = {
      val effectiveLeftoverLen = if (crFromPreviousChunk && leftoverLen > 0) leftoverLen - 1 else leftoverLen
      val to = if (isPrevCr && !crFromPreviousChunk) sliceTo - 1 else sliceTo
      val sliceLen = to - sliceStart
      val lineLen = effectiveLeftoverLen.toLong + sliceLen
      if (lineLen > maxLineLength) {
        lineTooLong = true
      } else {
        val line =
          if (effectiveLeftoverLen > 0) {
            val dest = Array.ofDim[Byte](lineLen.toInt)
            System.arraycopy(leftoverBuf, 0, dest, 0, effectiveLeftoverLen)
            if (sliceLen > 0) {
              System.arraycopy(bytes, sliceStart, dest, effectiveLeftoverLen, sliceLen)
            }
            dest
          } else {
            arraySlice(bytes, sliceStart, to)
          }
        leftoverLen = 0
        val _ = out.addOne(line)
      }
    }

    private def appendLeftover(src: Array[Byte], from: Int, len: Int): Unit = {
      val required = leftoverLen + len
      if (required > leftoverBuf.length) {
        val maxBufSize = Math.min(if (maxLineLength == Long.MaxValue) Long.MaxValue else maxLineLength + 1L, Int.MaxValue.toLong)
        val doubled = leftoverBuf.length.toLong * 2L
        val desired = Math.max(Math.max(doubled, required.toLong), 64L)
        val newCap = Math.max(required.toLong, Math.min(desired, maxBufSize)).toInt
        leftoverBuf = java.util.Arrays.copyOf(leftoverBuf, newCap)
      }
      System.arraycopy(src, from, leftoverBuf, leftoverLen, len)
      leftoverLen = required
    }
  }

  private val Quote: Byte = '"'
  private val Comma: Byte = ','
  private val Tab: Byte = '\t'
  private val NewLine: Byte = '\n'
  private val CarriageReturn: Byte = '\r'
  private val Utf8 = StandardCharsets.UTF_8

  private val ByteVectorSpecies = {
    // VectorMask.toLong/fromLong supports at most 64 lanes (512 bits)
    if (ByteVector.SPECIES_PREFERRED.length() > 64) ByteVector.SPECIES_512 else ByteVector.SPECIES_PREFERRED
  }

  /**
   * Parse a line into a collection of CSV fields.
   */
  private[ceesvee] def parseLine[C[_]](
    bytes: Array[Byte],
    options: Options,
  )(using f: Factory[String, C[String]]): C[String] = {

    val builder = f.newBuilder
    var insideQuote = false
    var sliceStart = 0
    val delimiter = options.delimiter match {
      case Options.Delimiter.Comma => Comma
      case Options.Delimiter.Tab => Tab
    }

    val loopBound = ByteVectorSpecies.loopBound(bytes.length)

    var i = 0
    while (i < bytes.length) {
      val vector = if (i >= loopBound) {
        val m = ByteVectorSpecies.indexInRange(i, bytes.length)
        ByteVector.fromArray(ByteVectorSpecies, bytes, i, m)
      } else {
        ByteVector.fromArray(ByteVectorSpecies, bytes, i)
      }

      val quotes = vector.eq(Quote).toLong
      val quoteMask = setAllBitsBetweenQuotes(quotes, insideQuote)
      if ((java.lang.Long.bitCount(quotes) & 1) != 0) insideQuote = !insideQuote

      var delimiterIgnoringWithinQuotes = vector.eq(delimiter).toLong & ~quoteMask

      /*
          a,"b""c","d,e","",f
          0010110101000101100 = quotes
          0100000010010010010 = commaChars
          0100000010000010010 = commaIgnoringWithinQuotes
       */

      while (delimiterIgnoringWithinQuotes != 0L) {
        val r = java.lang.Long.numberOfTrailingZeros(delimiterIgnoringWithinQuotes)
        delimiterIgnoringWithinQuotes &= delimiterIgnoringWithinQuotes - 1L

        val sliceTo = i + r
        val str = handleField(bytes, sliceStart, sliceTo, options)
        val _ = builder += str
        sliceStart = sliceTo + 1
      }

      i = i + ByteVectorSpecies.length
    }

    val str = handleField(bytes, sliceStart, bytes.length, options)
    val _ = builder += str

    builder.result()
  }

  private def handleField(bytes: Array[Byte], from: Int, until: Int, options: Options): String = {
    if (from >= until) {
      ""
    } else {
      var ts = from
      var te = until
      while (ts < te && CsvParser.isAsciiWhitespace(bytes(ts))) ts += 1
      while (te > ts && CsvParser.isAsciiWhitespace(bytes(te - 1))) te -= 1

      if (ts < te && (bytes(ts) < 0 || bytes(te - 1) < 0)) {
        CsvParser.trimStringAndUnescape(options, new String(bytes, from, until - from, Utf8))
      } else if (te - ts >= 2 && bytes(ts) == Quote && bytes(te - 1) == Quote) {
        val innerStart = ts + 1
        val innerEnd = te - 1
        if (innerStart == innerEnd) {
          ""
        } else {
          new String(bytes, innerStart, innerEnd - innerStart, Utf8).replace("\"\"", "\"")
        }
      } else if (ts == te) {
        if (options.trim == Options.Trim.False) new String(bytes, from, until - from, Utf8) else ""
      } else {
        val trim = options.trim
        val s = if (trim == Options.Trim.True || trim == Options.Trim.Start) ts else from
        val e = if (trim == Options.Trim.True || trim == Options.Trim.End) te else until
        new String(bytes, s, e - s, Utf8)
      }
    }
  }

  private def setAllBitsBetweenQuotes(quotes: Long, startsInsideQuote: Boolean) = {
    var parity = quotes
    parity = parity ^ (parity << 1)
    parity = parity ^ (parity << 2)
    parity = parity ^ (parity << 4)
    parity = parity ^ (parity << 8)
    parity = parity ^ (parity << 16)
    parity = parity ^ (parity << 32)
    (if (startsInsideQuote) ~parity else parity) | quotes
  }

  private def arraySlice(src: Array[Byte], from: Int, to: Int) = {
    val size = to - from

    if (size <= 0) {
      Array.emptyByteArray
    } else {
      val dest = Array.ofDim[Byte](size)
      System.arraycopy(src, from, dest, 0, size)
      dest
    }
  }
}
