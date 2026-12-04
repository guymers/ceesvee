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
      val predicate = ignoreLinePredicate(options)
      lines.filter(bytes => !predicate(bytes))
    } else {
      lines
    }
    withoutIgnoredLines.map(parseLine(_, options))
  }

  private[ceesvee] def ignoreLinePredicate(options: Options): Array[Byte] => Boolean = {
    val trim = options.trim
    val trimStart = trim == Options.Trim.True || trim == Options.Trim.Start
    val trimEnd = trim == Options.Trim.True || trim == Options.Trim.End
    val skipBlankRows = options.skipBlankRows
    val prefixBytes = options.commentPrefix.filter(_.nonEmpty).map(_.getBytes(Utf8))

    bytes => {
      val len = bytes.length
      var s = 0
      if (trimStart) {
        while (s < len && bytes(s) >= 0 && Character.isWhitespace(bytes(s).toInt)) s += 1
      }
      var e = len
      if (trimEnd) {
        while (e > s && bytes(e - 1) >= 0 && Character.isWhitespace(bytes(e - 1).toInt)) e -= 1
      }

      if (s < e && bytes(s) < 0 && (trimStart || trimEnd)) {
        CsvParser.ignoreLine(new String(bytes, Utf8), options)
      } else if (s == e) {
        skipBlankRows
      } else {
        prefixBytes match {
          case Some(prefix) =>
            if (e - s < prefix.length) {
              false
            } else {
              var idx = 0
              var matches = true
              while (idx < prefix.length && matches) {
                if (bytes(s + idx) != prefix(idx)) matches = false
                idx += 1
              }
              if (matches && trimEnd && bytes(e - 1) < 0) {
                CsvParser.ignoreLine(new String(bytes, Utf8), options)
              } else {
                matches
              }
            }
          case None =>
            false
        }
      }
    }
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
    private val chunks = in.filter(_.nonEmpty)
    private val toOutput = mutable.Queue.empty[Array[Byte]]
    private var state = State.initial

    override def hasNext = toOutput.nonEmpty || chunks.hasNext || state.leftover.nonEmpty

    @tailrec override def next() = {
      if (toOutput.nonEmpty) {
        val line = toOutput.dequeue()
        if (line.length > options.maximumLineLength) {
          toOutput.clear()
          state = State.initial
          throw Error.LineTooLong(options.maximumLineLength)
        } else {
          line
        }
      } else {
        val leftover = state.leftover
        if (!chunks.hasNext) {
          if (leftover.length > options.maximumLineLength) {
            state = State.initial
            throw Error.LineTooLong(options.maximumLineLength)
          } else if (leftover.nonEmpty) {
            state = State.initial
            leftover
          } else {
            throw new NoSuchElementException("next on empty iterator")
          }
        } else {
          if (state.pendingLineLength > options.maximumLineLength) {
            state = State.initial
            throw Error.LineTooLong(options.maximumLineLength)
          }

          val bytes = chunks.next()
          state = splitBytesInto(bytes, state, toOutput, cloneBytes = true)
          next()
        }
      }
    }
  }

  private[ceesvee] class State(
    val leftover: Array[Byte],
    val insideQuote: Boolean,
    val prevCarriageReturn: Boolean,
  ) {
    // A trailing '\r' outside quotes may be the start of a '\r\n' split across chunks.
    private[ceesvee] def pendingLineLength: Int = {
      if (prevCarriageReturn && leftover.nonEmpty) {
        leftover.length - 1
      } else {
        leftover.length
      }
    }
  }
  private[ceesvee] object State {
    val initial: State = new State(
      leftover = Array.emptyByteArray,
      insideQuote = false,
      prevCarriageReturn = false,
    )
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

  private[ceesvee] def splitBytes[C[S] <: Iterable[S]](
    bytes: Array[Byte],
    state: State,
  )(using f: Factory[Array[Byte], C[Array[Byte]]]): (State, C[Array[Byte]]) = {
    val builder = f.newBuilder
    val newState = splitBytesInto(bytes, state, builder, cloneBytes = true)
    (newState, builder.result())
  }

  private[ceesvee] def splitBytesWithLimit[C[S] <: Iterable[S]](
    bytes: Array[Byte],
    state: State,
    maxLineLength: Int,
    cloneBytes: Boolean,
  )(using f: Factory[Array[Byte], C[Array[Byte]]]): (State, C[Array[Byte]], Boolean) = {
    val builder = f.newBuilder
    var exceeded = false
    val checkedOut = new mutable.Growable[Array[Byte]] {
      override def addOne(line: Array[Byte]): this.type = {
        if (!exceeded) {
          if (line.length > maxLineLength) {
            exceeded = true
          } else {
            val _ = builder.addOne(line)
          }
        }
        this
      }
      override def clear(): Unit = ()
      override def knownSize: Int = -1
    }
    val newState = splitBytesInto(bytes, state, checkedOut, cloneBytes)
    (newState, builder.result(), exceeded)
  }

  private def splitBytesInto(
    bytes: Array[Byte],
    state: State,
    out: mutable.Growable[Array[Byte]],
    cloneBytes: Boolean,
  ): State = {
    var insideQuote = state.insideQuote
    var prevCarriageReturn = state.prevCarriageReturn
    var sliceStart = 0

    val speciesLen = ByteVectorSpecies.length
    val loopBound = ByteVectorSpecies.loopBound(bytes.length)
    val lastLaneBit = 1L << (speciesLen - 1)

    var i = 0
    while (i < loopBound) {
      val vector = ByteVector.fromArray(ByteVectorSpecies, bytes, i)

      val quotesLong = vector.eq(Quote).toLong
      val parity = prefixXor(quotesLong)
      val insideAfter = if (insideQuote) ~parity else parity
      val outsideQuotes = ~(insideAfter | quotesLong)
      insideQuote = insideAfter < 0L

      val crBits = vector.eq(CarriageReturn).toLong & outsideQuotes
      var nlBits = vector.eq(NewLine).toLong & outsideQuotes

      while (nlBits != 0L) {
        val r = java.lang.Long.numberOfTrailingZeros(nlBits)
        nlBits = nlBits & (nlBits - 1L)

        val isPrevCr = (r == 0 && prevCarriageReturn) || (r > 0 && (crBits & (1L << (r - 1))) != 0L)
        val sliceTo = i + r
        emitLine(bytes, sliceStart, sliceTo, isPrevCr, i == 0 && r == 0, state.leftover, out)
        sliceStart = sliceTo + 1
      }

      prevCarriageReturn = (crBits & lastLaneBit) != 0L
      i += speciesLen
    }

    if (i < bytes.length) {
      val m = ByteVectorSpecies.indexInRange(i, bytes.length)
      val vector = ByteVector.fromArray(ByteVectorSpecies, bytes, i, m)

      val quotesLong = vector.eq(Quote).toLong
      val parity = prefixXor(quotesLong)
      val insideAfter = if (insideQuote) ~parity else parity
      val outsideQuotes = ~(insideAfter | quotesLong)
      insideQuote = insideAfter < 0L

      val crBits = vector.eq(CarriageReturn).toLong & outsideQuotes
      var nlBits = vector.eq(NewLine).toLong & outsideQuotes

      while (nlBits != 0L) {
        val r = java.lang.Long.numberOfTrailingZeros(nlBits)
        nlBits = nlBits & (nlBits - 1L)

        val isPrevCr = (r == 0 && prevCarriageReturn) || (r > 0 && (crBits & (1L << (r - 1))) != 0L)
        val sliceTo = i + r
        emitLine(bytes, sliceStart, sliceTo, isPrevCr, i == 0 && r == 0, state.leftover, out)
        sliceStart = sliceTo + 1
      }

      prevCarriageReturn = (crBits & (1L << (bytes.length - i - 1))) != 0L
    }

    val leftover =
      if (sliceStart == 0) {
        if (state.leftover.isEmpty) {
          if (cloneBytes) bytes.clone() else bytes
        } else if (bytes.isEmpty) {
          state.leftover
        } else {
          val dest = Array.ofDim[Byte](state.leftover.length + bytes.length)
          System.arraycopy(state.leftover, 0, dest, 0, state.leftover.length)
          System.arraycopy(bytes, 0, dest, state.leftover.length, bytes.length)
          dest
        }
      } else {
        arraySlice(bytes, sliceStart, bytes.length)
      }

    new State(leftover, insideQuote = insideQuote, prevCarriageReturn = prevCarriageReturn)
  }

  private def emitLine(
    bytes: Array[Byte],
    sliceStart: Int,
    sliceTo: Int,
    isPrevCr: Boolean,
    atChunkStart: Boolean,
    stateLeftover: Array[Byte],
    out: mutable.Growable[Array[Byte]],
  ): Unit = {
    val crFromPreviousChunk = atChunkStart && isPrevCr
    val to = if (isPrevCr && !crFromPreviousChunk) sliceTo - 1 else sliceTo
    val sliceLen = to - sliceStart
    val line =
      if (sliceStart == 0 && stateLeftover.nonEmpty) {
        val leftoverLen = if (crFromPreviousChunk) stateLeftover.length - 1 else stateLeftover.length
        val totalLen = leftoverLen + Math.max(0, sliceLen)
        if (totalLen == 0) {
          Array.emptyByteArray
        } else {
          val dest = Array.ofDim[Byte](totalLen)
          if (leftoverLen > 0) System.arraycopy(stateLeftover, 0, dest, 0, leftoverLen)
          if (sliceLen > 0) System.arraycopy(bytes, sliceStart, dest, leftoverLen, sliceLen)
          dest
        }
      } else {
        arraySlice(bytes, sliceStart, to)
      }
    val _ = out.addOne(line)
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
    var fieldQuotes = 0
    val delimiter = options.delimiter match {
      case Options.Delimiter.Comma => Comma
      case Options.Delimiter.Tab => Tab
    }

    val speciesLen = ByteVectorSpecies.length
    val loopBound = ByteVectorSpecies.loopBound(bytes.length)

    var i = 0
    while (i < loopBound) {
      val vector = ByteVector.fromArray(ByteVectorSpecies, bytes, i)

      val quotesLong = vector.eq(Quote).toLong
      val parity = prefixXor(quotesLong)
      val insideAfter = if (insideQuote) ~parity else parity
      val outsideQuotes = ~(insideAfter | quotesLong)
      insideQuote = insideAfter < 0L

      var delimBits = vector.eq(delimiter).toLong & outsideQuotes
      var prevMaskEnd = 0

      while (delimBits != 0L) {
        val r = java.lang.Long.numberOfTrailingZeros(delimBits)
        delimBits = delimBits & (delimBits - 1L)

        val quotesInSlice =
          if (quotesLong == 0L) 0
          else java.lang.Long.bitCount(quotesLong & (((1L << r) - 1L) & (-1L << prevMaskEnd)))
        val sliceTo = i + r
        val _ = builder += handleField(bytes, sliceStart, sliceTo, fieldQuotes + quotesInSlice, options)
        sliceStart = sliceTo + 1
        fieldQuotes = 0
        prevMaskEnd = r + 1
      }

      if (quotesLong != 0L && prevMaskEnd < 64) {
        fieldQuotes += java.lang.Long.bitCount(quotesLong & (-1L << prevMaskEnd))
      }

      i += speciesLen
    }

    if (i < bytes.length) {
      val m = ByteVectorSpecies.indexInRange(i, bytes.length)
      val vector = ByteVector.fromArray(ByteVectorSpecies, bytes, i, m)

      val quotesLong = vector.eq(Quote).toLong
      val parity = prefixXor(quotesLong)
      val insideAfter = if (insideQuote) ~parity else parity
      val outsideQuotes = ~(insideAfter | quotesLong)

      var delimBits = vector.eq(delimiter).toLong & outsideQuotes
      var prevMaskEnd = 0

      while (delimBits != 0L) {
        val r = java.lang.Long.numberOfTrailingZeros(delimBits)
        delimBits = delimBits & (delimBits - 1L)

        val quotesInSlice =
          if (quotesLong == 0L) 0
          else java.lang.Long.bitCount(quotesLong & (((1L << r) - 1L) & (-1L << prevMaskEnd)))
        val sliceTo = i + r
        val _ = builder += handleField(bytes, sliceStart, sliceTo, fieldQuotes + quotesInSlice, options)
        sliceStart = sliceTo + 1
        fieldQuotes = 0
        prevMaskEnd = r + 1
      }

      if (quotesLong != 0L && prevMaskEnd < 64) {
        fieldQuotes += java.lang.Long.bitCount(quotesLong & (-1L << prevMaskEnd))
      }
    }

    val _ = builder += handleField(bytes, sliceStart, bytes.length, fieldQuotes, options)

    builder.result()
  }

  private def handleField(bytes: Array[Byte], from: Int, until: Int, quoteCount: Int, options: Options): String = {
    if (from >= until) {
      ""
    } else {
      var ts = from
      var te = until
      while (ts < te && bytes(ts) >= 0 && Character.isWhitespace(bytes(ts).toInt)) ts += 1
      while (te > ts && bytes(te - 1) >= 0 && Character.isWhitespace(bytes(te - 1).toInt)) te -= 1

      if (ts < te && (bytes(ts) < 0 || bytes(te - 1) < 0)) {
        CsvParser.trimStringAndUnescape(options, new String(bytes, from, until - from, Utf8))
      } else if (quoteCount > 0 && te - ts >= 2 && bytes(ts) == Quote && bytes(te - 1) == Quote) {
        val innerStart = ts + 1
        val innerEnd = te - 1
        if (innerStart == innerEnd) {
          ""
        } else if (quoteCount == 2) {
          new String(bytes, innerStart, innerEnd - innerStart, Utf8)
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

  private def prefixXor(quotes: Long): Long = {
    var parity = quotes
    parity = parity ^ (parity << 1)
    parity = parity ^ (parity << 2)
    parity = parity ^ (parity << 4)
    parity = parity ^ (parity << 8)
    parity = parity ^ (parity << 16)
    parity = parity ^ (parity << 32)
    parity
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
