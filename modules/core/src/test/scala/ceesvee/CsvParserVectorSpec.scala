package ceesvee

import zio.Chunk
import zio.ZIO
import zio.test.Assertion
import zio.test.ZIOSpecDefault
import zio.test.assert
import zio.test.assertTrue

import java.nio.charset.StandardCharsets
import scala.util.Try

private final case class VectorLineSplitterState(chunks: List[String], leftover: String)

object CsvParserVectorSpec extends ZIOSpecDefault
  with CsvParserParserSuite
  with CsvSplitStringsSuite[VectorLineSplitterState]
  with CsvParserLineSuite {

  private val charset = StandardCharsets.UTF_8

  private val parserIteratorSuite = suite("parse iterator")(
    test("next throws when exhausted") {
      val it = CsvParserVector.parse[List](Iterator("a,b\n".getBytes(charset)), CsvParser.Options.Defaults)
      val _ = it.next()
      assert(it.next())(Assertion.throwsA[NoSuchElementException])
    },
    test("hasNext does not pull next chunk when leftover is buffered") {
      var pulled = 0
      val chunks = new Iterator[Array[Byte]] {
        override def hasNext = pulled < 2
        override def next() = {
          pulled += 1
          if (pulled == 1) "a,b\nc,d".getBytes(charset) else throw new AssertionError("pulled second chunk")
        }
      }
      val it = CsvParserVector.parse[List](chunks, CsvParser.Options.Defaults)
      assertTrue(it.hasNext) &&
      assertTrue(it.next() == List("a", "b")) &&
      assertTrue(it.hasNext) &&
      assertTrue(pulled == 1)
    },
    suite("empty chunks")(
      test("ignored") {
        val input = Iterator(Array.emptyByteArray, "a,b\n".getBytes(charset), Array.emptyByteArray)
        val it = CsvParserVector.parse[List](input, CsvParser.Options.Defaults)

        assertTrue(it.toList == List(List("a", "b")))
      },
      test("only empty chunks") {
        val it = CsvParserVector.parse[List](Iterator(Array.emptyByteArray), CsvParser.Options.Defaults)

        assertTrue(!it.hasNext) &&
        assertTrue(it.toList == Nil)
      },
      test("after complete line") {
        val it =
          CsvParserVector.parse[List](Iterator("a,b\n".getBytes(charset), Array.emptyByteArray), CsvParser.Options.Defaults)

        assertTrue(it.hasNext) &&
        assertTrue(it.next() == List("a", "b")) &&
        assertTrue(!it.hasNext)
      },
      test("after unterminated line") {
        val it =
          CsvParserVector.parse[List](Iterator("a,b".getBytes(charset), Array.emptyByteArray), CsvParser.Options.Defaults)

        assertTrue(it.toList == List(List("a", "b")))
      },
    ),
    suite("maximum line length")(
      test("oversized terminated line in same chunk exhausts iterator") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val it =
          CsvParserVector.parse[List](Iterator("a,b\nabcd\ne,f".getBytes(charset), "g,h".getBytes(charset)), options)
        assertTrue(it.hasNext) &&
        assertTrue(Try(it.next()).failed.toOption.contains(CsvParser.Error.LineTooLong(3))) &&
        assertTrue(!it.hasNext) &&
        assert(it.next())(Assertion.throwsA[NoSuchElementException])
      },
      test("oversized leftover fails without pulling next chunk") {
        var pulled = 0
        val chunks = new Iterator[Array[Byte]] {
          override def hasNext = pulled < 2
          override def next() = {
            pulled += 1
            if (pulled == 1) "a,b\nabcd".getBytes(charset) else throw new AssertionError("pulled second chunk")
          }
        }
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val it = CsvParserVector.parse[List](chunks, options)
        assertTrue(it.hasNext) &&
        assertTrue(Try(it.next()).failed.toOption.contains(CsvParser.Error.LineTooLong(3))) &&
        assertTrue(!it.hasNext) &&
        assertTrue(pulled == 1)
      },
      test("oversized leftover with skipBlankRows fails without pulling next chunk") {
        var pulled = 0
        val chunks = new Iterator[Array[Byte]] {
          override def hasNext = pulled < 2
          override def next() = {
            pulled += 1
            if (pulled == 1) "a,b\n\nabcd".getBytes(charset) else throw new AssertionError("pulled second chunk")
          }
        }
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3, skipBlankRows = true)
        val it = CsvParserVector.parse[List](chunks, options)
        assertTrue(Try(it.next()).failed.toOption.contains(CsvParser.Error.LineTooLong(3))) &&
        assertTrue(!it.hasNext) &&
        assertTrue(pulled == 1)
      },
      test("oversized single-chunk leftover fails without pulling next chunk") {
        var pulled = 0
        val chunks = new Iterator[Array[Byte]] {
          override def hasNext = pulled < 2
          override def next() = {
            pulled += 1
            if (pulled == 1) "abcd".getBytes(charset) else throw new AssertionError("pulled second chunk")
          }
        }
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val it = CsvParserVector.parse[List](chunks, options)
        assertTrue(Try(it.next()).failed.toOption.contains(CsvParser.Error.LineTooLong(3))) &&
        assertTrue(!it.hasNext) &&
        assertTrue(pulled == 1)
      },
      test("long line in 1-byte chunks with raised maximumLineLength") {
        val lineLength = 200_000
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = lineLength)
        val byteA = "a".getBytes(charset)
        val chunks = Iterator.fill(lineLength)(byteA) ++ Iterator("\n".getBytes(charset), "b".getBytes(charset))
        val result = CsvParserVector.parse[List](chunks, options).toList
        val (splitState, splitLines) = splitStrings(List.fill(lineLength)("a") :+ "\n", initialState)
        assertTrue(
          result == List(List("a" * lineLength), List("b")),
          splitLines == List("a" * lineLength),
          splitState.leftover == "",
        )
      },
    ),
  )

  private val lineSplitterSuite = suite("LineSplitter")(
    test("stops early on multi-chunk exceeding limit") {
      var pulled = 0
      val chunks = new Iterable[Array[Byte]] {
        override def iterator = Iterator.fill(1000) {
          pulled += 1
          if (pulled <= 2) "ab".getBytes(charset) else throw new AssertionError("pulled past limit")
        }
      }
      val result = new CsvParserVector.LineSplitter(3L).splitAll[List](chunks)
      assertTrue(result.isEmpty, pulled == 2)
    },
    test("stops early on oversized terminated line in multi-chunk") {
      var pulled = 0
      val chunks = new Iterable[Array[Byte]] {
        override def iterator = Iterator.fill(1000) {
          pulled += 1
          if (pulled == 1) "a,b\nabcd\ne,f\n".getBytes(charset) else throw new AssertionError("pulled past oversized line")
        }
      }
      val result = new CsvParserVector.LineSplitter(3L).splitAll[List](chunks)
      assertTrue(result.isEmpty, pulled == 1)
    },
    test("returns None for oversized leftover, line, or subsequent calls after overflow") {
      val r1 = new CsvParserVector.LineSplitter(3L).splitAll[List](List("ab".getBytes(charset), "cd".getBytes(charset)))
      val r2 = new CsvParserVector.LineSplitter(3L).splitAll[List](List(("a,b\n" + "x" * 1000).getBytes(charset)))
      val overflowed = new CsvParserVector.LineSplitter(3L)
      val _ = overflowed.splitAll[List](List("abcd".getBytes(charset)))
      val r3 = overflowed.splitAll[List](List.empty[Array[Byte]])
      val r4 = overflowed.splitChunk[List](Array.emptyByteArray)
      val r5 = new CsvParserVector.LineSplitter(3L).splitAll[List](List("a,b\nabcd\ne,f\n".getBytes(charset)))
      assertTrue(r1.isEmpty, r2.isEmpty, r3.isEmpty, r4.isEmpty, r5.isEmpty)
    },
  )

  private val vectorBoundariesSuite = suite("vector boundaries")(
    test("CRLF at exact maximum line length") {
      val line31 = "a" * 31
      val line63 = "b" * 63
      val r31 =
        CsvParserVector.parse[List](Iterator((line31 + "\r\n").getBytes(charset)), CsvParser.Options.Defaults.copy(maximumLineLength = 31)).toList
      val r63 =
        CsvParserVector.parse[List](Iterator((line63 + "\r\n").getBytes(charset)), CsvParser.Options.Defaults.copy(maximumLineLength = 63)).toList
      val over31 =
        Try(
          CsvParserVector
            .parse[List](Iterator((line31 + "\r\r\n").getBytes(charset)), CsvParser.Options.Defaults.copy(maximumLineLength = 31))
            .toList,
        ).failed.toOption
      val over63 =
        Try(
          CsvParserVector
            .parse[List](Iterator((line63 + "\r\r\n").getBytes(charset)), CsvParser.Options.Defaults.copy(maximumLineLength = 63))
            .toList,
        ).failed.toOption
      assertTrue(
        r31 == List(List(line31)),
        r63 == List(List(line63)),
        over31.contains(CsvParser.Error.LineTooLong(31)),
        over63.contains(CsvParser.Error.LineTooLong(63)),
      )
    },
    suite("CRLF within single chunk")(
      List(16, 32, 64).map { boundary =>
        test(s"boundary $boundary") {
          val line1 = "x" * (boundary - 1)
          val input1 = s"$line1\r\ntail".getBytes(charset)
          val emptyLinePrefix = "y" * (boundary - 2)
          val input2 = s"$emptyLinePrefix\n\r\ntail".getBytes(charset)
          val result1 = CsvParserVector.parse[List](Iterator(input1), CsvParser.Options.Defaults).toList
          val result2 = CsvParserVector.parse[List](Iterator(input2), CsvParser.Options.Defaults).toList
          assertTrue(
            result1 == List(List(line1), List("tail")),
            result2 == List(List(emptyLinePrefix), List(""), List("tail")),
          )
        }
      },
    ),
  )

  private val utf8Suite = suite("UTF-8")(
    suite("multi-byte split across chunks")(
      (1 to 7).map { chunkSize =>
        test(s"chunk size $chunkSize") {
          val csv = "a,€,\u2003café\u3000\n\"€\ncafé\",b"
          val bytes = csv.getBytes(charset)
          val result = CsvParserVector.parse[List](bytes.grouped(chunkSize), CsvParser.Options.Defaults).toList
          val expected = List(List("a", "€", "café"), List("€\ncafé", "b"))
          assertTrue(result == expected)
        }
      },
    ),
    test("non-ASCII lines with skipBlankRows and commentPrefix") {
      val opts = CsvParser.Options.Defaults.copy(skipBlankRows = true, commentPrefix = Some("#"))
      val input = "a,café\n\u2003\u3000\n\u2003#comment\n#café\n# \u2003\nend,ok".getBytes(charset)
      val optsSpacePrefix = CsvParser.Options.Defaults.copy(skipBlankRows = true, commentPrefix = Some("# "))
      assertTrue(
        CsvParserVector.parse[List](Iterator(input), opts).toList == List(List("a", "café"), List("end", "ok")),
        CsvParserVector.parse[List](Iterator("# \u2003\na,b".getBytes(charset)), optsSpacePrefix).toList ==
          List(List("#"), List("a", "b")),
      )
    },
  )

  override val spec = suite("CsvParserVector")(
    parserSuite,
    splitStringsSuite,
    lineSplitterSuite,
    parseLineSuite,
    parserIteratorSuite,
    vectorBoundariesSuite,
    utf8Suite,
  )

  override protected def parse(lines: Iterable[String], options: CsvParser.Options) = {
    val input = lines.mkString("\n").grouped(8192).map(_.getBytes(charset))
    val result = CsvParserVector.parse[List](input, options)
    ZIO.attempt(Chunk.fromIterator(result)).refineOrDie { case e: CsvParser.Error => e }
  }

  override protected def parseChunks(chunks: Iterable[String], options: CsvParser.Options) = {
    val result = CsvParserVector.parse[List](chunks.iterator.map(_.getBytes(charset)), options)
    ZIO.attempt(Chunk.fromIterator(result)).refineOrDie { case e: CsvParser.Error => e }
  }

  override protected def parseLine(line: String, options: CsvParser.Options) = {
    CsvParserVector.parseLine[List](line.getBytes(charset), options)
  }

  override protected def splitStrings(strings: List[String], state: VectorLineSplitterState) = {
    val splitter = new CsvParserVector.LineSplitter(Long.MaxValue)
    if (state.chunks.nonEmpty) {
      val _ = splitter.splitAll[List](state.chunks.iterator.map(_.getBytes(charset)))
    }
    val lines = splitter
      .splitAll[List](strings.iterator.map(_.getBytes(charset)))
      .getOrElse(throw new AssertionError("unexpected LineTooLong"))
      .map(new String(_, charset))
    (VectorLineSplitterState(state.chunks ++ strings, new String(splitter.finish(), charset)), lines)
  }

  override protected def initialState = VectorLineSplitterState(Nil, "")
  override protected def stateLeftover(s: VectorLineSplitterState) = s.leftover
}
