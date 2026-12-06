package ceesvee

import zio.Chunk
import zio.ZIO
import zio.test.Assertion
import zio.test.ZIOSpecDefault
import zio.test.assert
import zio.test.assertTrue

import java.nio.charset.StandardCharsets
import scala.util.Try

object CsvParserVectorSpec extends ZIOSpecDefault
  with CsvParserParserSuite
  with CsvSplitStringsSuite[CsvParserVector.State]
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
    ),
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

  override protected def splitStrings(strings: List[String], state: CsvParserVector.State) = {
    strings.foldLeft((state, List.empty[String])) { case ((s, acc), str) =>
      val (nextState, lines) = CsvParserVector.splitBytes[List](str.getBytes(charset), s)
      (nextState, acc ++ lines.map(new String(_, charset)))
    }
  }

  override protected def initialState = CsvParserVector.State.initial
  override protected def stateLeftover(s: CsvParserVector.State) = new String(s.leftover, charset)
}
