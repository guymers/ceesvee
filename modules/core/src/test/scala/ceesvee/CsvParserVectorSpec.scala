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
      test("LineSplitter aborts without collecting subsequent lines after oversized line") {
        var added = 0
        val countingFactory = new scala.collection.Factory[Array[Byte], List[Array[Byte]]] {
          override def fromSpecific(it: IterableOnce[Array[Byte]]) = it.iterator.toList
          override def newBuilder = new scala.collection.mutable.Builder[Array[Byte], List[Array[Byte]]] {
            private val buf = List.newBuilder[Array[Byte]]
            override def addOne(elem: Array[Byte]) = {
              added += 1
              val _ = buf.addOne(elem)
              this
            }
            override def clear() = buf.clear()
            override def result() = buf.result()
          }
        }

        val input = ("a,b\nabcd\n" + ("x\n" * 1000)).getBytes(charset)
        val result = new CsvParserVector.LineSplitter(3).splitChunk[List](input)(using countingFactory)
        assertTrue(result.isEmpty, added == 1)
      },
      test("LineSplitter returns None for oversized leftover, line, or subsequent calls after overflow") {
        val acrossChunks = new CsvParserVector.LineSplitter(3)
        val r1First = acrossChunks.splitChunk[List]("ab".getBytes(charset))
        val r1Second = acrossChunks.splitChunk[List]("cd".getBytes(charset))
        val r2 = new CsvParserVector.LineSplitter(3).splitChunk[List](("a" * 1024).getBytes(charset))
        val overflowed = new CsvParserVector.LineSplitter(3)
        val _ = overflowed.splitChunk[List]("abcd".getBytes(charset))
        val r3 = overflowed.splitChunk[List](Array.emptyByteArray)
        val r4 = new CsvParserVector.LineSplitter(3).splitChunk[List]("a,b\nabcd\ne,f\n".getBytes(charset))
        assertTrue(r1First.contains(Nil), r1Second.isEmpty, r2.isEmpty, r3.isEmpty, r4.isEmpty)
      },
      test("handles long line split across many 1-byte chunks") {
        val lineLength = 50_000
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = lineLength)
        val singleByte = "a".getBytes(charset)
        val chunks = Iterator.fill(lineLength)(singleByte) ++ Iterator("\n".getBytes(charset), "b".getBytes(charset))
        val result = CsvParserVector.parse[List](chunks, options).toList
        val (splitState, splitLines) = splitStrings(List.fill(lineLength)("a") :+ "\n", initialState)
        assertTrue(
          result == List(List("a" * lineLength), List("b")),
          splitLines == List("a" * lineLength),
          stateLeftover(splitState) == "",
        )
      },
      test("split CRLF across chunks at exact maximumLineLength") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val ok = CsvParserVector.parse[List](Iterator("abc\r".getBytes(charset), "\ndef".getBytes(charset)), options).toList
        val doubleCr = Try(
          CsvParserVector.parse[List](Iterator("abc\r".getBytes(charset), "\r\n".getBytes(charset)), options).toList,
        ).failed.toOption
        val zeroOk = CsvParserVector
          .parse[List](Iterator("\r".getBytes(charset), "\n".getBytes(charset)), options.copy(maximumLineLength = 0))
          .toList
        val zeroFail = Try(
          CsvParserVector
            .parse[List](Iterator("\r".getBytes(charset), "a\n".getBytes(charset)), options.copy(maximumLineLength = 0))
            .toList,
        ).failed.toOption
        assertTrue(
          ok == List(List("abc"), List("def")),
          doubleCr.contains(CsvParser.Error.LineTooLong(3)),
          zeroOk == List(List("")),
          zeroFail.contains(CsvParser.Error.LineTooLong(0)),
        )
      },
      suite("LineSplitter.splitNext resumes across LF, CRLF, split CRLF, and quotes within same vector")(
        (1 to 5).map { maxLines =>
          test(s"maxLines ${maxLines.toString}") {
            val completed = List("a,b", "\"c\nd\"", "e,f", "\"quoted\"")
            val splitter = new CsvParserVector.LineSplitter(100)

            splitter.load("a,b\r".getBytes(charset))
            val firstChunk = splitter.splitNext[List](maxLines).map(_.map(new String(_, charset)))

            splitter.load("\n\"c\nd\"\r\ne,f\n\"quoted\"\nlast".getBytes(charset))
            val batches = List.newBuilder[List[String]]
            while (splitter.hasPending) {
              val batch = splitter
                .splitNext[List](maxLines)
                .getOrElse(throw new AssertionError("unexpected LineTooLong"))
                .map(new String(_, charset))
              val _ = batches.addOne(batch)
            }

            val expectedBatches =
              completed.grouped(maxLines).toList ++ Option.when(completed.length % maxLines == 0)(Nil)

            assertTrue(
              firstChunk.contains(Nil),
              batches.result() == expectedBatches,
              splitter.hasLeftover,
              new String(splitter.finish(), charset) == "last",
            )
          }
        },
      ),
      test("iterator handles single chunk with more than MaxLinesPerChunk lines") {
        val count = CsvParser.MaxLinesPerChunk * 3 + 5
        val input = (0 until count).map(i => s"v${i.toString}").mkString("\n").getBytes(charset)
        val result = CsvParserVector.parse[List](Iterator.single(input), CsvParser.Options.Defaults).toList
        assertTrue(result == (0 until count).map(i => List(s"v${i.toString}")).toList)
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

  override protected def splitStrings(strings: List[String], state: VectorLineSplitterState) = {
    val splitter = new CsvParserVector.LineSplitter(Int.MaxValue)
    val ignored = List.newBuilder[Array[Byte]]
    state.chunks.foreach { s =>
      val _ = splitter.split(s.getBytes(charset), ignored)
    }
    val out = List.newBuilder[Array[Byte]]
    strings.foreach { s =>
      if (!splitter.split(s.getBytes(charset), out)) {
        throw new AssertionError("unexpected LineTooLong")
      }
    }
    val leftover = new String(splitter.finish(), charset)
    (VectorLineSplitterState(state.chunks ++ strings, leftover), out.result().map(new String(_, charset)))
  }

  override protected def initialState = VectorLineSplitterState(Nil, "")
  override protected def stateLeftover(s: VectorLineSplitterState) = s.leftover
}
