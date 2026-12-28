package ceesvee

import zio.Chunk
import zio.ZIO
import zio.test.Assertion
import zio.test.Gen
import zio.test.ZIOSpecDefault
import zio.test.assert
import zio.test.assertTrue
import zio.test.check

import scala.util.Try

private final case class LineSplitterState(chunks: List[String], leftover: String)

object CsvParserSpec extends ZIOSpecDefault
  with CsvParserParserSuite
  with CsvSplitStringsSuite[LineSplitterState]
  with CsvParserLineSuite {

  private val parserIteratorSuite = suite("parse iterator")(
    test("hasNext and next") {
      val lines = List("a,b", "c,d", "e,f")
      val input = lines.mkString("\n").grouped(8192)
      val it = CsvParser.parse[List](input, CsvParser.Options.Defaults)

      assertTrue(it.hasNext) &&
      assertTrue(it.hasNext) && // idempotent
      assertTrue(it.next() == List("a", "b")) &&
      assertTrue(it.hasNext) &&
      assertTrue(it.next() == List("c", "d")) &&
      assertTrue(it.next() == List("e", "f")) &&
      assertTrue(!it.hasNext)
    },
    test("empty input") {
      val it = CsvParser.parse[List](List.empty[String].iterator, CsvParser.Options.Defaults)
      assertTrue(!it.hasNext)
    },
    test("next throws when exhausted") {
      val it = CsvParser.parse[List](List("a,b").iterator, CsvParser.Options.Defaults)
      val _ = it.next()
      assert(it.next())(Assertion.throwsA[NoSuchElementException])
    },
    test("hasNext does not pull next chunk when leftover is buffered") {
      var pulled = 0
      val chunks = new Iterator[String] {
        override def hasNext = pulled < 2
        override def next() = {
          pulled += 1
          if (pulled == 1) "a,b\nc,d" else throw new AssertionError("pulled second chunk")
        }
      }
      val it = CsvParser.parse[List](chunks, CsvParser.Options.Defaults)
      assertTrue(it.hasNext) &&
      assertTrue(it.next() == List("a", "b")) &&
      assertTrue(it.hasNext) &&
      assertTrue(pulled == 1)
    },
    suite("empty chunks")(
      test("ignored") {
        val it = CsvParser.parse[List](Iterator("", "", "a,b\n", "", ""), CsvParser.Options.Defaults)
        assertTrue(it.toList == List(List("a", "b")))
      },
      test("only empty chunks") {
        val it = CsvParser.parse[List](Iterator("", ""), CsvParser.Options.Defaults)
        assertTrue(!it.hasNext) &&
        assertTrue(it.toList == Nil)
      },
      test("after complete line") {
        val it = CsvParser.parse[List](Iterator("a,b\n", ""), CsvParser.Options.Defaults)
        assertTrue(it.hasNext) &&
        assertTrue(it.next() == List("a", "b")) &&
        assertTrue(!it.hasNext)
      },
      test("after unterminated line") {
        val it = CsvParser.parse[List](Iterator("a,b", "", ""), CsvParser.Options.Defaults)
        assertTrue(it.toList == List(List("a", "b")))
      },
    ),
    suite("maximum line length")(
      test("oversized terminated line in same chunk exhausts iterator") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val it = CsvParser.parse[List](Iterator("a,b\nabcd\ne,f", "g,h"), options)
        assertTrue(it.hasNext) &&
        assertTrue(Try(it.next()).failed.toOption.contains(CsvParser.Error.LineTooLong(3))) &&
        assertTrue(!it.hasNext) &&
        assert(it.next())(Assertion.throwsA[NoSuchElementException])
      },
      test("oversized leftover fails without pulling next chunk") {
        var pulled = 0
        val chunks = new Iterator[String] {
          override def hasNext = pulled < 2
          override def next() = {
            pulled += 1
            if (pulled == 1) "a,b\nabcd" else throw new AssertionError("pulled second chunk")
          }
        }
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val it = CsvParser.parse[List](chunks, options)
        assertTrue(it.hasNext) &&
        assertTrue(Try(it.next()).failed.toOption.contains(CsvParser.Error.LineTooLong(3))) &&
        assertTrue(!it.hasNext) &&
        assertTrue(pulled == 1)
      },
      test("oversized leftover with skipBlankRows fails without pulling next chunk") {
        var pulled = 0
        val chunks = new Iterator[String] {
          override def hasNext = pulled < 2
          override def next() = {
            pulled += 1
            if (pulled == 1) "a,b\n\nabcd" else throw new AssertionError("pulled second chunk")
          }
        }
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3, skipBlankRows = true)
        val it = CsvParser.parse[List](chunks, options)
        assertTrue(Try(it.next()).failed.toOption.contains(CsvParser.Error.LineTooLong(3))) &&
        assertTrue(!it.hasNext) &&
        assertTrue(pulled == 1)
      },
      test("oversized single-chunk leftover fails without pulling next chunk") {
        var pulled = 0
        val chunks = new Iterator[String] {
          override def hasNext = pulled < 2
          override def next() = {
            pulled += 1
            if (pulled == 1) "abcd" else throw new AssertionError("pulled second chunk")
          }
        }
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val it = CsvParser.parse[List](chunks, options)
        assertTrue(Try(it.next()).failed.toOption.contains(CsvParser.Error.LineTooLong(3))) &&
        assertTrue(!it.hasNext) &&
        assertTrue(pulled == 1)
      },
      test("long line in 1-character chunks with raised maximumLineLength") {
        val lineLength = 200_000
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = lineLength)
        val chunks = Iterator.fill(lineLength)("a") ++ Iterator("\n", "b")
        val result = CsvParser.parse[List](chunks, options).toList
        val (splitState, splitLines) = splitStrings(List.fill(lineLength)("a") :+ "\n", initialState)
        assertTrue(
          result == List(List("a" * lineLength), List("b")),
          splitLines == List("a" * lineLength),
          splitState.leftover == "",
        )
      },
    ),
  )

  private val optionsSuite = suite("options")(
    test("rejects negative maximumLineLength") {
      assert(CsvParser.Options.Defaults.copy(maximumLineLength = -1))(Assertion.throwsA[IllegalArgumentException])
    },
    test("rejects commentPrefix starting with double quote") {
      assert(CsvParser.Options.Defaults.copy(commentPrefix = Some("\"")))(Assertion.throwsA[IllegalArgumentException]) &&
      assert(CsvParser.Options.Defaults.copy(commentPrefix = Some("\"comment")))(Assertion.throwsA[IllegalArgumentException])
    },
    test("rejects commentPrefix containing line breaks") {
      assert(CsvParser.Options.Defaults.copy(commentPrefix = Some("#\n")))(Assertion.throwsA[IllegalArgumentException]) &&
      assert(CsvParser.Options.Defaults.copy(commentPrefix = Some("#\r")))(Assertion.throwsA[IllegalArgumentException])
    },
    test("rejects commentPrefix starting with whitespace when trim removes leading whitespace") {
      val commaTrimTrue = CsvParser.Options.Defaults.copy(trim = CsvParser.Options.Trim.True)
      val commaTrimStart = CsvParser.Options.Defaults.copy(trim = CsvParser.Options.Trim.Start)
      val tabTrimTrue =
        CsvParser.Options.Defaults.copy(trim = CsvParser.Options.Trim.True, delimiter = CsvParser.Options.Delimiter.Tab)

      assert(commaTrimTrue.copy(commentPrefix = Some(" #")))(Assertion.throwsA[IllegalArgumentException]) &&
      assert(commaTrimTrue.copy(commentPrefix = Some("\t#")))(Assertion.throwsA[IllegalArgumentException]) &&
      assert(commaTrimTrue.copy(commentPrefix = Some("\u2003#")))(Assertion.throwsA[IllegalArgumentException]) &&
      assert(commaTrimStart.copy(commentPrefix = Some(" #")))(Assertion.throwsA[IllegalArgumentException]) &&
      assert(tabTrimTrue.copy(commentPrefix = Some(" #")))(Assertion.throwsA[IllegalArgumentException])
    },
    test("allows commentPrefix starting with whitespace when leading whitespace is preserved") {
      val commaTrimFalse = CsvParser.Options.Defaults.copy(trim = CsvParser.Options.Trim.False, commentPrefix = Some(" #"))
      val commaTrimEnd = CsvParser.Options.Defaults.copy(trim = CsvParser.Options.Trim.End, commentPrefix = Some(" #"))
      val tabTrimTrue = CsvParser.Options.Defaults.copy(
        trim = CsvParser.Options.Trim.True,
        delimiter = CsvParser.Options.Delimiter.Tab,
        commentPrefix = Some("\t#"),
      )

      assertTrue(
        commaTrimFalse.commentPrefix.contains(" #"),
        commaTrimEnd.commentPrefix.contains(" #"),
        tabTrimTrue.commentPrefix.contains("\t#"),
      )
    },
  )

  private val lineSplitterSuite = suite("LineSplitter")(
    test("stops early on multi-string chunk exceeding limit") {
      var pulled = 0
      val strings = new Iterable[String] {
        override def iterator = Iterator.fill(1000) {
          pulled += 1
          if (pulled <= 2) "ab" else throw new AssertionError("pulled past limit")
        }
      }
      val result = new CsvParser.LineSplitter(3L).splitAll[List](strings)
      assertTrue(result.isEmpty, pulled == 2)
    },
    test("stops early on oversized terminated line in multi-string chunk") {
      var pulled = 0
      val strings = new Iterable[String] {
        override def iterator = Iterator.fill(1000) {
          pulled += 1
          if (pulled == 1) "a,b\nabcd\ne,f\n" else throw new AssertionError("pulled past oversized line")
        }
      }
      val result = new CsvParser.LineSplitter(3L).splitAll[List](strings)
      assertTrue(result.isEmpty, pulled == 1)
    },
    test("returns None for oversized leftover, line, or subsequent calls after overflow") {
      val r1 = new CsvParser.LineSplitter(3L).splitAll[List](List("ab", "cd"))
      val r2 = new CsvParser.LineSplitter(3L).splitAll[List](List("a,b\n" + "x" * 1000))
      val overflowed = new CsvParser.LineSplitter(3L)
      val _ = overflowed.splitAll[List](List("abcd"))
      val r3 = overflowed.splitAll[List](List.empty[String])
      val r4 = new CsvParser.LineSplitter(3L).splitAll[List](List("a,b\nabcd\ne,f\n"))
      assertTrue(r1.isEmpty, r2.isEmpty, r3.isEmpty, r4.isEmpty)
    },
    suite("splitNext resumes across LF, CRLF, split CRLF, and quoted multiline lines")(
      (1 to 5).map { maxLines =>
        test(s"maxLines ${maxLines.toString}") {
          val chunks = List("a,b\r", "\n\"c\nd\"\r\ne,f\ng,h\nlast")
          val completed = List("a,b", "\"c\nd\"", "e,f", "g,h")
          val splitter = new CsvParser.LineSplitter(100L)
          val batches = List.newBuilder[List[String]]
          val it = chunks.iterator
          while (splitter.hasPending || it.hasNext) {
            val batch = splitter.splitNext[List](it, maxLines).getOrElse(throw new AssertionError("unexpected LineTooLong"))
            val _ = batches.addOne(batch)
          }

          val expectedBatches =
            completed.grouped(maxLines).toList ++ Option.when(completed.length % maxLines == 0)(Nil)

          assertTrue(
            batches.result() == expectedBatches,
            splitter.hasLeftover,
            splitter.finish() == "last",
          )
        }
      },
    ),
    test("iterator handles single chunk with more than MaxLinesPerChunk lines") {
      val count = CsvParser.MaxLinesPerChunk * 3 + 5
      val input = (0 until count).map(i => s"v${i.toString}").mkString("\n")
      val result = CsvParser.parse[List](Iterator.single(input), CsvParser.Options.Defaults).toList
      assertTrue(result == (0 until count).map(i => List(s"v${i.toString}")).toList)
    },
  )

  override val spec = suite("CsvParser")(
    optionsSuite,
    parserSuite,
    splitStringsSuite,
    lineSplitterSuite,
    parseLineSuite,
    parserIteratorSuite,
  )

  override protected def parse(lines: Iterable[String], options: CsvParser.Options) = {
    val input = lines.mkString("\n").grouped(8192)
    val result = CsvParser.parse[List](input, options)
    ZIO.attempt(Chunk.fromIterator(result)).refineOrDie { case e: CsvParser.Error => e }
  }

  override protected def parseChunks(chunks: Iterable[String], options: CsvParser.Options) = {
    val result = CsvParser.parse[List](chunks.iterator, options)
    ZIO.attempt(Chunk.fromIterator(result)).refineOrDie { case e: CsvParser.Error => e }
  }

  override protected def parseLine(line: String, options: CsvParser.Options) = {
    CsvParser.parseLine[List](line, options)
  }

  override protected def splitStrings(strings: List[String], state: LineSplitterState) = {
    val splitter = new CsvParser.LineSplitter(Long.MaxValue)
    if (state.chunks.nonEmpty) {
      val _ = splitter.splitAll[List](state.chunks)
    }
    val lines = splitter.splitAll[List](strings).getOrElse(throw new AssertionError("unexpected LineTooLong"))
    (LineSplitterState(state.chunks ++ strings, splitter.finish()), lines)
  }

  override protected def initialState = LineSplitterState(Nil, "")
  override protected def stateLeftover(s: LineSplitterState) = s.leftover
}

trait CsvParserParserSuite { self: ZIOSpecDefault =>

  protected def parse(
    lines: Iterable[String],
    options: CsvParser.Options,
  ): ZIO[Any, CsvParser.Error, Chunk[List[String]]]

  protected def parseChunks(
    chunks: Iterable[String],
    options: CsvParser.Options,
  ): ZIO[Any, CsvParser.Error, Chunk[List[String]]]

  protected def parserSuite = suite("parser")(
    test("multiple rows") {
      def line(i: Int) = List("basic string", " \"quoted \nstring\" ", i.toString, "456.789", "true").mkString(",")

      val lines = (1 to 10).map(line(_))
      parse(lines, CsvParser.Options.Defaults).map { result =>
        assertTrue(result.length == 10)
      }
    },
    test("empty input") {
      parse(List.empty[String], CsvParser.Options.Defaults).map { result =>
        assertTrue(result == Chunk.empty)
      }
    },
    test("single field without delimiter") {
      parse(List("hello"), CsvParser.Options.Defaults).map { result =>
        assertTrue(result == Chunk(List("hello")))
      }
    },
    suite("malformed input")(
      test("retains unterminated quote at EOF") {
        parse(List("a,\"b,c"), CsvParser.Options.Defaults).map { result =>
          assertTrue(result == Chunk(List("a", "\"b,c")))
        }
      },
    ),
    suite("maximum line length")(
      test("oversized terminated line") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        parse(List("abcd", "ok"), options).either.map { result =>
          assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
        }
      },
      test("oversized leftover") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        parse(List("abcd"), options).either.map { result =>
          assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
        }
      },
      test("CRLF split across chunks at limit") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        parseChunks(List("abc\r", "\ndef"), options).map { result =>
          assertTrue(result == Chunk(List("abc"), List("def")))
        }
      },
      test("trailing CR at EOF counts toward limit") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        parseChunks(List("abc\r"), options).either.map { result =>
          assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
        }
      },
      test("CR followed by non-LF counts toward limit") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        parseChunks(List("abc\r", "d"), options).either.map { result =>
          assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
        }
      },
      test("CR inside quotes counts toward limit") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        parseChunks(List("\"ab\r", "\n\""), options).either.map { result =>
          assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
        }
      },
      test("zero limit allows only empty lines") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 0)
        for {
          emptyLine <- parseChunks(List("\n"), options)
          singleCrLf <- parseChunks(List("\r\n"), options)
          splitCrLf <- parseChunks(List("\r", "\n"), options)
          trailingCr <- parseChunks(List("\r"), options).either
          nonEmpty <- parseChunks(List("a"), options).either
        } yield {
          assertTrue(
            emptyLine == Chunk(List("")),
            singleCrLf == Chunk(List("")),
            splitCrLf == Chunk(List("")),
            trailingCr == Left(CsvParser.Error.LineTooLong(0)),
            nonEmpty == Left(CsvParser.Error.LineTooLong(0)),
          )
        }
      },
      test("CRLF split across many tiny chunks at exact limit") {
        for {
          r63 <- parseChunks(
            List.fill(63)("a") ++ List("\r", "\n", "b"),
            CsvParser.Options.Defaults.copy(maximumLineLength = 63),
          )
          r64 <- parseChunks(
            List.fill(64)("a") ++ List("\r", "\n", "b"),
            CsvParser.Options.Defaults.copy(maximumLineLength = 64),
          )
          eof63 <- parseChunks(
            List.fill(63)("a") ++ List("\r"),
            CsvParser.Options.Defaults.copy(maximumLineLength = 63),
          ).either
          mixed <- parseChunks(
            List("x" * 130) ++ List.fill(70)("y") ++ List("z" * 130, "\r", "\n") ++ List.fill(70)("w"),
            CsvParser.Options.Defaults.copy(maximumLineLength = 330),
          )
          quoted <- parseChunks(
            List("\"") ++ List.fill(65)("q") ++ List("\n") ++ List.fill(65)("r") ++ List("\"\n", "end"),
            CsvParser.Options.Defaults.copy(maximumLineLength = 133),
          )
        } yield {
          assertTrue(
            r63 == Chunk(List("a" * 63), List("b")),
            r64 == Chunk(List("a" * 64), List("b")),
            eof63 == Left(CsvParser.Error.LineTooLong(63)),
            mixed == Chunk(List("x" * 130 + "y" * 70 + "z" * 130), List("w" * 70)),
            quoted == Chunk(List("q" * 65 + "\n" + "r" * 65), List("end")),
          )
        }
      },
    ),
    suite("comment prefix")({
      val lines = List(
        "a,b,c",
        "#a,b,c",
        "#",
        " #",
        "d,e,f",
      )

      test("disabled when None") {
        val opts = CsvParser.Options.Defaults.copy(commentPrefix = None, trim = CsvParser.Options.Trim.False)
        parse(lines, opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b", "c"),
            List("#a", "b", "c"),
            List("#"),
            List(" #"),
            List("d", "e", "f"),
          ))
        }
      } ::
      test("skips matching lines") {
        val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some("#"))
        parse(lines, opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b", "c"),
            List("d", "e", "f"),
          ))
        }
      } ::
      test("retains quoted prefix") {
        val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some("#"))
        parse(List("""a,b,c""", """"#",value""", """#ignored"""), opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b", "c"),
            List("#", "value"),
          ))
        }
      } ::
      test("multi-character prefix") {
        val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some("//"))
        parse(List("a,b,c", "//ignored", "#not-a-comment", "d,e,f"), opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b", "c"),
            List("#not-a-comment"),
            List("d", "e", "f"),
          ))
        }
      } ::
      test("empty prefix disables comments") {
        val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some(""))
        parse(List("#not-a-comment"), opts).map { result =>
          assertTrue(result == Chunk(List("#not-a-comment")))
        }
      } ::
      suite("with trim")(
        test("true skips indented comments") {
          val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some("#"), trim = CsvParser.Options.Trim.True)
          parse(List("a,b", "  # comment", "c,d"), opts).map { result =>
            assertTrue(result == Chunk(
              List("a", "b"),
              List("c", "d"),
            ))
          }
        },
        test("false retains indented comments") {
          val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some("#"), trim = CsvParser.Options.Trim.False)
          parse(List("a,b", "  # comment", "c,d"), opts).map { result =>
            assertTrue(result == Chunk(
              List("a", "b"),
              List("  # comment"),
              List("c", "d"),
            ))
          }
        },
        test("start skips indented comments") {
          val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some("#"), trim = CsvParser.Options.Trim.Start)
          parse(List("a,b", "  # comment", "c,d"), opts).map { result =>
            assertTrue(result == Chunk(
              List("a", "b"),
              List("c", "d"),
            ))
          }
        },
        test("end retains indented comments") {
          val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some("#"), trim = CsvParser.Options.Trim.End)
          parse(List("a,b", "  # comment  ", "c,d"), opts).map { result =>
            assertTrue(result == Chunk(
              List("a", "b"),
              List("  # comment"),
              List("c", "d"),
            ))
          }
        },
        test("tab delimiter retains rows with empty first field before comment prefix") {
          val base = CsvParser.Options.Defaults.copy(
            commentPrefix = Some("#"),
            delimiter = CsvParser.Options.Delimiter.Tab,
          )
          val input = List("a\tb", "#comment", "  #indented", "\t#value", " \t#spaced", "c\td")
          for {
            trimTrue <- parse(input, base.copy(trim = CsvParser.Options.Trim.True))
            trimStart <- parse(input, base.copy(trim = CsvParser.Options.Trim.Start))
            trimEnd <- parse(input, base.copy(trim = CsvParser.Options.Trim.End))
            trimFalse <- parse(input, base.copy(trim = CsvParser.Options.Trim.False))
          } yield {
            assertTrue(
              trimTrue == Chunk(
                List("a", "b"),
                List("", "#value"),
                List("", "#spaced"),
                List("c", "d"),
              ),
              trimStart == Chunk(
                List("a", "b"),
                List("", "#value"),
                List("", "#spaced"),
                List("c", "d"),
              ),
              trimEnd == Chunk(
                List("a", "b"),
                List("  #indented"),
                List("", "#value"),
                List("", "#spaced"),
                List("c", "d"),
              ),
              trimFalse == Chunk(
                List("a", "b"),
                List("  #indented"),
                List("", "#value"),
                List(" ", "#spaced"),
                List("c", "d"),
              ),
            )
          }
        },
      ) :: Nil
    }),
    suite("skip blank rows")({
      val lines = List(
        "a,b,c",
        "",
        " ",
        "d,e,f",
      )

      test("true") {
        val opts = CsvParser.Options.Defaults.copy(skipBlankRows = true)
        parse(lines, opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b", "c"),
            List("d", "e", "f"),
          ))
        }
      } ::
      test("false") {
        val opts = CsvParser.Options.Defaults.copy(skipBlankRows = false)
        parse(lines, opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b", "c"),
            List(""),
            List(""),
            List("d", "e", "f"),
          ))
        }
      } ::
      test("retains row with blank first field") {
        val opts = CsvParser.Options.Defaults.copy(skipBlankRows = true)
        parse(List("a,b,c", ",value", "", "d,e,f"), opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b", "c"),
            List("", "value"),
            List("d", "e", "f"),
          ))
        }
      } ::
      test("retains quoted empty and delimiter-only rows") {
        val opts = CsvParser.Options.Defaults.copy(skipBlankRows = true)
        parse(List("\"\"", ","), opts).map { result =>
          assertTrue(result == Chunk(
            List(""),
            List("", ""),
          ))
        }
      } ::
      suite("with trim")(
        test("false retains whitespace-only rows") {
          val opts = CsvParser.Options.Defaults.copy(skipBlankRows = true, trim = CsvParser.Options.Trim.False)
          parse(List(" \t "), opts).map { result =>
            assertTrue(result == Chunk(List(" \t ")))
          }
        },
        test("start and end skip whitespace-only rows") {
          val start = CsvParser.Options.Defaults.copy(skipBlankRows = true, trim = CsvParser.Options.Trim.Start)
          val end = CsvParser.Options.Defaults.copy(skipBlankRows = true, trim = CsvParser.Options.Trim.End)
          for {
            startResult <- parse(List(" \t "), start)
            endResult <- parse(List(" \t "), end)
          } yield {
            assertTrue(
              startResult == Chunk.empty,
              endResult == Chunk.empty,
            )
          }
        },
        test("tab delimiter retains tab-only rows and skips non-tab blank rows") {
          val base = CsvParser.Options.Defaults.copy(
            skipBlankRows = true,
            delimiter = CsvParser.Options.Delimiter.Tab,
          )
          val input = List("", " ", "\u2003", "\t", "\t\t", " \t ")
          for {
            trimTrue <- parse(input, base.copy(trim = CsvParser.Options.Trim.True))
            trimStart <- parse(input, base.copy(trim = CsvParser.Options.Trim.Start))
            trimEnd <- parse(input, base.copy(trim = CsvParser.Options.Trim.End))
            trimFalse <- parse(input, base.copy(trim = CsvParser.Options.Trim.False))
          } yield {
            assertTrue(
              trimTrue == Chunk(List("", ""), List("", "", ""), List("", "")),
              trimStart == Chunk(List("", ""), List("", "", ""), List("", "")),
              trimEnd == Chunk(List("", ""), List("", "", ""), List("", "")),
              trimFalse == Chunk(List(" "), List("\u2003"), List("", ""), List("", "", ""), List(" ", " ")),
            )
          }
        },
      ) :: Nil
    }),
    suite("delimiters")(
      test("trailing delimiter produces empty field") {
        parse(List("a,b,"), CsvParser.Options.Defaults).map { result =>
          assertTrue(result == Chunk(List("a", "b", "")))
        }
      },
      test("single delimiter") {
        parse(List(","), CsvParser.Options.Defaults).map { result =>
          assertTrue(result == Chunk(List("", "")))
        }
      },
      test("multiple delimiters") {
        parse(List(",,,,"), CsvParser.Options.Defaults).map { result =>
          assertTrue(result == Chunk(List("", "", "", "", "")))
        }
      },
    ),
  )
}

trait CsvSplitStringsSuite[S] { self: ZIOSpecDefault =>

  protected def splitStrings(strings: List[String], state: S): (S, List[String])

  protected def initialState: S
  protected def stateLeftover(s: S): String

  protected def splitStringsSuite = {
    suite("split strings")(
      test("arbitrary chunk sizes") {
        val csv = "a,\"b\nc\",\"d\"\"e\"\r\nf,g\nlast,row"
        check(Gen.int(1, csv.length)) { chunkSize =>
          val (state, lines) = splitStrings(csv.grouped(chunkSize).toList, initialState)
          assertTrue(lines == List("a,\"b\nc\",\"d\"\"e\"", "f,g")) &&
          assertTrue(stateLeftover(state) == "last,row")
        }
      },
      test("skips empty strings") {
        val (state, lines) = splitStrings(List("a,b\n", "", "c,d\n"), initialState)
        assertTrue(lines == List("a,b", "c,d")) &&
        assertTrue(stateLeftover(state) == "")
      },
      suite("line endings")(
        test("CRLF split across chunks") {
          val (state, lines) = splitStrings(List("a,b\r", "\nc,d"), initialState)
          assertTrue(lines == List("a,b")) &&
          assertTrue(stateLeftover(state) == "c,d")
        },
        test("trailing newlines") {
          val strings = List(
            "abc\r",
            "def\r",
            "\nghi\r\n",
            "jkl",
            "\nmno",
          )
          val (state, lines) = splitStrings(strings, initialState)
          assertTrue(lines == List("abc\rdef", "ghi", "jkl")) &&
          assertTrue(stateLeftover(state) == "mno")
        },
        test("trailing newlines at vector boundary") {
          val strings = List(
            "012345678901234567890123456789012345678901234567890123456789abc\r",
            "012345678901234567890123456789012345678901234567890123456789abc\r",
            "\n012345678901234567890123456789012345678901234567890123456789ab\n",
            "012345678901234567890123456789012345678901234567890123456789abcd",
            "\nmno",
          )
          val (state, lines) = splitStrings(strings, initialState)
          assertTrue(lines == List(
            "012345678901234567890123456789012345678901234567890123456789abc\r012345678901234567890123456789012345678901234567890123456789abc",
            "012345678901234567890123456789012345678901234567890123456789ab",
            "012345678901234567890123456789012345678901234567890123456789abcd",
          )) &&
          assertTrue(stateLeftover(state) == "mno")
        },
        test("standalone CR is not a line separator") {
          val (state, lines) = splitStrings(List("a,b\r", "c,d"), initialState)
          assertTrue(lines == Nil) &&
          assertTrue(stateLeftover(state) == "a,b\rc,d")
        },
      ),
      suite("quotes")(
        test("trailing double quotes") {
          val strings = List(
            "a,\"b\"",
            ",c,\"d\"\"e\",\"",
            "\"",
            "\nfg\"",
          )
          val (state, lines) = splitStrings(strings, initialState)
          val strings2 = List(
            "\n\"\"\"",
            "\n\"hi\"\"",
          )
          val (state2, lines2) = splitStrings(strings2, state)
          val strings3 = List(
            "j\"",
            "\nmno",
          )
          val (state3, lines3) = splitStrings(strings3, state2)
          assertTrue(
            lines == List("""a,"b",c,"d""e","""""),
            stateLeftover(state) == "fg\"",
          ) &&
          assertTrue(
            lines2 == List("fg\"\n\"\"\""),
            stateLeftover(state2) == "\"hi\"\"",
          ) &&
          assertTrue(
            lines3 == List("\"hi\"\"j\""),
            stateLeftover(state3) == "mno",
          )
        },
        test("trailing double quotes at vector boundary") {
          val strings = List(
            "\"012345678901234567890123456789012345678901234567890123456789ab\"",
            "\n\"012345678901234567890123456789012345678901234567890123456789\n\"",
            "\"\n012345678901234567890123456789012345678901234567890123456789a\"",
            "\n\"012345678901234567890123456789012345678901234567890123456789\"\"",
            "\n0123456789\"\nmno",
          )
          val (state, lines) = splitStrings(strings, initialState)
          assertTrue(lines == List(
            "\"012345678901234567890123456789012345678901234567890123456789ab\"",
            "\"012345678901234567890123456789012345678901234567890123456789\n\"\"\n012345678901234567890123456789012345678901234567890123456789a\"",
            "\"012345678901234567890123456789012345678901234567890123456789\"\"\n0123456789\"",
          )) &&
          assertTrue(stateLeftover(state) == "mno")
        },
        test("quotes and newlines") {
          val strings = List(
            "a\"b\"c\n",
            "d\"\ne\r\nf\"\n",
            "g\"hi\r\"",
            "\"jkl\"",
            "\nnmno",
          )
          val (state, lines) = splitStrings(strings, initialState)
          assertTrue(lines == List(
            "a\"b\"c",
            "d\"\ne\r\nf\"",
            "g\"hi\r\"\"jkl\"",
          )) &&
          assertTrue(stateLeftover(state) == "nmno")
        },
        test("newline at vector boundary inside quotes") {
          val value = "x" * 63
          val (state, lines) = splitStrings(List("\"" + value + "\nclose\"\nnext"), initialState)
          assertTrue(lines == List("\"" + value + "\nclose\"")) &&
          assertTrue(stateLeftover(state) == "next")
        },
        test("unterminated quote across chunks") {
          val (state, lines) = splitStrings(List("a,\"b", "\nc\"\n"), initialState)
          assertTrue(lines == List("a,\"b\nc\"")) &&
          assertTrue(stateLeftover(state) == "")
        },
        test("odd and even trailing quote runs across chunks") {
          val (oddState, oddLines) = splitStrings(List("a,\"b\"\"", "\"\nc,d\n"), initialState)
          val (evenState, evenLines) = splitStrings(List("a,\"b\"", "\"\nc,d"), initialState)
          assertTrue(
            oddLines == List("a,\"b\"\"\"", "c,d"),
            stateLeftover(oddState) == "",
          ) && assertTrue(
            evenLines == Nil,
            stateLeftover(evenState) == "a,\"b\"\"\nc,d",
          )
        },
      ),
    )
  }
}

trait CsvParserLineSuite { self: ZIOSpecDefault =>

  protected def parseLine(line: String, options: CsvParser.Options): List[String]

  protected def parseLineSuite = {
    import CsvParser.Options

    suite("parse line")(
      test("empty line") {
        assertTrue(parseLine("", Options.Defaults) == List(""))
      },
      test("consecutive delimiters") {
        assertTrue(parseLine(",,", Options.Defaults) == List("", "", ""))
      },
      test("complex line") {
        val line = "abc, def ,,\" g,\"\"h\"\",\ti\" , "
        val result = parseLine(line, Options.Defaults)
        assertTrue(result == List("abc", "def", "", " g,\"h\",\ti", ""))
      },
      suite("quoted fields")(
        test("starts with quote") {
          val line = """"hello",world"""
          assertTrue(parseLine(line, Options.Defaults) == List("hello", "world"))
        },
        test("all fields quoted") {
          val line = """"a","b","c""""
          assertTrue(parseLine(line, Options.Defaults) == List("a", "b", "c"))
        },
        test("only escaped quotes") {
          val line = "a,\"\"\"\",b"
          assertTrue(parseLine(line, Options.Defaults) == List("a", "\"", "b"))
        },
        test("arbitrary ASCII strings") {
          check(Gen.stringBounded(0, 10)(Gen.asciiChar)) { str =>
            val line = s"\"${str.replace("\"", "\"\"")}\""
            assertTrue(parseLine(line, Options.Defaults) == List(str))
          }
        },
        test("long quoted field") {
          val longValue = "x" * 5000
          val line = s""""$longValue""""
          val result = parseLine(line, Options.Defaults)
          assertTrue(result == List(longValue))
        },
        test("embedded JSON") {
          val line = """abc,"{""data"": {""message"": ""blah \""quoted\""\n  pos 123""}, ""type"": ""unhandled""}",xyz"""
          val result = parseLine(line, Options.Defaults)
          assertTrue(result == List("abc", """{"data": {"message": "blah \"quoted\"\n  pos 123"}, "type": "unhandled"}""", "xyz"))
        },
      ),
      suite("malformed input")(
        test("quote in unquoted field suppresses delimiter") {
          assertTrue(parseLine("a,b\"c,d", Options.Defaults) == List("a", "b\"c,d"))
        },
        test("trailing characters preserve quotes") {
          assertTrue(parseLine("a,\"b\"x,c", Options.Defaults) == List("a", "\"b\"x", "c"))
        },
        test("preserves lone quote") {
          assertTrue(parseLine("\"", Options.Defaults) == List("\""))
        },
        test("preserves doubled quotes before trailing content") {
          assertTrue(parseLine("""a,"a""b"x""", Options.Defaults) == List("a", "\"a\"\"b\"x"))
        },
        test("preserves unterminated doubled quote") {
          assertTrue(parseLine("""a,"a""b""", Options.Defaults) == List("a", "\"a\"\"b"))
        },
        test("three quotes decode as single quote") {
          assertTrue(parseLine("a,\"\"\"", Options.Defaults) == List("a", "\""))
        },
      ),
      suite("escape character")(
        test("unescapes doubled quotes in quoted fields") {
          val line = """a,"b""c",d,e"f"""
          assertTrue(parseLine(line, Options.Defaults) == List("a", """b"c""", "d", "e\"f"))
        },
        test("preserves doubled quotes in unquoted fields") {
          assertTrue(parseLine("""a""b,c""", Options.Defaults) == List("""a""b""", "c"))
        },
      ),
      suite("delimiter")(
        test("comma") {
          val line = "abc,123,data,,"
          val result = parseLine(line, Options.Defaults.copy(delimiter = Options.Delimiter.Comma))
          assertTrue(result == List("abc", "123", "data", "", ""))
        },
        test("comma at vector boundary inside quoted field") {
          val value = "x" * 63
          val line = s""""$value,inside",tail"""
          val result = parseLine(line, Options.Defaults.copy(delimiter = Options.Delimiter.Comma))
          assertTrue(result == List(s"$value,inside", "tail"))
        },
        test("tab") {
          val line = "a,b\t\"c\td\"\te,f\t\t"
          val result = parseLine(line, Options.Defaults.copy(delimiter = Options.Delimiter.Tab))
          assertTrue(result == List("a,b", "c\td", "e,f", "", ""))
        },
      ),
      suite("trim")({
        val line = """abc, def,ghi , jkl , " mno ", """

        test("true") {
          val opts = Options.Defaults.copy(trim = Options.Trim.True)
          assertTrue(parseLine(line, opts) == List("abc", "def", "ghi", "jkl", " mno ", ""))
        } ::
        test("false") {
          val opts = Options.Defaults.copy(trim = Options.Trim.False)
          assertTrue(parseLine(line, opts) == List("abc", " def", "ghi ", " jkl ", " mno ", " "))
        } ::
        test("start") {
          val opts = Options.Defaults.copy(trim = Options.Trim.Start)
          assertTrue(parseLine(line, opts) == List("abc", "def", "ghi ", "jkl ", " mno ", ""))
        } ::
        test("end") {
          val opts = Options.Defaults.copy(trim = Options.Trim.End)
          assertTrue(parseLine(line, opts) == List("abc", " def", "ghi", " jkl", " mno ", ""))
        } ::
        suite("unicode whitespace")({
          // \u2003 (em space) and \u3000 (ideographic space) are Unicode whitespace; \u00A0 (NBSP) is not
          val unicodeLine =
            "\u2003abc\u3000, \u2003\"quoted\"\"val\"\u3000 ,\u2003\"\"\u3000, \u2003 ,café, café , £100 ,\u00A0nbsp\u00A0,\"café\""

          test("true") {
            val opts = Options.Defaults.copy(trim = Options.Trim.True)
            assertTrue(parseLine(unicodeLine, opts) == List(
              "abc",
              "quoted\"val",
              "",
              "",
              "café",
              "café",
              "£100",
              "\u00A0nbsp\u00A0",
              "café",
            ))
          } ::
          test("false") {
            val opts = Options.Defaults.copy(trim = Options.Trim.False)
            assertTrue(parseLine(unicodeLine, opts) == List(
              "\u2003abc\u3000",
              "quoted\"val",
              "",
              " \u2003 ",
              "café",
              " café ",
              " £100 ",
              "\u00A0nbsp\u00A0",
              "café",
            ))
          } ::
          test("start") {
            val opts = Options.Defaults.copy(trim = Options.Trim.Start)
            assertTrue(parseLine(unicodeLine, opts) == List(
              "abc\u3000",
              "quoted\"val",
              "",
              "",
              "café",
              "café ",
              "£100 ",
              "\u00A0nbsp\u00A0",
              "café",
            ))
          } ::
          test("end") {
            val opts = Options.Defaults.copy(trim = Options.Trim.End)
            assertTrue(parseLine(unicodeLine, opts) == List(
              "\u2003abc",
              "quoted\"val",
              "",
              "",
              "café",
              " café",
              " £100",
              "\u00A0nbsp\u00A0",
              "café",
            ))
          } :: Nil
        }) ::
        suite("malformed quoted fields")({
          val malformedLine = " \"a\"x , \"a\"\"b\"x , \u2003\"a\"x\u3000 , \" "

          test("true") {
            val opts = Options.Defaults.copy(trim = Options.Trim.True)
            assertTrue(parseLine(malformedLine, opts) == List("\"a\"x", "\"a\"\"b\"x", "\"a\"x", "\""))
          } ::
          test("false") {
            val opts = Options.Defaults.copy(trim = Options.Trim.False)
            assertTrue(parseLine(malformedLine, opts) == List(" \"a\"x ", " \"a\"\"b\"x ", " \u2003\"a\"x\u3000 ", " \" "))
          } ::
          test("start") {
            val opts = Options.Defaults.copy(trim = Options.Trim.Start)
            assertTrue(parseLine(malformedLine, opts) == List("\"a\"x ", "\"a\"\"b\"x ", "\"a\"x\u3000 ", "\" "))
          } ::
          test("end") {
            val opts = Options.Defaults.copy(trim = Options.Trim.End)
            assertTrue(parseLine(malformedLine, opts) == List(" \"a\"x", " \"a\"\"b\"x", " \u2003\"a\"x", " \""))
          } :: Nil
        }) :: Nil
      }),
    )
  }
}
