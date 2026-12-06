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

object CsvParserSpec extends ZIOSpecDefault
  with CsvParserParserSuite
  with CsvSplitStringsSuite[CsvParser.State]
  with CsvParserLineSuite {

  private val parserIteratorSuite = suite("parse Iterator contract")(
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
    test("empty chunks are ignored") {
      val it = CsvParser.parse[List](Iterator("", "", "a,b\n", "", ""), CsvParser.Options.Defaults)
      assertTrue(it.toList == List(List("a", "b")))
    },
    test("only empty chunks") {
      val it = CsvParser.parse[List](Iterator("", ""), CsvParser.Options.Defaults)
      assertTrue(!it.hasNext) &&
      assertTrue(it.toList == Nil)
    },
    test("empty chunks after a complete line") {
      val it = CsvParser.parse[List](Iterator("a,b\n", ""), CsvParser.Options.Defaults)
      assertTrue(it.hasNext) &&
      assertTrue(it.next() == List("a", "b")) &&
      assertTrue(!it.hasNext)
    },
    test("empty chunks after an unterminated line") {
      val it = CsvParser.parse[List](Iterator("a,b", "", ""), CsvParser.Options.Defaults)
      assertTrue(it.toList == List(List("a", "b")))
    },
    test("next throws NoSuchElementException when exhausted") {
      val it = CsvParser.parse[List](List("a,b").iterator, CsvParser.Options.Defaults)
      val _ = it.next()
      assert(it.next())(Assertion.throwsA[NoSuchElementException])
    },
    test("fails immediately on oversized terminated line in same chunk and exhausts iterator") {
      val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
      val it = CsvParser.parse[List](Iterator("a,b\nabcd\ne,f", "g,h"), options)
      assertTrue(it.hasNext) &&
      assertTrue(Try(it.next()).failed.toOption.contains(CsvParser.Error.LineTooLong(3))) &&
      assertTrue(!it.hasNext) &&
      assert(it.next())(Assertion.throwsA[NoSuchElementException])
    },
    test("fails on oversized leftover without pulling next chunk") {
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
    test("fails on oversized leftover without pulling next chunk when skipping blank rows") {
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
    test("fails on oversized single-chunk leftover without pulling next chunk") {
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
    test("hasNext does not eagerly pull next chunk when a valid leftover is buffered") {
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
  )

  private val splitStringsStateSuite = suite("splitStrings state")(
    test("does not decrement insideQuoteIndex when outside quotes") {
      val (state, lines) = CsvParser.splitStrings(List("a,b\n", "c,d\n"), CsvParser.State.initial)
      val (nearMinState, nearMinLines) = CsvParser.splitStrings(
        List("a,b\n", "c,d\n"),
        CsvParser.State(leftover = "", insideQuoteIndex = Int.MinValue, previousCarriageReturn = false),
      )
      assertTrue(lines == List("a,b", "c,d")) &&
      assertTrue(state.insideQuoteIndex == -1) &&
      assertTrue(nearMinLines == List("a,b", "c,d")) &&
      assertTrue(nearMinState.insideQuoteIndex == -1)
    },
    test("handles empty leftover with previousCarriageReturn set") {
      val (state, lines) = CsvParser.splitStrings(
        List("a,b\n"),
        CsvParser.State(leftover = "", insideQuoteIndex = -1, previousCarriageReturn = true),
      )
      assertTrue(lines == List("a,b")) &&
      assertTrue(state.leftover == "")
    },
    test("negative maximumLineLength is rejected") {
      assert(CsvParser.Options.Defaults.copy(maximumLineLength = -1))(Assertion.throwsA[IllegalArgumentException]) &&
      assert(CsvReader.Options.Defaults.copy(maximumLineLength = -1))(Assertion.throwsA[IllegalArgumentException])
    },
    test("splitStringsWithLimit stops early on multi-string chunk exceeding limit") {
      var pulled = 0
      val strings = new Iterable[String] {
        override def iterator: Iterator[String] = Iterator.fill(1000) {
          pulled += 1
          if (pulled <= 2) "ab" else throw new AssertionError("pulled past limit")
        }
      }
      val result = CsvParser.splitStringsWithLimit[List](strings, CsvParser.State.initial, maxLineLength = 3)
      assertTrue(result.isEmpty, pulled == 2)
    },
    test("splitStringsWithLimit returns None on oversized leftover, oversized input state, or oversized line") {
      val r1 = CsvParser.splitStringsWithLimit[List](List("ab", "cd"), CsvParser.State.initial, maxLineLength = 3)
      val r2 = CsvParser.splitStringsWithLimit[List](List("a,b\n" + "x" * 1000), CsvParser.State.initial, maxLineLength = 3)
      val oversizedState = CsvParser.State(leftover = "abcd", insideQuoteIndex = -1, previousCarriageReturn = false)
      val r3 = CsvParser.splitStringsWithLimit[List](List.empty[String], oversizedState, maxLineLength = 3)
      val r4 = CsvParser.splitStringsWithLimit[List](List("a,b\nabcd\ne,f\n"), CsvParser.State.initial, maxLineLength = 3)
      assertTrue(r1.isEmpty, r2.isEmpty, r3.isEmpty, r4.isEmpty)
    },
  )

  override val spec = suite("CsvParser")(
    parserSuite,
    splitStringsSuite,
    splitStringsStateSuite,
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

  override protected def splitStrings(strings: List[String], state: CsvParser.State) = CsvParser.splitStrings(strings, state)

  override protected def initialState = CsvParser.State.initial
  override protected def stateLeftover(s: CsvParser.State) = s.leftover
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
    test("lots") {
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
    test("single field / no delimiter") {
      parse(List("hello"), CsvParser.Options.Defaults).map { result =>
        assertTrue(result == Chunk(List("hello")))
      }
    },
    suite("malformed input")(
      test("unterminated quoted field at EOF is retained") {
        parse(List("a,\"b,c"), CsvParser.Options.Defaults).map { result =>
          assertTrue(result == Chunk(List("a", "\"b,c")))
        }
      },
    ),
    suite("maximum line length")(
      test("oversized line") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        parse(List("abcd", "ok"), options).either.map { result =>
          assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
        }
      },
      test("oversized state") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        parse(List("abcd"), options).either.map { result =>
          assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
        }
      },
      test("CRLF split across chunks at maximum line length") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        parseChunks(List("abc\r", "\ndef"), options).map { result =>
          assertTrue(result == Chunk(List("abc"), List("def")))
        }
      },
      test("trailing CR at EOF counts toward maximum line length") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        parseChunks(List("abc\r"), options).either.map { result =>
          assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
        }
      },
      test("CR followed by non-LF counts toward maximum line length") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        parseChunks(List("abc\r", "d"), options).either.map { result =>
          assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
        }
      },
      test("CR inside quotes counts toward maximum line length") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        parseChunks(List("\"ab\r", "\n\""), options).either.map { result =>
          assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
        }
      },
      test("maximumLineLength of 0 allows empty lines and rejects non-empty lines") {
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
    ),
    suite("comment prefix")({
      val lines = List(
        "a,b,c",
        "#a,b,c",
        "#",
        " #",
        "d,e,f",
      )

      test("no comments") {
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
      test("false") {
        val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some("#"))
        parse(lines, opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b", "c"),
            List("d", "e", "f"),
          ))
        }
      } ::
      test("does not skip quoted comment marker") {
        val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some("#"))
        parse(List("""a,b,c""", """"#",value""", """#ignored"""), opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b", "c"),
            List("#", "value"),
          ))
        }
      } ::
      test("trim interaction with comment prefix") {
        val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some("#"), trim = CsvParser.Options.Trim.True)
        parse(List("a,b", "  # comment", "c,d"), opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b"),
            List("c", "d"),
          ))
        }
      } ::
      test("no trimming does not skip indented comment") {
        val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some("#"), trim = CsvParser.Options.Trim.False)
        parse(List("a,b", "  # comment", "c,d"), opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b"),
            List("  # comment"),
            List("c", "d"),
          ))
        }
      } ::
      test("non-# comment prefix") {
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
      test("start trimming skips indented comment") {
        val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some("#"), trim = CsvParser.Options.Trim.Start)
        parse(List("a,b", "  # comment", "c,d"), opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b"),
            List("c", "d"),
          ))
        }
      } ::
      test("end trimming does not skip indented comment") {
        val opts = CsvParser.Options.Defaults.copy(commentPrefix = Some("#"), trim = CsvParser.Options.Trim.End)
        parse(List("a,b", "  # comment  ", "c,d"), opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b"),
            List("  # comment"),
            List("c", "d"),
          ))
        }
      } :: Nil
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
      test("does not skip row with blank first field") {
        val opts = CsvParser.Options.Defaults.copy(skipBlankRows = true)
        parse(List("a,b,c", ",value", "", "d,e,f"), opts).map { result =>
          assertTrue(result == Chunk(
            List("a", "b", "c"),
            List("", "value"),
            List("d", "e", "f"),
          ))
        }
      } ::
      test("no trimming retains whitespace-only rows") {
        val opts = CsvParser.Options.Defaults.copy(skipBlankRows = true, trim = CsvParser.Options.Trim.False)
        parse(List(" \t "), opts).map { result =>
          assertTrue(result == Chunk(List(" \t ")))
        }
      } ::
      test("start and end trimming skip whitespace-only rows") {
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
      } ::
      test("does not skip quoted empty field or delimiter-only row") {
        val opts = CsvParser.Options.Defaults.copy(skipBlankRows = true)
        parse(List("\"\"", ","), opts).map { result =>
          assertTrue(result == Chunk(
            List(""),
            List("", ""),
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
      } :: Nil
    }),
    suite("trailing delimiter")(
      test("produces empty last field") {
        parse(List("a,b,"), CsvParser.Options.Defaults).map { result =>
          assertTrue(result == Chunk(List("a", "b", "")))
        }
      },
    ),
    suite("lines with only delimiters")(
      test("comma only") {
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
      test("CRLF split across chunks") {
        val (state, lines) = splitStrings(List("a,b\r", "\nc,d"), initialState)
        assertTrue(lines == List("a,b")) &&
        assertTrue(stateLeftover(state) == "c,d")
      },
      test("trailing new lines") {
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
      test("trailing new lines aligned to vector boundary") {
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
      test("trailing double quotes aligned to vector boundary") {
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
      test("quotes and new lines") {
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
      test("new line at vector boundary inside quoted line") {
        val value = "x" * 63
        val (state, lines) = splitStrings(List("\"" + value + "\nclose\"\nnext"), initialState)
        assertTrue(lines == List("\"" + value + "\nclose\"")) &&
        assertTrue(stateLeftover(state) == "next")
      },
      test("chunk size") {
        val csv = "a,\"b\nc\",\"d\"\"e\"\r\nf,g\nlast,row"
        check(Gen.int(1, csv.length)) { chunkSize =>
          val (state, lines) = splitStrings(csv.grouped(chunkSize).toList, initialState)
          assertTrue(lines == List("a,\"b\nc\",\"d\"\"e\"", "f,g")) &&
          assertTrue(stateLeftover(state) == "last,row")
        }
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
      test("empty strings in input are skipped") {
        val (state, lines) = splitStrings(List("a,b\n", "", "c,d\n"), initialState)
        assertTrue(lines == List("a,b", "c,d")) &&
        assertTrue(stateLeftover(state) == "")
      },
      test("standalone \\r not treated as line separator") {
        val (state, lines) = splitStrings(List("a,b\r", "c,d"), initialState)
        assertTrue(lines == Nil) &&
        assertTrue(stateLeftover(state) == "a,b\rc,d")
      },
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
      test("line starting with a quote") {
        val line = """"hello",world"""
        assertTrue(parseLine(line, Options.Defaults) == List("hello", "world"))
      },
      test("consecutive delimiters") {
        assertTrue(parseLine(",,", Options.Defaults) == List("", "", ""))
      },
      test("all fields quoted") {
        val line = """"a","b","c""""
        assertTrue(parseLine(line, Options.Defaults) == List("a", "b", "c"))
      },
      test("field that is just escaped quotes") {
        val line = "a,\"\"\"\",b"
        assertTrue(parseLine(line, Options.Defaults) == List("a", "\"", "b"))
      },
      suite("malformed input")(
        test("quote in unquoted field suppresses following delimiter") {
          assertTrue(parseLine("a,b\"c,d", Options.Defaults) == List("a", "b\"c,d"))
        },
        test("characters after closing quote preserve the quotes") {
          assertTrue(parseLine("a,\"b\"x,c", Options.Defaults) == List("a", "\"b\"x", "c"))
        },
        test("lone quote is preserved") {
          assertTrue(parseLine("\"", Options.Defaults) == List("\""))
        },
        test("doubled quotes before trailing content are preserved") {
          assertTrue(parseLine("""a,"a""b"x""", Options.Defaults) == List("a", "\"a\"\"b\"x"))
        },
        test("unterminated doubled quote is preserved") {
          assertTrue(parseLine("""a,"a""b""", Options.Defaults) == List("a", "\"a\"\"b"))
        },
        test("three quotes is a quoted quote") {
          assertTrue(parseLine("a,\"\"\"", Options.Defaults) == List("a", "\""))
        },
      ),
      suite("escape character")(
        test("double quote") {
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
        suite("unicode whitespace and non-ASCII boundaries")({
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
      test("complex") {
        val line = "abc, def ,,\" g,\"\"h\"\",\ti\" , "
        val result = parseLine(line, Options.Defaults)
        assertTrue(result == List("abc", "def", "", " g,\"h\",\ti", ""))
      },
      test("json") {
        val line = """abc,"{""data"": {""message"": ""blah \""quoted\""\n  pos 123""}, ""type"": ""unhandled""}",xyz"""
        val result = parseLine(line, Options.Defaults)
        assertTrue(result == List("abc", """{"data": {"message": "blah \"quoted\"\n  pos 123"}, "type": "unhandled"}""", "xyz"))
      },
      test("quoted") {
        check(Gen.stringBounded(0, 10)(Gen.asciiChar)) { str =>
          val line = s"\"${str.replace("\"", "\"\"")}\""
          assertTrue(parseLine(line, Options.Defaults) == List(str))
        }
      },
      test("very long quoted field") {
        val longValue = "x" * 5000
        val line = s""""$longValue""""
        val result = parseLine(line, Options.Defaults)
        assertTrue(result == List(longValue))
      },
    )
  }
}
