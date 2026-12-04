package ceesvee

import zio.Chunk
import zio.ZIO
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

import java.nio.charset.StandardCharsets
import scala.util.Try

object CsvParserVectorSpec extends ZIOSpecDefault
  with CsvParserParserSuite
  with CsvSplitStringsSuite[CsvParserVector.State]
  with CsvParserLineSuite {

  private val charset = StandardCharsets.UTF_8

  private val parserIteratorSuite = suite("parse Iterator contract")(
    test("empty chunks are ignored") {
      val input = Iterator(Array.emptyByteArray, "a,b\n".getBytes(charset), Array.emptyByteArray)
      val it = CsvParserVector.parse[List](input, CsvParser.Options.Defaults)

      assertTrue(it.toList == List(List("a", "b")))
    },
    test("only empty chunks") {
      val it = CsvParserVector.parse[List](Iterator(Array.emptyByteArray), CsvParser.Options.Defaults)

      assertTrue(!it.hasNext) &&
      assertTrue(it.toList == Nil)
    },
    test("empty chunks after a complete line") {
      val it = CsvParserVector.parse[List](Iterator("a,b\n".getBytes(charset), Array.emptyByteArray), CsvParser.Options.Defaults)

      assertTrue(it.hasNext) &&
      assertTrue(it.next() == List("a", "b")) &&
      assertTrue(!it.hasNext)
    },
    test("empty chunks after an unterminated line") {
      val it = CsvParserVector.parse[List](Iterator("a,b".getBytes(charset), Array.emptyByteArray), CsvParser.Options.Defaults)

      assertTrue(it.toList == List(List("a", "b")))
    },
    test("next throws NoSuchElementException when exhausted") {
      val it = CsvParserVector.parse[List](Iterator("a,b\n".getBytes(charset)), CsvParser.Options.Defaults)
      val _ = it.next()

      ZIO.attempt(it.next()).either.map { result =>
        assertTrue(result.swap.exists(_.isInstanceOf[NoSuchElementException]))
      }
    },
    test("emits valid line before failing on oversized terminated line in same chunk") {
      val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
      val it = CsvParserVector.parse[List](Iterator("a,b\nabcd\ne,f".getBytes(charset)), options)
      assertTrue(it.next() == List("a", "b")) &&
      assertTrue(Try(it.next()).failed.toOption.contains(CsvParser.Error.LineTooLong(3)))
    },
    test("VectorAPIAvailable is true when vector module is enabled") {
      assertTrue(ceesvee.VectorAPIAvailable)
    },
    test("multi-byte UTF-8 split across byte chunks") {
      val csv = "a,€,\u2003café\u3000\n\"€\ncafé\",b"
      val bytes = csv.getBytes(charset)
      val results = (1 to 7).map { chunkSize =>
        CsvParserVector.parse[List](bytes.grouped(chunkSize), CsvParser.Options.Defaults).toList
      }
      val expected = List(List("a", "€", "café"), List("€\ncafé", "b"))
      assertTrue(results.forall(_ == expected))
    },
    test("CRLF straddling SIMD vector boundaries within a single chunk") {
      val boundaryChecks = List(16, 32, 64).map { boundary =>
        val line1 = "x" * (boundary - 1)
        val input1 = s"$line1\r\ntail".getBytes(charset)
        val emptyLinePrefix = "y" * (boundary - 2)
        val input2 = s"$emptyLinePrefix\n\r\ntail".getBytes(charset)
        (
          CsvParserVector.parse[List](Iterator(input1), CsvParser.Options.Defaults).toList == List(List(line1), List("tail")),
          CsvParserVector.parse[List](Iterator(input2), CsvParser.Options.Defaults).toList ==
            List(List(emptyLinePrefix), List(""), List("tail")),
        )
      }
      assertTrue(boundaryChecks.forall { case (a, b) => a && b })
    },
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
