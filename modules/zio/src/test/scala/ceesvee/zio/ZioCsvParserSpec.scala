package ceesvee.zio

import ceesvee.CsvParser
import zio.Chunk
import zio.stream.ZStream
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

object ZioCsvParserSpec extends ZIOSpecDefault with ceesvee.CsvParserParserSuite {

  override val spec = suite("ZioCsvParser")(
    parserSuite,
    suite("maximum line length")(
      test("oversized leftover fails without pulling next chunk") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val stream = ZStream.succeed("a,b\nabcd") ++ ZStream.never
        stream
          .via(ZioCsvParser.parse(options))
          .runDrain
          .either
          .map { failed =>
            assertTrue(failed == Left(CsvParser.Error.LineTooLong(3)))
          }
      },
      test("oversized terminated line fails without pulling next chunk") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val stream = ZStream.succeed("a,b\nabcd\ne,f") ++ ZStream.never
        stream
          .via(ZioCsvParser.parse(options))
          .runDrain
          .either
          .map { failed =>
            assertTrue(failed == Left(CsvParser.Error.LineTooLong(3)))
          }
      },
      test("fails before subsequent upstream error") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val stream: ZStream[Any, Any, String] = ZStream.succeed("a,b\nabcd\ne,f") ++ ZStream.fail("upstream")
        stream
          .via(ZioCsvParser.parse(options))
          .runDrain
          .either
          .map { result =>
            assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
          }
      },
      test("multi-string chunk fails fast") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val chunk = Chunk.fromIterable("a,b\n" :: List.fill(1000)("ab"))
        val stream = ZStream.fromChunk(chunk) ++ ZStream.never
        stream
          .via(ZioCsvParser.parse(options))
          .runDrain
          .either
          .map { failed =>
            assertTrue(failed == Left(CsvParser.Error.LineTooLong(3)))
          }
      },
    ),
    test("splitLines handles empty chunks and quoted multiline lines") {
      val stream = ZStream.fromChunk(Chunk.empty[String]) ++
        ZStream.fromChunk(Chunk("a,\"b\nc\"\r")) ++
        ZStream.fromChunk(Chunk.empty[String]) ++
        ZStream.fromChunk(Chunk("\nd,e"))

      stream.via(ZioCsvParser.splitLines(CsvParser.Options.Defaults)).runCollect.map { result =>
        assertTrue(result == Chunk("a,\"b\nc\"", "d,e"))
      }
    },
    test("splitLines handles long line across many 1-character chunks") {
      val lineLength = 50_000
      val options = CsvParser.Options.Defaults.copy(maximumLineLength = lineLength)
      val stream = (ZStream.repeat("a").take(lineLength.toLong) ++ ZStream.succeed("\nb")).rechunk(1)

      stream.via(ZioCsvParser.splitLines(options)).runCollect.map { result =>
        assertTrue(result == Chunk("a" * lineLength, "b"))
      }
    },
    test("splitLines pipeline can be reused across runs") {
      val pipe = ZioCsvParser.splitLines(CsvParser.Options.Defaults)
      val stream = ZStream("a,b\nc", ",d").via(pipe)
      for {
        first <- stream.runCollect
        second <- stream.runCollect
      } yield assertTrue(first == Chunk("a,b", "c,d"), second == Chunk("a,b", "c,d"))
    },
    test("splitLines emits bounded chunks for large single string and multi-string chunks") {
      val count = CsvParser.MaxLinesPerChunk * 3 + 7
      val singleString = ZStream.succeed((0 until count).map(i => s"r${i.toString}").mkString("\r\n"))
      val multiString = ZStream.fromChunk(Chunk.fromIterable((0 until count).map(i => s"r${i.toString}\n")))

      for {
        singleChunks <- singleString.via(ZioCsvParser.splitLines(CsvParser.Options.Defaults)).chunks.runCollect
        multiChunks <- multiString.via(ZioCsvParser.splitLines(CsvParser.Options.Defaults)).chunks.runCollect
      } yield {
        val expected = Chunk.fromIterable((0 until count).map(i => s"r${i.toString}"))
        assertTrue(
          singleChunks.map(_.length) == Chunk.fill(3)(CsvParser.MaxLinesPerChunk) ++ Chunk(6, 1),
          singleChunks.flatten == expected,
          multiChunks.map(_.length) == (Chunk.fill(3)(CsvParser.MaxLinesPerChunk) :+ 7),
          multiChunks.flatten == expected,
        )
      }
    },
    test("oversized line after more than MaxLinesPerChunk lines fails without pulling next chunk") {
      val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
      val prefix = "a,b\n" * (CsvParser.MaxLinesPerChunk + 5)
      val stream = ZStream.succeed(prefix + "abcd\ne,f") ++ ZStream.never
      stream
        .via(ZioCsvParser.parse(options))
        .runDrain
        .either
        .map { failed =>
          assertTrue(failed == Left(CsvParser.Error.LineTooLong(3)))
        }
    },
  )

  override protected def parse(lines: Iterable[String], options: CsvParser.Options) = {
    val input = ZStream.fromIterable(lines).intersperse("\n").rechunk(4096)
    input
      .via(ZioCsvParser.parse(options))
      .map(_.toList)
      .runCollect
      .mapError { case e: CsvParser.Error.LineTooLong => e }
  }

  override protected def parseChunks(chunks: Iterable[String], options: CsvParser.Options) = {
    val input = ZStream.fromIterable(chunks).rechunk(1)
    input
      .via(ZioCsvParser.parse(options))
      .map(_.toList)
      .runCollect
      .mapError { case e: CsvParser.Error.LineTooLong => e }
  }
}
