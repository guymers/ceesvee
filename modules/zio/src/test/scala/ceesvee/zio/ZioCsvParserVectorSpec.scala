package ceesvee.zio

import ceesvee.CsvParser
import zio.Chunk
import zio.stream.ZStream
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

import java.nio.charset.StandardCharsets

object ZioCsvParserVectorSpec extends ZIOSpecDefault with ceesvee.CsvParserParserSuite {

  override val spec = suite("ZioCsvParserVector")(
    parserSuite,
    suite("maximum line length")(
      test("oversized leftover fails without pulling next chunk") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val stream = ZStream.fromChunk(Chunk.fromArray("a,b\nabcd".getBytes(StandardCharsets.UTF_8))) ++ ZStream.never
        stream
          .via(ZioCsvParserVector.parse(options))
          .runDrain
          .either
          .map { failed =>
            assertTrue(failed == Left(CsvParser.Error.LineTooLong(3)))
          }
      },
      test("oversized terminated line fails without pulling next chunk") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val stream = ZStream.fromChunk(Chunk.fromArray("a,b\nabcd\ne,f".getBytes(StandardCharsets.UTF_8))) ++ ZStream.never
        stream
          .via(ZioCsvParserVector.parse(options))
          .runDrain
          .either
          .map { failed =>
            assertTrue(failed == Left(CsvParser.Error.LineTooLong(3)))
          }
      },
      test("fails before subsequent upstream error") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val stream: ZStream[Any, Any, Byte] =
          ZStream.fromChunk(Chunk.fromArray("a,b\nabcd\ne,f".getBytes(StandardCharsets.UTF_8))) ++ ZStream.fail("upstream")
        stream
          .via(ZioCsvParserVector.parse(options))
          .runDrain
          .either
          .map { result =>
            assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
          }
      },
      test("split CRLF across chunks at exact maximumLineLength") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val okStream =
          ZStream.fromChunk(Chunk.fromArray("abc\r".getBytes(StandardCharsets.UTF_8))) ++
            ZStream.fromChunk(Chunk.fromArray("\ndef".getBytes(StandardCharsets.UTF_8)))
        val doubleCrStream =
          ZStream.fromChunk(Chunk.fromArray("abc\r".getBytes(StandardCharsets.UTF_8))) ++
            ZStream.fromChunk(Chunk.fromArray("\r".getBytes(StandardCharsets.UTF_8))) ++
            ZStream.never
        for {
          ok <- okStream.via(ZioCsvParserVector.parse(options)).runCollect
          failed <- doubleCrStream.via(ZioCsvParserVector.parse(options)).runDrain.either
        } yield assertTrue(
          ok == Chunk(Chunk("abc"), Chunk("def")),
          failed == Left(CsvParser.Error.LineTooLong(3)),
        )
      },
    ),
    test("splitLines handles split multi-byte UTF-8 and empty chunks") {
      val bytes = "a,\"€\ncafé\"\r\nb,d".getBytes(StandardCharsets.UTF_8)
      val splitAt = bytes.indexOf(0xe2.toByte) + 1
      val stream = ZStream.fromChunk(Chunk.empty[Byte]) ++
        ZStream.fromChunk(Chunk.fromArray(bytes.slice(0, splitAt))) ++
        ZStream.fromChunk(Chunk.empty[Byte]) ++
        ZStream.fromChunk(Chunk.fromArray(bytes.slice(splitAt, bytes.length)))

      stream.via(ZioCsvParserVector.splitLines(CsvParser.Options.Defaults)).runCollect.map { result =>
        assertTrue(result == Chunk("a,\"€\ncafé\"", "b,d"))
      }
    },
    test("splitLines handles long line across many 1-byte chunks") {
      val lineLength = 50_000
      val options = CsvParser.Options.Defaults.copy(maximumLineLength = lineLength)
      val stream =
        (ZStream.repeat('a'.toByte).take(lineLength.toLong) ++
          ZStream.fromIterable("\nb".getBytes(StandardCharsets.UTF_8))).rechunk(1)

      stream.via(ZioCsvParserVector.splitLines(options)).runCollect.map { result =>
        assertTrue(result == Chunk("a" * lineLength, "b"))
      }
    },
    test("splitLines pipeline can be reused across runs") {
      val pipe = ZioCsvParserVector.splitLines(CsvParser.Options.Defaults)
      val stream =
        (ZStream.fromChunk(Chunk.fromArray("a,b\nc".getBytes(StandardCharsets.UTF_8))) ++
          ZStream.fromChunk(Chunk.fromArray(",d".getBytes(StandardCharsets.UTF_8)))).via(pipe)
      for {
        first <- stream.runCollect
        second <- stream.runCollect
      } yield assertTrue(first == Chunk("a,b", "c,d"), second == Chunk("a,b", "c,d"))
    },
    test("splitLines emits bounded chunks for large byte chunks") {
      val count = CsvParser.MaxLinesPerChunk * 3 + 7
      val bytes = (0 until count).map(i => s"r${i.toString}").mkString("\r\n").getBytes(StandardCharsets.UTF_8)
      val stream = ZStream.fromChunk(Chunk.fromArray(bytes))

      stream.via(ZioCsvParserVector.splitLines(CsvParser.Options.Defaults)).chunks.runCollect.map { chunks =>
        val expected = Chunk.fromIterable((0 until count).map(i => s"r${i.toString}"))
        assertTrue(
          chunks.map(_.length) == Chunk.fill(3)(CsvParser.MaxLinesPerChunk) ++ Chunk(6, 1),
          chunks.flatten == expected,
        )
      }
    },
    test("oversized line after more than MaxLinesPerChunk lines fails without pulling next chunk") {
      val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
      val prefix = "a,b\n" * (CsvParser.MaxLinesPerChunk + 5)
      val bytes = (prefix + "abcd\ne,f").getBytes(StandardCharsets.UTF_8)
      val stream = ZStream.fromChunk(Chunk.fromArray(bytes)) ++ ZStream.never
      stream
        .via(ZioCsvParserVector.parse(options))
        .runDrain
        .either
        .map { failed =>
          assertTrue(failed == Left(CsvParser.Error.LineTooLong(3)))
        }
    },
  )

  override protected def parse(lines: Iterable[String], options: CsvParser.Options) = {
    val input = ZStream.fromIterable(lines).intersperse("\n").rechunk(4096).mapConcat(_.getBytes(StandardCharsets.UTF_8))
    input
      .via(ZioCsvParserVector.parse(options))
      .map(_.toList)
      .runCollect
  }

  override protected def parseChunks(chunks: Iterable[String], options: CsvParser.Options) = {
    val input = chunks.foldLeft(ZStream.empty: ZStream[Any, Nothing, Byte]) { (stream, chunk) =>
      stream ++ ZStream.fromChunk(zio.Chunk.fromArray(chunk.getBytes(StandardCharsets.UTF_8)))
    }
    input
      .via(ZioCsvParserVector.parse(options))
      .map(_.toList)
      .runCollect
  }
}
