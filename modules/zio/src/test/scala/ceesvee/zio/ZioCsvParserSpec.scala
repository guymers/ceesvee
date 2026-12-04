package ceesvee.zio

import ceesvee.CsvParser
import zio.Chunk
import zio.stream.ZStream
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

object ZioCsvParserSpec extends ZIOSpecDefault with ceesvee.CsvParserParserSuite {

  override val spec = suite("ZioCsvParser")(
    parserSuite,
    test("emits valid lines before failing on oversized terminated line in same chunk") {
      val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
      ZStream
        .succeed("a,b\nabcd\ne,f")
        .via(ZioCsvParser.parse(options))
        .take(1)
        .map(_.toList)
        .runCollect
        .map { result =>
          assertTrue(result == Chunk(List("a", "b")))
        }
    },
    test("splitLines handles empty chunks and quoted multiline lines") {
      val stream = ZStream.fromChunk(Chunk.empty[String]) ++
        ZStream.fromChunk(Chunk("a,\"b\nc\"\r")) ++
        ZStream.fromChunk(Chunk.empty[String]) ++
        ZStream.fromChunk(Chunk("\nd,e"))

      stream.via(ZioCsvParser.splitLines(CsvParser.Options.Defaults)).runCollect.map { result =>
        assertTrue(result == Chunk("a,\"b\nc\"", "d,e"))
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
