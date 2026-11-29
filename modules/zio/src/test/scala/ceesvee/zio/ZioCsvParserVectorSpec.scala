package ceesvee.zio

import ceesvee.CsvParser
import zio.stream.ZStream
import zio.test.ZIOSpecDefault

import java.nio.charset.StandardCharsets

object ZioCsvParserVectorSpec extends ZIOSpecDefault with ceesvee.CsvParserParserSuite {

  override val spec = suite("ZioCsvParserVector")(
    parserSuite,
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
