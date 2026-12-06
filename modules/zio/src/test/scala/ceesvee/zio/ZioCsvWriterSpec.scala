package ceesvee.zio

import ceesvee.CsvHeader
import ceesvee.CsvReader
import ceesvee.CsvRecordDecoder
import ceesvee.CsvRecordEncoder
import zio.Chunk
import zio.stream.ZStream
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

object ZioCsvWriterSpec extends ZIOSpecDefault {

  override val spec = suite("ZioCsvWriter")(
    test("encode empty stream") {
      ZioCsvWriter.encode(ZStream.empty: ZStream[Any, Nothing, Row]).runCollect.map { result =>
        assertTrue(result == Chunk.empty)
      }
    },
    test("encode rows across multiple chunks") {
      val rows = ZStream.fromChunk(Chunk(Row("a,b", 1, true))) ++
        ZStream.fromChunk(Chunk(Row(" \"c\" ", 2, false), Row("plain", 3, true)))

      ZioCsvWriter.encode(rows).runCollect.map { result =>
        assertTrue(result == Chunk(
          "\"a,b\",1,true",
          "\" \"\"c\"\" \",2,false",
          "plain,3,true",
        ))
      }
    },
    test("encodeWithHeader emits header even when rows are empty") {
      val stream = ZioCsvWriter.encodeWithHeader(List("a,1", "b", "c"), ZStream.empty: ZStream[Any, Nothing, Row])
      stream.runCollect.map { result =>
        assertTrue(result == Chunk("\"a,1\",b,c"))
      }
    },
    test("encodeWithHeader round-trips with ZioCsvReader") {
      val rows = List(Row("hello, world", 1, true), Row("line1\nline2", 2, false))
      val header = CsvHeader.create[Row](::("a", List("b", "c")))
      val encoded = ZioCsvWriter.encodeWithHeader(List("a", "b", "c"), ZStream.fromIterable(rows)).intersperse("\n")

      ZioCsvReader.decodeWithHeader(encoded, header, CsvReader.Options.Defaults).runCollect.map { result =>
        assertTrue(result == Chunk.fromIterable(rows.map(Right(_))))
      }
    },
  )

  private case class Row(a: String, b: Int, c: Boolean) derives CsvRecordDecoder, CsvRecordEncoder
}
