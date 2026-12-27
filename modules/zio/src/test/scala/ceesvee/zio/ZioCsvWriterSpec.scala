package ceesvee.zio

import ceesvee.CsvHeader
import ceesvee.CsvReader
import ceesvee.CsvRecordDecoder
import ceesvee.CsvRecordEncoder
import ceesvee.CsvWriter
import zio.Chunk
import zio.stream.ZStream
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

object ZioCsvWriterSpec extends ZIOSpecDefault {

  override val spec = suite("ZioCsvWriter")(
    suite("encode")(
      test("empty stream") {
        ZioCsvWriter.encode(ZStream.empty: ZStream[Any, Nothing, Row], CsvWriter.Options.Defaults).runCollect.map { result =>
          assertTrue(result == Chunk.empty)
        }
      },
      test("rows across multiple chunks") {
        val rows = ZStream.fromChunk(Chunk(Row("a,b", 1, true))) ++
          ZStream.fromChunk(Chunk(Row(" \"c\" ", 2, false), Row("plain", 3, true)))

        ZioCsvWriter.encode(rows, CsvWriter.Options.Defaults).runCollect.map { result =>
          assertTrue(result == Chunk(
            "\"a,b\",1,true",
            "\" \"\"c\"\" \",2,false",
            "plain,3,true",
          ))
        }
      },
      test("with commentPrefix") {
        val opts = CsvWriter.Options(commentPrefix = Some("#"))
        val rows = ZStream.fromIterable(List(Row("#bob", 1, true), Row("alice", 2, false)))

        ZioCsvWriter.encode(rows, opts).runCollect.map { result =>
          assertTrue(result == Chunk("\"#bob\",1,true", "alice,2,false"))
        }
      },
    ),
    suite("encodeWithHeader")(
      test("empty rows still emits header") {
        val stream = ZioCsvWriter.encodeWithHeader(
          List("a,1", "b", "c"),
          ZStream.empty: ZStream[Any, Nothing, Row],
          CsvWriter.Options.Defaults,
        )
        stream.runCollect.map { result =>
          assertTrue(result == Chunk("\"a,1\",b,c"))
        }
      },
      test("round-trips with ZioCsvReader") {
        val rows = List(Row("hello, world", 1, true), Row("line1\nline2", 2, false))
        val header = CsvHeader.create[Row](::("a", List("b", "c")))
        val encoded = ZioCsvWriter
          .encodeWithHeader(List("a", "b", "c"), ZStream.fromIterable(rows), CsvWriter.Options.Defaults)
          .intersperse("\n")

        ZioCsvReader.decodeWithHeader(encoded, header, CsvReader.Options.Defaults).runCollect.map { result =>
          assertTrue(result == Chunk.fromIterable(rows.map(Right(_))))
        }
      },
      test("round-trips with ZioCsvReader and commentPrefix") {
        val rows = List(Row("#bob", 1, true), Row("alice", 2, false))
        val header = CsvHeader.create[Row](::("#a", List("b", "c")))
        val writerOpts = CsvWriter.Options(commentPrefix = Some("#"))
        val readerOpts = CsvReader.Options.Defaults.copy(commentPrefix = Some("#"))
        val encoded =
          ZioCsvWriter.encodeWithHeader(List("#a", "b", "c"), ZStream.fromIterable(rows), writerOpts).intersperse("\n")

        ZioCsvReader.decodeWithHeader(encoded, header, readerOpts).runCollect.map { result =>
          assertTrue(result == Chunk.fromIterable(rows.map(Right(_))))
        }
      },
    ),
  )

  private case class Row(a: String, b: Int, c: Boolean) derives CsvRecordDecoder, CsvRecordEncoder
}
