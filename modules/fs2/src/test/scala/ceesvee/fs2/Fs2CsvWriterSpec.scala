package ceesvee.fs2

import ceesvee.CsvHeader
import ceesvee.CsvReader
import ceesvee.CsvRecordDecoder
import ceesvee.CsvRecordEncoder
import fs2.Chunk
import fs2.Stream
import zio.Task
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

object Fs2CsvWriterSpec extends ZIOSpecDefault {
  import zio.interop.catz.asyncInstance

  override val spec = suite("Fs2CsvWriter")(
    suite("encode")(
      test("empty stream") {
        Fs2CsvWriter.encode(Stream.empty.covaryAll[Task, Row]).compile.toList.map { result =>
          assertTrue(result == Nil)
        }
      },
      test("rows across multiple chunks") {
        val rows = Stream.chunk(Chunk(Row("a,b", 1, true))) ++
          Stream.chunk(Chunk(Row(" \"c\" ", 2, false), Row("plain", 3, true)))

        Fs2CsvWriter.encode(rows.covary[Task]).compile.toList.map { result =>
          assertTrue(result == List(
            "\"a,b\",1,true",
            "\" \"\"c\"\" \",2,false",
            "plain,3,true",
          ))
        }
      },
    ),
    suite("encodeWithHeader")(
      test("empty rows still emits header") {
        Fs2CsvWriter.encodeWithHeader(List("a,1", "b", "c"), Stream.empty.covaryAll[Task, Row]).compile.toList.map {
          result =>
            assertTrue(result == List("\"a,1\",b,c"))
        }
      },
      test("round-trips with Fs2CsvReader") {
        val rows = List(Row("hello, world", 1, true), Row("line1\nline2", 2, false))
        val header = CsvHeader.create[Row](::("a", List("b", "c")))

        Fs2CsvWriter
          .encodeWithHeader(List("a", "b", "c"), Stream.emits(rows).covary[Task])
          .intersperse("\n")
          .through(Fs2CsvReader.decodeWithHeader(header, CsvReader.Options.Defaults))
          .compile
          .toList
          .map { result =>
            assertTrue(result == rows.map(Right(_)))
          }
      },
    ),
  )

  private case class Row(a: String, b: Int, c: Boolean) derives CsvRecordDecoder, CsvRecordEncoder
}
