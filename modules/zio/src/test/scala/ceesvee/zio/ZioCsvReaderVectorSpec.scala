package ceesvee.zio

import ceesvee.CsvHeader
import ceesvee.CsvParser
import ceesvee.CsvReader
import ceesvee.CsvRecordDecoder
import zio.Chunk
import zio.stream.ZStream
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

import java.nio.charset.StandardCharsets

object ZioCsvReaderVectorSpec extends ZIOSpecDefault {

  private val options = CsvReader.Options.Defaults
  private val utf8 = StandardCharsets.UTF_8

  private def bytesStream(chunks: String*): ZStream[Any, Nothing, Byte] = {
    chunks.foldLeft(ZStream.empty: ZStream[Any, Nothing, Byte]) { (acc, s) =>
      acc ++ ZStream.fromChunk(Chunk.fromArray(s.getBytes(utf8)))
    }
  }

  private val decodeSuite = suite("decode")(
    test("valid and invalid rows") {
      val stream = bytesStream("s,1,true\nbad,nope,true")
      stream.via(ZioCsvReaderVector.decode[Test](options)).runCollect.map { result =>
        assertTrue(result.length == 2) &&
        assertTrue(result.headOption.contains(Right(Test("s", 1, true)))) &&
        assertTrue(result.lift(1).exists(_.isLeft))
      }
    },
    test("propagates LineTooLong error") {
      val stream = bytesStream("s,1,true")
      val shortOptions = options.copy(maximumLineLength = 3)
      stream.via(ZioCsvReaderVector.decode[Test](shortOptions)).runCollect.either.map { result =>
        assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
      }
    },
  )

  private val decodeWithHeaderSuite = suite("decode with header")(
    test("no rows") {
      ZioCsvReaderVector.decodeWithHeader(ZStream.empty, Test.header, options).runCollect.either.map { result =>
        assertTrue(result == Left(Right(CsvHeader.MissingHeaders(::("a", List("b", "c"))))))
      }
    },
    test("no rows returns sorted missing headers") {
      val unsortedHeader = CsvHeader.create[Test](::("c", List("a", "b")))
      ZioCsvReaderVector.decodeWithHeader(ZStream.empty, unsortedHeader, options).runCollect.either.map { result =>
        assertTrue(result == Left(Right(CsvHeader.MissingHeaders(::("a", List("b", "c"))))))
      }
    },
    test("only header row") {
      ZioCsvReaderVector.decodeWithHeader(bytesStream("a,b,c"), Test.header, options).runCollect.either.map { result =>
        assertTrue(result == Right(Chunk.empty))
      }
    },
    test("invalid header row") {
      ZioCsvReaderVector.decodeWithHeader(bytesStream("a,b,d"), Test.header, options).runCollect.either.map { result =>
        assertTrue(result == Left(Right(CsvHeader.MissingHeaders(::("c", Nil)))))
      }
    },
    test("valid reordered rows with comments and blank lines before header") {
      val opts = options.copy(skipBlankRows = true, commentPrefix = Some("#"))
      val stream = bytesStream("\n# comment\nc,b,a\ntrue,1,café")
      ZioCsvReaderVector.decodeWithHeader(stream, Test.header, opts).runCollect.map { result =>
        assertTrue(result == Chunk(Right(Test("café", 1, true))))
      }
    },
    test("handles split multi-byte UTF-8 and empty chunks") {
      val allBytes = "a,b,c\ncafé,1,true".getBytes(utf8)
      val splitAt = allBytes.indexOf(0xc3.toByte) + 1
      val stream = ZStream.fromChunk(Chunk.empty[Byte]) ++
        ZStream.fromChunk(Chunk.fromArray(allBytes.slice(0, splitAt))) ++
        ZStream.fromChunk(Chunk.empty[Byte]) ++
        ZStream.fromChunk(Chunk.fromArray(allBytes.slice(splitAt, allBytes.length)))

      ZioCsvReaderVector.decodeWithHeader(stream, Test.header, options).runCollect.map { result =>
        assertTrue(result == Chunk(Right(Test("café", 1, true))))
      }
    },
    test("propagates upstream error before and after header") {
      val beforeHeader: ZStream[Any, String, Byte] = ZStream.fail("before")
      val afterHeader: ZStream[Any, String, Byte] = bytesStream("a,b,c\n") ++ ZStream.fail("after")

      for {
        r1 <- ZioCsvReaderVector.decodeWithHeader(beforeHeader, Test.header, options).runCollect.either
        r2 <- ZioCsvReaderVector.decodeWithHeader(afterHeader, Test.header, options).runCollect.either
      } yield {
        assertTrue(r1 == Left(Left("before"))) &&
        assertTrue(r2 == Left(Left("after")))
      }
    },
    test("propagates LineTooLong error") {
      val shortOptions = options.copy(maximumLineLength = 3)
      ZioCsvReaderVector.decodeWithHeader(bytesStream("a,b,c\ns,1,true"), Test.header, shortOptions).runCollect.either.map {
        result =>
          assertTrue(result == Left(Right(ZioCsvReader.Error.LineTooLong(3))))
      }
    },
    test("can be run multiple times") {
      val decode = ZioCsvReaderVector.decodeWithHeader(bytesStream("a,b,c\ns,1,true"), Test.header, options)
      for {
        result1 <- decode.runCollect
        result2 <- decode.runCollect
      } yield {
        assertTrue(result1 == Chunk(Right(Test("s", 1, true)))) &&
        assertTrue(result1 == result2)
      }
    },
  )

  override val spec = suite("ZioCsvReaderVector")(
    decodeSuite,
    decodeWithHeaderSuite,
  )

  private case class Test(
    a: String,
    b: Int,
    c: Boolean,
  ) derives CsvRecordDecoder
  private object Test {
    val header: CsvHeader[Test] = CsvHeader.create(::("a", List("b", "c")))
  }
}
