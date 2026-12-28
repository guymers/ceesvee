package ceesvee.zio

import ceesvee.CsvFieldDecoder
import ceesvee.CsvHeader
import ceesvee.CsvParser
import ceesvee.CsvReader
import ceesvee.CsvRecordDecoder
import zio.Chunk
import zio.stream.ZStream
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

import java.nio.charset.StandardCharsets
import scala.collection.immutable.SortedMap

object ZioCsvReaderVectorSpec extends ZIOSpecDefault {

  private val options = CsvReader.Options.Defaults
  private val utf8 = StandardCharsets.UTF_8

  private def bytesStream(s: String): ZStream[Any, Nothing, Byte] = {
    ZStream.fromChunk(Chunk.fromArray(s.getBytes(utf8)))
  }

  private val decodeSuite = suite("decode")(
    test("valid and invalid rows") {
      val expectedError = CsvRecordDecoder.Errors(
        raw = Vector("bad", "nope", "true"),
        errors = SortedMap(
          1 -> CsvRecordDecoder.Errors.Field.Invalid(
            CsvFieldDecoder.Error("nope", "invalid numeric value, required int"),
          ),
        ),
        records = Nil,
      )
      val stream = bytesStream("s,1,true\nbad,nope,true")
      stream.via(ZioCsvReaderVector.decode[Test](options)).runCollect.map { result =>
        assertTrue(result == Chunk(Right(Test("s", 1, true)), Left(expectedError)))
      }
    },
    test("propagates LineTooLong") {
      val stream = bytesStream("s,1,true")
      val shortOptions = options.copy(maximumLineLength = 3)
      stream.via(ZioCsvReaderVector.decode[Test](shortOptions)).runCollect.either.map { result =>
        assertTrue(result == Left(CsvParser.Error.LineTooLong(3)))
      }
    },
    test("decodes large newline chunks in bounded sub-chunks without decoding the whole chunk eagerly") {
      val rowCount = CsvParser.MaxLinesPerChunk * 10 + 17
      var decodedCount = 0
      val underlying = CsvRecordDecoder[Test]
      val countingDecoder = new CsvRecordDecoder[Test] {
        override val numFields = underlying.numFields
        override def decode(fields: IndexedSeq[String]) = {
          decodedCount += 1
          underlying.decode(fields)
        }
      }

      val input = bytesStream("\n" * rowCount)

      for {
        firstOnly <- input.via(ZioCsvReaderVector.decode[Test](options)(using countingDecoder)).take(1).runCollect
        decodedAfterTakeOne = decodedCount
        chunkSizes <- input
          .via(ZioCsvReaderVector.decode[Test](options)(using countingDecoder))
          .chunks
          .map(_.length)
          .runCollect
      } yield {
        assertTrue(
          firstOnly.map(_.isLeft) == Chunk(true),
          decodedAfterTakeOne == CsvParser.MaxLinesPerChunk,
          chunkSizes == (Chunk.fill(10)(CsvParser.MaxLinesPerChunk) :+ 17),
        )
      }
    },
  )

  private val decodeWithHeaderSuite = suite("decodeWithHeader")(
    suite("missing headers")(
      test("empty input") {
        ZioCsvReaderVector.decodeWithHeader(ZStream.empty, Test.header, options).runCollect.either.map { result =>
          assertTrue(result == Left(Right(CsvHeader.MissingHeaders(::("a", List("b", "c"))))))
        }
      },
      test("empty input sorts missing headers") {
        val unsortedHeader = CsvHeader.create[Test](::("c", List("a", "b")))
        ZioCsvReaderVector.decodeWithHeader(ZStream.empty, unsortedHeader, options).runCollect.either.map { result =>
          assertTrue(result == Left(Right(CsvHeader.MissingHeaders(::("a", List("b", "c"))))))
        }
      },
      test("missing column") {
        ZioCsvReaderVector.decodeWithHeader(bytesStream("a,b,d"), Test.header, options).runCollect.either.map { result =>
          assertTrue(result == Left(Right(CsvHeader.MissingHeaders(::("c", Nil)))))
        }
      },
    ),
    test("only header row") {
      ZioCsvReaderVector.decodeWithHeader(bytesStream("a,b,c"), Test.header, options).runCollect.either.map { result =>
        assertTrue(result == Right(Chunk.empty))
      }
    },
    test("reordered rows with comments and blank lines before header") {
      val opts = options.copy(skipBlankRows = true, commentPrefix = Some("#"))
      val stream = bytesStream("\n# comment\nc,b,a\ntrue,1,café")
      ZioCsvReaderVector.decodeWithHeader(stream, Test.header, opts).runCollect.map { result =>
        assertTrue(result == Chunk(Right(Test("café", 1, true))))
      }
    },
    test("split multi-byte UTF-8 and empty chunks") {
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
    suite("upstream errors")(
      test("before header") {
        val stream: ZStream[Any, String, Byte] = ZStream.fail("before")
        ZioCsvReaderVector.decodeWithHeader(stream, Test.header, options).runCollect.either.map { result =>
          assertTrue(result == Left(Left("before")))
        }
      },
      test("after header") {
        val stream: ZStream[Any, String, Byte] = bytesStream("a,b,c\n") ++ ZStream.fail("after")
        ZioCsvReaderVector.decodeWithHeader(stream, Test.header, options).runCollect.either.map { result =>
          assertTrue(result == Left(Left("after")))
        }
      },
    ),
    test("propagates LineTooLong on header or data row") {
      val shortOptions = options.copy(maximumLineLength = 5)
      val headerStream = bytesStream("a,b,c,d\ns,1,true")
      val dataStream = bytesStream("a,b,c\nlong,1,true")

      for {
        r1 <- ZioCsvReaderVector.decodeWithHeader(headerStream, Test.header, shortOptions).runCollect.either
        r2 <- ZioCsvReaderVector.decodeWithHeader(dataStream, Test.header, shortOptions).runCollect.either
      } yield {
        assertTrue(r1 == Left(Right(ZioCsvReader.Error.LineTooLong(5)))) &&
        assertTrue(r2 == Left(Right(ZioCsvReader.Error.LineTooLong(5))))
      }
    },
    test("emits bounded sub-chunks for large newline chunks") {
      val rowCount = CsvParser.MaxLinesPerChunk * 4 + 5
      val stream = bytesStream("a,b,c\n" + ("\n" * rowCount))
      ZioCsvReaderVector.decodeWithHeader(stream, Test.header, options).chunks.map(_.length).runCollect.map { chunkSizes =>
        assertTrue(chunkSizes == (Chunk.single(CsvParser.MaxLinesPerChunk - 1) ++ Chunk.fill(3)(CsvParser.MaxLinesPerChunk) :+ 6))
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
