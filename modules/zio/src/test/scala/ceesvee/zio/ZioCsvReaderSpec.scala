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

import scala.collection.immutable.SortedMap

object ZioCsvReaderSpec extends ZIOSpecDefault {

  private val options = CsvReader.Options.Defaults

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
      ZStream.succeed("s,1,true\nbad,nope,true").via(ZioCsvReader.decode[Test](options)).runCollect.map { result =>
        assertTrue(result == Chunk(Right(Test("s", 1, true)), Left(expectedError)))
      }
    },
    test("propagates LineTooLong") {
      val shortOptions = options.copy(maximumLineLength = 3)
      ZStream.succeed("s,1,true").via(ZioCsvReader.decode[Test](shortOptions)).runCollect.either.map { result =>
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

      val input = ZStream.succeed("\n" * rowCount)

      for {
        firstOnly <- input.via(ZioCsvReader.decode[Test](options)(using countingDecoder)).take(1).runCollect
        decodedAfterTakeOne = decodedCount
        chunkSizes <- input
          .via(ZioCsvReader.decode[Test](options)(using countingDecoder))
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
        ZioCsvReader.decodeWithHeader(ZStream.empty, Test.header, options).runCollect.either.map { result =>
          assertTrue(result == Left(Right(CsvHeader.MissingHeaders(::("a", List("b", "c"))))))
        }
      },
      test("empty input sorts missing headers") {
        val unsortedHeader = CsvHeader.create[Test](::("c", List("a", "b")))
        ZioCsvReader.decodeWithHeader(ZStream.empty, unsortedHeader, options).runCollect.either.map { result =>
          assertTrue(result == Left(Right(CsvHeader.MissingHeaders(::("a", List("b", "c"))))))
        }
      },
      test("missing column") {
        val stream = ZStream.succeed("a,b,d")
        ZioCsvReader.decodeWithHeader(stream, Test.header, options).runCollect.either.map { result =>
          assertTrue(result == Left(Right(CsvHeader.MissingHeaders(::("c", Nil)))))
        }
      },
    ),
    test("only header row") {
      val stream = ZStream.succeed("a,b,c")
      ZioCsvReader.decodeWithHeader(stream, Test.header, options).runCollect.either.map { result =>
        assertTrue(result == Right(Chunk.empty))
      }
    },
    test("valid") {
      val stream = ZStream.succeed("a,b,c\ns,1,true")
      ZioCsvReader.decodeWithHeader(stream, Test.header, options).runCollect.map { result =>
        assertTrue(result == Chunk(Right(Test("s", 1, true))))
      }
    },
    test("can be run multiple times") {
      val stream = ZStream.succeed("a,b,c\ns,1,true")
      val decode = ZioCsvReader.decodeWithHeader(stream, Test.header, options)
      for {
        result1 <- decode.runCollect
        result2 <- decode.runCollect
      } yield {
        assertTrue(result1 == Chunk(Right(Test("s", 1, true)))) &&
        assertTrue(result1 == result2)
      }
    },
    test("skips comments, blank lines, and empty chunks before header") {
      val opts = options.copy(skipBlankRows = true, commentPrefix = Some("#"))
      val stream = ZStream.fromChunk(Chunk.empty[String]) ++
        ZStream.succeed("\n# comment\nc,b,a\n") ++
        ZStream.fromChunk(Chunk.empty[String]) ++
        ZStream.succeed("true,1,s")

      ZioCsvReader.decodeWithHeader(stream, Test.header, opts).runCollect.map { result =>
        assertTrue(result == Chunk(Right(Test("s", 1, true))))
      }
    },
    suite("upstream errors")(
      test("before header") {
        val stream: ZStream[Any, String, String] = ZStream.fail("boom")
        ZioCsvReader.decodeWithHeader(stream, Test.header, options).runCollect.either.map { result =>
          assertTrue(result == Left(Left("boom")))
        }
      },
      test("after header") {
        val stream: ZStream[Any, String, String] = ZStream.succeed("a,b,c\n") ++ ZStream.fail("boom")
        ZioCsvReader.decodeWithHeader(stream, Test.header, options).runCollect.either.map { result =>
          assertTrue(result == Left(Left("boom")))
        }
      },
    ),
    test("propagates LineTooLong") {
      val stream = ZStream.succeed("a,b,c\ns,1,true")
      val shortOptions = options.copy(maximumLineLength = 3)
      ZioCsvReader.decodeWithHeader(stream, Test.header, shortOptions).runCollect.either.map { result =>
        assertTrue(result == Left(Right(ZioCsvReader.Error.LineTooLong(3))))
      }
    },
    test("emits bounded sub-chunks for large newline chunks") {
      val rowCount = CsvParser.MaxLinesPerChunk * 4 + 5
      val stream = ZStream.succeed("a,b,c\n" + ("\n" * rowCount))
      ZioCsvReader.decodeWithHeader(stream, Test.header, options).chunks.map(_.length).runCollect.map { chunkSizes =>
        assertTrue(chunkSizes == (Chunk.single(CsvParser.MaxLinesPerChunk - 1) ++ Chunk.fill(3)(CsvParser.MaxLinesPerChunk) :+ 6))
      }
    },
  )

  override val spec = suite("ZioCsvReader")(
    decodeSuite,
    decodeWithHeaderSuite,
  )

  case class Test(
    a: String,
    b: Int,
    c: Boolean,
  ) derives CsvRecordDecoder
  object Test {
    val header: CsvHeader[Test] = CsvHeader.create(::("a", List("b", "c")))
  }
}
