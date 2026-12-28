package ceesvee.fs2

import ceesvee.CsvFieldDecoder
import ceesvee.CsvHeader
import ceesvee.CsvParser
import ceesvee.CsvReader
import ceesvee.CsvRecordDecoder
import fs2.Stream
import zio.Task
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

import scala.collection.immutable.SortedMap

object Fs2CsvReaderSpec extends ZIOSpecDefault {
  import zio.interop.catz.asyncInstance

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
      Stream
        .emit("s,1,true\nbad,nope,true")
        .covary[Task]
        .through(Fs2CsvReader.decode[Task, Test](options))
        .compile
        .toList
        .map { result =>
          assertTrue(result == List(Right(Test("s", 1, true)), Left(expectedError)))
        }
    },
    test("raises LineTooLong") {
      val shortOptions = options.copy(maximumLineLength = 3)
      Stream
        .emit("s,1,true")
        .covary[Task]
        .through(Fs2CsvReader.decode[Task, Test](shortOptions))
        .compile
        .toList
        .either
        .map { result =>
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

      val input = Stream.emit("\n" * rowCount).covary[Task]

      for {
        firstOnly <- input.through(Fs2CsvReader.decode[Task, Test](options)(using D = countingDecoder)).take(1).compile.toList
        decodedAfterTakeOne = decodedCount
        chunkSizes <- input
          .through(Fs2CsvReader.decode[Task, Test](options)(using D = countingDecoder))
          .chunks
          .map(_.size)
          .compile
          .toList
      } yield {
        assertTrue(
          firstOnly.map(_.isLeft) == List(true),
          decodedAfterTakeOne == CsvParser.MaxLinesPerChunk,
          chunkSizes == (List.fill(10)(CsvParser.MaxLinesPerChunk) :+ 17),
        )
      }
    },
  )

  private val decodeWithHeaderSuite = suite("decodeWithHeader")(
    suite("missing headers")(
      test("empty input") {
        decode(Stream.empty[Task], Test.header).either.map { result =>
          assertTrue(result == Left(CsvHeader.MissingHeaders(::("a", List("b", "c")))))
        }
      },
      test("empty input sorts missing headers") {
        val unsortedHeader = CsvHeader.create[Test](::("c", List("a", "b")))
        decode(Stream.empty[Task], unsortedHeader).either.map { result =>
          assertTrue(result == Left(CsvHeader.MissingHeaders(::("a", List("b", "c")))))
        }
      },
      test("missing column") {
        decode(Stream.emit("a,b,d").covary[Task], Test.header).either.map { result =>
          assertTrue(result == Left(CsvHeader.MissingHeaders(::("c", Nil))))
        }
      },
    ),
    suite("only header row")(
      test("without trailing newline") {
        decode(Stream.emit("a,b,c").covary[Task], Test.header).map { result =>
          assertTrue(result == Nil)
        }
      },
      test("with trailing newline") {
        decode(Stream.emit("a,b,c\n").covary[Task], Test.header).map { result =>
          assertTrue(result == Nil)
        }
      },
    ),
    test("valid") {
      decode(Stream.emit("a,b,c\ns,1,true").covary[Task], Test.header).map { result =>
        assertTrue(result == List(Right(Test("s", 1, true))))
      }
    },
    test("record split across chunks") {
      val stream = (Stream.emit("a,b,c\ns,") ++ Stream.emit("1,true")).covary[Task]
      decode(stream, Test.header).map { result =>
        assertTrue(result == List(Right(Test("s", 1, true))))
      }
    },
    test("can be run multiple times") {
      val stream = Stream.emit("a,b,c\ns,1,true").covary[Task]
      for {
        result1 <- decode(stream, Test.header)
        result2 <- decode(stream, Test.header)
      } yield {
        assertTrue(result1 == List(Right(Test("s", 1, true)))) &&
        assertTrue(result1 == result2)
      }
    },
    test("skips comments and blank lines before header") {
      val opts = options.copy(skipBlankRows = true, commentPrefix = Some("#"))
      val stream = Stream.emit("\n# comment\nc,b,a\ntrue,1,s").covary[Task]
      stream.through(Fs2CsvReader.decodeWithHeader(Test.header, opts)).compile.toList.map { result =>
        assertTrue(result == List(Right(Test("s", 1, true))))
      }
    },
    test("propagates upstream error after header") {
      val err = new RuntimeException("boom")
      val stream = Stream.emit("a,b,c\n").covary[Task] ++ Stream.raiseError[Task](err)
      decode(stream, Test.header).either.map { result =>
        assertTrue(result == Left(err))
      }
    },
    test("raises LineTooLong on header or data row") {
      val shortOptions = options.copy(maximumLineLength = 5)
      val headerStream = Stream.emit("a,b,c,d\ns,1,true").covary[Task]
      val dataStream = Stream.emit("a,b,c\nlong,1,true").covary[Task]

      for {
        r1 <- headerStream.through(Fs2CsvReader.decodeWithHeader(Test.header, shortOptions)).compile.toList.either
        r2 <- dataStream.through(Fs2CsvReader.decodeWithHeader(Test.header, shortOptions)).compile.toList.either
      } yield {
        assertTrue(r1 == Left(CsvParser.Error.LineTooLong(5))) &&
        assertTrue(r2 == Left(CsvParser.Error.LineTooLong(5)))
      }
    },
    test("emits bounded sub-chunks for large newline chunks") {
      val rowCount = CsvParser.MaxLinesPerChunk * 4 + 5
      val stream = Stream.emit("a,b,c\n" + ("\n" * rowCount)).covary[Task]
      stream
        .through(Fs2CsvReader.decodeWithHeader(Test.header, options))
        .chunks
        .map(_.size)
        .compile
        .toList
        .map { chunkSizes =>
          assertTrue(chunkSizes == ((CsvParser.MaxLinesPerChunk - 1) :: List.fill(3)(CsvParser.MaxLinesPerChunk) ::: List(6)))
        }
    },
  )

  override val spec = suite("Fs2CsvReader")(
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

  private def decode[A](stream: Stream[Task, String], header: CsvHeader[A]) = {
    stream.through(Fs2CsvReader.decodeWithHeader(header, options)).compile.toList
  }
}
