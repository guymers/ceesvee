package ceesvee.fs2

import ceesvee.CsvParser
import fs2.Stream
import zio.Chunk
import zio.Task
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

object CsvParserSpec extends ZIOSpecDefault with ceesvee.CsvParserParserSuite {
  import zio.interop.catz.asyncInstance

  override val spec = suite("Fs2CsvParser")(
    parserSuite,
    suite("maximum line length")(
      test("oversized leftover fails without pulling next chunk") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val stream = (Stream.emit("a,b\nabcd") ++ Stream.never[Task]).covary[Task]
        stream
          .through(Fs2CsvParser.parse(options))
          .compile
          .drain
          .either
          .map { failed =>
            assertTrue(failed == Left(CsvParser.Error.LineTooLong(3)))
          }
      },
      test("oversized terminated line fails without pulling next chunk") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        val stream = (Stream.emit("a,b\nabcd\ne,f") ++ Stream.never[Task]).covary[Task]
        stream
          .through(Fs2CsvParser.parse(options))
          .compile
          .drain
          .either
          .map { failed =>
            assertTrue(failed == Left(CsvParser.Error.LineTooLong(3)))
          }
      },
      test("multi-string chunk fails fast") {
        val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
        var accessed = 0
        val seq = new scala.collection.immutable.IndexedSeq[String] {
          override def length: Int = 1000
          override def apply(i: Int): String = {
            accessed += 1
            if (i == 0) "a,b\n"
            else if (i <= 2) "ab"
            else throw new AssertionError(s"accessed index ${i.toString}")
          }
        }
        val stream = (Stream.chunk(fs2.Chunk.from(seq)) ++ Stream.never[Task]).covary[Task]
        stream
          .through(Fs2CsvParser.parse(options))
          .compile
          .drain
          .either
          .map { failed =>
            assertTrue(
              failed == Left(CsvParser.Error.LineTooLong(3)),
              accessed == 3,
            )
          }
      },
    ),
    test("splitLines handles multiline, CRLF, and empty strings") {
      val input = Stream("", "a,\"b\nc\"\r", "\nd,e", "").covary[Task]
      input
        .through(Fs2CsvParser.splitLines(CsvParser.Options.Defaults))
        .compile
        .toList
        .map { result =>
          assertTrue(result == List("a,\"b\nc\"", "d,e"))
        }
    },
    test("splitLines handles long line across many 1-character chunks") {
      val lineLength = 50_000
      val options = CsvParser.Options.Defaults.copy(maximumLineLength = lineLength)
      val input = (Stream.constant("a").take(lineLength.toLong) ++ Stream.emit("\nb")).chunkLimit(1).unchunks.covary[Task]
      input
        .through(Fs2CsvParser.splitLines(options))
        .compile
        .toList
        .map { result =>
          assertTrue(result == List("a" * lineLength, "b"))
        }
    },
    test("splitLines pipe can be reused across runs") {
      val pipe = Fs2CsvParser.splitLines[Task](CsvParser.Options.Defaults)
      val stream = Stream("a,b\nc", ",d").covary[Task].through(pipe)
      for {
        first <- stream.compile.toList
        second <- stream.compile.toList
      } yield assertTrue(first == List("a,b", "c,d"), second == List("a,b", "c,d"))
    },
    test("splitLines emits bounded chunks for large single string and multi-string chunks") {
      val count = CsvParser.MaxLinesPerChunk * 3 + 7
      val singleString = Stream.emit((0 until count).map(i => s"r${i.toString}").mkString("\r\n")).covary[Task]
      val multiString = Stream.chunk(fs2.Chunk.from((0 until count).map(i => s"r${i.toString}\n"))).covary[Task]

      for {
        singleChunks <- singleString.through(Fs2CsvParser.splitLines(CsvParser.Options.Defaults)).chunks.compile.toList
        multiChunks <- multiString.through(Fs2CsvParser.splitLines(CsvParser.Options.Defaults)).chunks.compile.toList
      } yield {
        val expected = (0 until count).map(i => s"r${i.toString}").toList
        assertTrue(
          singleChunks.map(_.size) == List.fill(3)(CsvParser.MaxLinesPerChunk) ::: List(6, 1),
          singleChunks.flatMap(_.toList) == expected,
          multiChunks.map(_.size) == (List.fill(3)(CsvParser.MaxLinesPerChunk) :+ 7),
          multiChunks.flatMap(_.toList) == expected,
        )
      }
    },
    test("oversized line after more than MaxLinesPerChunk lines fails without pulling next chunk") {
      val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
      val prefix = "a,b\n" * (CsvParser.MaxLinesPerChunk + 5)
      val stream = (Stream.emit(prefix + "abcd\ne,f") ++ Stream.never[Task]).covary[Task]
      stream
        .through(Fs2CsvParser.parse(options))
        .compile
        .drain
        .either
        .map { failed =>
          assertTrue(failed == Left(CsvParser.Error.LineTooLong(3)))
        }
    },
  )

  override protected def parse(lines: Iterable[String], options: CsvParser.Options) = {
    val input = Stream.emits(lines.toSeq).intersperse("\n").chunkLimit(4096).unchunks
    input.covary[Task]
      .through(Fs2CsvParser.parse(options))
      .map(_.toList)
      .compile
      .toList
      .map(Chunk.fromIterable(_))
      .refineOrDie { case e: CsvParser.Error => e }
  }

  override protected def parseChunks(chunks: Iterable[String], options: CsvParser.Options) = {
    val input = chunks.foldLeft(Stream.empty: Stream[Task, String])(_ ++ Stream.emit(_))
    input
      .through(Fs2CsvParser.parse(options))
      .map(_.toList)
      .compile
      .toList
      .map(Chunk.fromIterable(_))
      .refineOrDie { case e: CsvParser.Error => e }
  }
}
