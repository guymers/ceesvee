package ceesvee.fs2

import ceesvee.CsvParser
import fs2.Stream
import zio.Chunk
import zio.Task
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

object CsvParserSpec extends ZIOSpecDefault with ceesvee.CsvParserParserSuite {
  import zio.interop.catz.asyncInstance

  override val spec = suite("CsvParser")(
    parserSuite,
    test("emits valid lines before failing on oversized leftover") {
      val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
      Stream
        .emit("a,b\nabcd")
        .covary[Task]
        .through(Fs2CsvParser.parse(options))
        .take(1)
        .map(_.toList)
        .compile
        .toList
        .map { result =>
          assertTrue(result == List(List("a", "b")))
        }
    },
    test("emits valid lines before failing on oversized terminated line in same chunk") {
      val options = CsvParser.Options.Defaults.copy(maximumLineLength = 3)
      Stream
        .emit("a,b\nabcd\ne,f")
        .covary[Task]
        .through(Fs2CsvParser.parse(options))
        .take(1)
        .map(_.toList)
        .compile
        .toList
        .map { result =>
          assertTrue(result == List(List("a", "b")))
        }
    },
    test("splitLines splits quoted multiline and CRLF lines and ignores empty strings") {
      val input = Stream("", "a,\"b\nc\"\r", "\nd,e", "").covary[Task]
      input
        .through(Fs2CsvParser.splitLines(CsvParser.Options.Defaults))
        .compile
        .toList
        .map { result =>
          assertTrue(result == List("a,\"b\nc\"", "d,e"))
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
