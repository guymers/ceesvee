package ceesvee

import ceesvee.test.CsvTestHelper
import zio.Chunk
import zio.test.ZIOSpecDefault
import zio.test.assertTrue
import zio.test.check

import java.nio.charset.StandardCharsets

object CsvReaderWriterSpec extends ZIOSpecDefault {

  override val spec = suite("CsvReaderWriter")(
    test("round-trips arbitrary fields") {
      check(CsvTestHelper.gen.fields) { fields =>
        assertFields(fields.toChunk)
      }
    },
    test("round-trips fields with unicode whitespace") {
      assertField("\u000Bfield") &&
      assertField("field\u000B") &&
      assertField("\u000Cfield") &&
      assertField("field\u000C") &&
      assertField("\u001Cfield") &&
      assertField("field\u001C") &&
      assertField("\u2003field") &&
      assertField("field\u2003") &&
      assertField("\u3000field") &&
      assertField("field\u3000") &&
      assertField("\u2003 a, \"b\" \u000C")
    },
    test("round-trips multiline rows") {
      val rows = List(
        Chunk("plain", "line1\nline2", "a,\"b\"\r\nc"),
        Chunk(" \u2003leading ", "", "trailing\r"),
        Chunk("café", "€100", "\"quoted\""),
      )
      val csv = rows.map(CsvWriter.fieldsToLine).mkString("\n")
      val parsedString = CsvParser.parse[Chunk](csv.grouped(7), CsvParser.Options.Defaults).toList
      val parsedVector =
        CsvParserVector.parse[Chunk](csv.getBytes(StandardCharsets.UTF_8).grouped(7), CsvParser.Options.Defaults).toList

      assertTrue(parsedString == rows) &&
      assertTrue(parsedVector == rows)
    },
  )

  private def assertField(field: String) = assertFields(Chunk(field))

  private def assertFields(fields: Chunk[String]) = {
    val line = CsvWriter.fieldsToLine(fields)
    val bytes = line.getBytes(StandardCharsets.UTF_8)
    assertTrue(CsvParser.parseLine[Chunk](line, CsvParser.Options.Defaults) == fields) &&
    assertTrue(CsvParserVector.parseLine[Chunk](bytes, CsvParser.Options.Defaults) == fields)
  }
}
