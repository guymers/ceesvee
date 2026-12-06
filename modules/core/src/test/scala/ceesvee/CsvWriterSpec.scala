package ceesvee

import zio.test.ZIOSpecDefault
import zio.test.assertTrue

import scala.util.Try

object CsvWriterSpec extends ZIOSpecDefault {
  import CsvWriter.quoteField

  override val spec = suite("CsvWriter")(
    suite("quoteField")(
      test("not required") {
        assertTrue(quoteField("field") == "field") &&
        assertTrue(quoteField("field blah") == "field blah")
      },
      test("leading whitespace") {
        assertTrue(quoteField(" field") == "\" field\"") &&
        assertTrue(quoteField("\tfield") == "\"\tfield\"")
      },
      test("trailing whitespace") {
        assertTrue(quoteField("field ") == "\"field \"") &&
        assertTrue(quoteField("field\t") == "\"field\t\"")
      },
      suite("unicode whitespace")(
        List('\u000B', '\u000C', '\u001C', '\u2003', '\u3000').map { c =>
          test(f"\\u${c.toInt}%04x") {
            assertTrue(quoteField(s"${c}field") == s"\"${c}field\"") &&
            assertTrue(quoteField(s"field${c}") == s"\"field${c}\"")
          }
        },
      ),
      test("line endings") {
        assertTrue(quoteField("one\ntwo") == "\"one\ntwo\"") &&
        assertTrue(quoteField("one\rtwo") == "\"one\rtwo\"") &&
        assertTrue(quoteField("one\r\ntwo") == "\"one\r\ntwo\"")
      },
      test("comma") {
        assertTrue(quoteField("one,two") == "\"one,two\"")
      },
      test("double quote") {
        assertTrue(quoteField("a \"quoted\" field") == "\"a \"\"quoted\"\" field\"") &&
        assertTrue(quoteField("\"leading") == "\"\"\"leading\"") &&
        assertTrue(quoteField("trailing\"") == "\"trailing\"\"\"") &&
        assertTrue(quoteField("\"") == "\"\"\"\"") &&
        assertTrue(quoteField("\"\"") == "\"\"\"\"\"\"")
      },
    ),
    suite("fieldsToLine")(
      test("empty") {
        assertTrue(CsvWriter.fieldsToLine(Nil) == "")
      },
      test("single field") {
        assertTrue(CsvWriter.fieldsToLine(List("only")) == "only")
      },
      test("multiple fields") {
        val sample = List("a", "b,c", " \"d\" ", "")
        val expected = "a,\"b,c\",\" \"\"d\"\" \","

        assertTrue(CsvWriter.fieldsToLine(sample) == expected) &&
        assertTrue(CsvWriter.fieldsToLine(sample.toVector) == expected)
      },
    ),
    suite("encode")(
      test("derived records") {
        val rows = List(
          TestOptionalNestedObject("a, str", None, 1, None),
          TestOptionalNestedObject(
            " a \"str\" ",
            Some(Test("x\ny", Some("opt"), 123, 123.45f, bool = true, None)),
            2,
            Some(5),
          ),
        )
        val encoded = CsvWriter.encode(rows.iterator).toList
        val expected = rows.map(r => CsvWriter.fieldsToLine(CsvRecordEncoder[TestOptionalNestedObject].encode(r)))

        assertTrue(encoded == expected) &&
        assertTrue(encoded.headOption.contains("\"a, str\",,,,,,,1,"))
      },
      test("leading None optional") {
        val encoder = CsvRecordEncoder[Option[TestCustomError]].product(CsvRecordEncoder[Int])
        assertTrue(encodeOne(Option.empty[TestCustomError]) == ",") &&
        assertTrue(encodeOne((Option.empty[TestCustomError], 7))(using encoder) == ",,7")
      },
      test("composed encoders") {
        val product = TestCustomError.encoder.product(CsvRecordEncoder[Int])
        val contramap = TestCustomError.encoder.contramap[(Int, String)] { case (n, s) => TestCustomError(s, n) }

        assertTrue(encodeOne((TestCustomError("b,c", 4), 5))(using product) == "\"b,c\",4,5") &&
        assertTrue(encodeOne((4, "b,c"))(using contramap) == "\"b,c\",4")
      },
      test("custom encoder") {
        val custom = new CsvRecordEncoder[(String, Int)] {
          override val numFields = 2
          override def encode(a: (String, Int)) = Vector(a._1, a._2.toString)
        }
        val bad = new CsvRecordEncoder[String] {
          override val numFields = 2
          override def encode(a: String) = Vector(a)
        }

        assertTrue(encodeOne(("a,b", 1))(using custom) == "\"a,b\",1") &&
        assertTrue(encodeOne((("a,b", 1), 2))(using custom.product(CsvRecordEncoder[Int])) == "\"a,b\",1,2") &&
        assertTrue(Try(encodeOne("a")(using bad)).failed.toOption.exists(_.isInstanceOf[IllegalArgumentException]))
      },
    ),
    suite("encodeWithHeader")(
      test("rows with quoted header") {
        val rows = List(TestCustomError("a,b", 1), TestCustomError("plain", 2))
        val encoded = CsvWriter.encodeWithHeader(List("col,1", "col 2"), rows.iterator).toList

        assertTrue(encoded == List("\"col,1\",col 2", "\"a,b\",1", "plain,2"))
      },
      test("empty rows still emits header") {
        val encoded = CsvWriter.encodeWithHeader(List("a", "b"), Iterator.empty[TestCustomError]).toList

        assertTrue(encoded == List("a,b"))
      },
    ),
  )

  private def encodeOne[T](row: T)(using CsvRecordEncoder[T]): String =
    CsvWriter.encode(Iterator(row)).next()
}
