package ceesvee

import zio.test.Assertion
import zio.test.ZIOSpecDefault
import zio.test.assert
import zio.test.assertTrue

object CsvWriterSpec extends ZIOSpecDefault {
  import CsvWriter.quoteField

  override val spec = suite("CsvWriter")(
    suite("Options")(
      test("defaults") {
        assertTrue(CsvWriter.Options.Defaults.commentPrefix.isEmpty)
      },
      test("rejects commentPrefix starting with double quote") {
        assert(CsvWriter.Options(commentPrefix = Some("\"")))(Assertion.throwsA[IllegalArgumentException]) &&
        assert(CsvWriter.Options(commentPrefix = Some("\"comment")))(Assertion.throwsA[IllegalArgumentException])
      },
      test("rejects commentPrefix containing line breaks") {
        assert(CsvWriter.Options(commentPrefix = Some("#\n")))(Assertion.throwsA[IllegalArgumentException]) &&
        assert(CsvWriter.Options(commentPrefix = Some("#\r")))(Assertion.throwsA[IllegalArgumentException])
      },
      test("accepts valid commentPrefix values") {
        assertTrue(
          CsvWriter.Options(commentPrefix = None).commentPrefix.isEmpty,
          CsvWriter.Options(commentPrefix = Some("")).commentPrefix.contains(""),
          CsvWriter.Options(commentPrefix = Some("#")).commentPrefix.contains("#"),
          CsvWriter.Options(commentPrefix = Some("//")).commentPrefix.contains("//"),
          CsvWriter.Options(commentPrefix = Some("a\"")).commentPrefix.contains("a\""),
        )
      },
    ),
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
        assertTrue(CsvWriter.fieldsToLine(Nil, CsvWriter.Options.Defaults) == "")
      },
      test("single field") {
        assertTrue(CsvWriter.fieldsToLine(List("only"), CsvWriter.Options.Defaults) == "only")
      },
      test("multiple fields") {
        val sample = List("a", "b,c", " \"d\" ", "")
        val expected = "a,\"b,c\",\" \"\"d\"\" \","

        assertTrue(CsvWriter.fieldsToLine(sample, CsvWriter.Options.Defaults) == expected) &&
        assertTrue(CsvWriter.fieldsToLine(sample.toVector, CsvWriter.Options.Defaults) == expected)
      },
      test("commentPrefix quotes only matching first field") {
        val opts = CsvWriter.Options(commentPrefix = Some("#"))
        val multiChar = CsvWriter.Options(commentPrefix = Some("//"))
        val emptyPrefix = CsvWriter.Options(commentPrefix = Some(""))
        val commaPrefix = CsvWriter.Options(commentPrefix = Some(",#"))
        val spanningPrefix = CsvWriter.Options(commentPrefix = Some("a,b"))

        assertTrue(
          CsvWriter.fieldsToLine(Nil, opts) == "",
          CsvWriter.fieldsToLine(List("#bob"), opts) == "\"#bob\"",
          CsvWriter.fieldsToLine(List("#bob", "#alice"), opts) == "\"#bob\",#alice",
          CsvWriter.fieldsToLine(List("bob", "#alice"), opts) == "bob,#alice",
          CsvWriter.fieldsToLine(List("//bob", "#alice"), multiChar) == "\"//bob\",#alice",
          CsvWriter.fieldsToLine(List("/bob", "//alice"), multiChar) == "/bob,//alice",
          CsvWriter.fieldsToLine(List("#bob", "alice"), emptyPrefix) == "#bob,alice",
          CsvWriter.fieldsToLine(List("", "#alice"), commaPrefix) == "\"\",#alice",
          CsvWriter.fieldsToLine(List(""), commaPrefix) == "",
          CsvWriter.fieldsToLine(List("a", "b"), spanningPrefix) == "\"a\",b",
        )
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
        val encoded = CsvWriter.encode(rows.iterator, CsvWriter.Options.Defaults).toList
        val expected = rows.map(r =>
          CsvWriter.fieldsToLine(CsvRecordEncoder[TestOptionalNestedObject].encode(r), CsvWriter.Options.Defaults),
        )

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
        assert(encodeOne("a")(using bad))(Assertion.throwsA[IllegalArgumentException])
      },
      test("commentPrefix quotes matching first field") {
        val opts = CsvWriter.Options(commentPrefix = Some("#"))
        val rows = List(TestCustomError("#bob", 1), TestCustomError("alice", 2))
        val encoded = CsvWriter.encode(rows.iterator, opts).toList
        val tupleEncoder = CsvRecordEncoder[String].product(CsvRecordEncoder[String])
        val tupleOpts = CsvWriter.Options(commentPrefix = Some(",#"))
        val tupleEncoded = CsvWriter.encode(Iterator(("", "#bob")), tupleOpts)(using tupleEncoder).toList

        assertTrue(
          encoded == List("\"#bob\",1", "alice,2"),
          tupleEncoded == List("\"\",#bob"),
        )
      },
    ),
    suite("encodeWithHeader")(
      test("rows with quoted header") {
        val rows = List(TestCustomError("a,b", 1), TestCustomError("plain", 2))
        val encoded = CsvWriter.encodeWithHeader(List("col,1", "col 2"), rows.iterator, CsvWriter.Options.Defaults).toList

        assertTrue(encoded == List("\"col,1\",col 2", "\"a,b\",1", "plain,2"))
      },
      test("empty rows still emits header") {
        val encoded = CsvWriter.encodeWithHeader(List("a", "b"), Iterator.empty[TestCustomError], CsvWriter.Options.Defaults).toList

        assertTrue(encoded == List("a,b"))
      },
      test("commentPrefix quotes matching header and rows") {
        val opts = CsvWriter.Options(commentPrefix = Some("#"))
        val rows = List(TestCustomError("#bob", 1), TestCustomError("alice", 2))
        val encoded = CsvWriter.encodeWithHeader(List("#name", "#id"), rows.iterator, opts).toList

        assertTrue(encoded == List("\"#name\",#id", "\"#bob\",1", "alice,2"))
      },
    ),
  )

  private def encodeOne[T](row: T)(using CsvRecordEncoder[T]): String =
    CsvWriter.encode(Iterator(row), CsvWriter.Options.Defaults).next()
}
