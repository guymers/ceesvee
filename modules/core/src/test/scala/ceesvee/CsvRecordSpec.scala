package ceesvee

import cats.syntax.apply.*
import ceesvee.test.illTyped
import zio.test.ZIOSpecDefault
import zio.test.assertCompletes
import zio.test.assertTrue

import java.net.URI
import java.time.ZoneId
import scala.collection.immutable.SortedMap
import scala.util.Try

object CsvRecordSpec extends ZIOSpecDefault {

  override val spec = suite("CsvRecord")(
    test("round-trips derived record") {
      val t = Test("a str", None, 123, 123.45f, bool = true, Some(5))
      val encoded = CsvRecordEncoder[Test].encode(t)
      val decoded = CsvRecordDecoder[Test].decode(encoded)
      assertTrue(decoded == Right(t))
    },
    suite("compose")(
      test("encodes and decodes composed records") {
        val t = Test("a str", None, 123, 123.45f, bool = true, Some(5))
        val tce = TestCustomError("another string", 456)
        val fields = Vector("a str", "", "123", "123.45", "true", "5", "another string", "456")

        val encoder = (Test.encoder, TestCustomError.encoder).tupled
        val encoded = encoder.encode((t, tce))

        val decoder = (Test.decoder, TestCustomError.decoder).tupled
        val decoded = decoder.decode(encoded)

        val decoderT = Test.decoder <* TestCustomError.decoder
        val decodedT = decoderT.decode(encoded)
        val decoderTCE = Test.decoder *> TestCustomError.decoder
        val decodedTCE = decoderTCE.decode(encoded)

        assertTrue(encoded == fields) &&
        assertTrue(decoded == Right((t, tce))) &&
        assertTrue(decodedT == Right(t)) &&
        assertTrue(decodedTCE == Right(tce))
      },
      test("shifts field error indices") {
        val fields = Vector("1", "x")
        val decoder = (CsvRecordDecoder[Int], CsvRecordDecoder[Int]).tupled
        assertTrue(decoder.decode(fields) == Left(CsvRecordDecoder.Errors(
          raw = fields,
          errors = SortedMap(
            1 -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error(
              "x",
              "invalid numeric value, required int",
            )),
          ),
          records = Nil,
        )))
      },
      test("shifts ap field error indices") {
        val fields = Vector("1", "x")
        val decoder = CsvRecordDecoder[Int].ap(CsvRecordDecoder[Int].map(i => (j: Int) => (i, j)))
        assertTrue(decoder.decode(fields) == Left(CsvRecordDecoder.Errors(
          raw = fields,
          errors = SortedMap(
            1 -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error(
              "x",
              "invalid numeric value, required int",
            )),
          ),
          records = Nil,
        )))
      },
      test("preserves record errors") {
        val fields = Vector("1", "2")
        val failing = CsvRecordDecoder[Int].emap[Int](_ => Left("always fails"))
        val decoder = (CsvRecordDecoder[Int], failing).tupled
        assertTrue(decoder.decode(fields) == Left(CsvRecordDecoder.Errors(
          raw = fields,
          errors = SortedMap.empty,
          records = List(CsvRecordDecoder.Errors.Record("always fails")),
        )))
      },
      test("accumulates field errors from both sides") {
        val fields = Vector("a", "b")
        val tupled = (CsvRecordDecoder[Int], CsvRecordDecoder[Boolean]).tupled
        val applied = CsvRecordDecoder[Boolean].ap(CsvRecordDecoder[Int].map(i => (b: Boolean) => (i, b)))
        val expected = Left(CsvRecordDecoder.Errors(
          raw = fields,
          errors = SortedMap(
            0 -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error(
              "a",
              "invalid numeric value, required int",
            )),
            1 -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error(
              "b",
              "invalid boolean value valid values are 't','true','y','yes' and 'f','false','n','no'",
            )),
          ),
          records = Nil,
        ))
        assertTrue(tupled.decode(fields) == expected) &&
        assertTrue(applied.decode(fields) == expected)
      },
      test("accumulates record and field errors together") {
        val fields = Vector("1", "bad")
        val failing = CsvRecordDecoder[Int].emap[Int](_ => Left("bad first"))
        val decoder = (failing, CsvRecordDecoder[Int]).tupled
        assertTrue(decoder.decode(fields) == Left(CsvRecordDecoder.Errors(
          raw = fields,
          errors = SortedMap(
            1 -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error(
              "bad",
              "invalid numeric value, required int",
            )),
          ),
          records = List(CsvRecordDecoder.Errors.Record("bad first")),
        )))
      },
      test("preserves full raw row for custom decoder") {
        val custom = new CsvRecordDecoder[Int] {
          override val numFields = 1
          override def decode(fields: IndexedSeq[String]) =
            Left(CsvRecordDecoder.Errors(
              fields,
              SortedMap(0 -> CsvRecordDecoder.Errors.Field.Custom("bad custom")),
              Nil,
            ))
        }
        val fields = Vector("ok", "x", "extra")
        val tupled = (CsvRecordDecoder[String], custom).tupled
        val opt = CsvRecordDecoder.optional(using custom)
        val expectedCustom = CsvRecordDecoder.Errors.Field.Custom("bad custom")

        assertTrue(tupled.decode(fields) == Left(CsvRecordDecoder.Errors(
          raw = fields,
          errors = SortedMap(1 -> expectedCustom),
          records = Nil,
        ))) &&
        assertTrue(opt.decode(fields) == Left(CsvRecordDecoder.Errors(
          raw = fields,
          errors = SortedMap(0 -> expectedCustom),
          records = Nil,
        )))
      },
    ),
    suite("errors")(
      test("missing fields") {
        val fields = Vector("a str", "", "123", "123.45", "true")
        val result = CsvRecordDecoder[Test].decode(fields)
        assertTrue(result == Left(CsvRecordDecoder.Errors(
          raw = fields,
          errors = SortedMap(
            5 -> CsvRecordDecoder.Errors.Field.Missing,
          ),
          records = Nil,
        )))
      },
      test("invalid fields") {
        val fields = Vector("a str", "", "not int", "123.45", "not bool", "")
        val result = CsvRecordDecoder[Test].decode(fields)
        assertTrue(result == Left(CsvRecordDecoder.Errors(
          raw = fields,
          errors = SortedMap(
            2 -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error(
              "not int",
              "invalid numeric value, required int",
            )),
            4 -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error(
              "not bool",
              "invalid boolean value valid values are 't','true','y','yes' and 'f','false','n','no'",
            )),
          ),
          records = Nil,
        )))
      },
      test("truncates raw row in message") {
        val fields = Vector.fill(20)("0123456789")
        val message = CsvRecordDecoder[Test].decode(fields).swap.toOption.map(_.getMessage)

        assertTrue(message.exists(_.startsWith(s"Failed to decode ${fields.mkString(",").take(64)} because: ")))
      },
      test("truncates raw row preview without scanning past the preview limit") {
        val items = Vector.fill(100)("0123456789")
        var pulled = 0
        val countingFields = new Iterable[String] {
          override def iterator: Iterator[String] = items.iterator.map { s =>
            pulled += 1
            s
          }
        }

        val err = CsvRecordDecoder.Errors(
          countingFields,
          SortedMap(0 -> CsvRecordDecoder.Errors.Field.Custom("bad")),
          Nil,
        )
        val expected = s"Failed to decode ${items.mkString(",").take(64)} because: index 0 bad"

        assertTrue(
          err.getMessage == expected,
          pulled <= 7,
        )
      },
      test("preview matches mkString truncation at boundaries and with oversized fields") {
        val empty = Nil
        val singleEmpty = List("")
        val multipleEmpty = List("", "", "")
        val atBoundaryMinusOne = List("a" * 63, "b")
        val atBoundary = List("a" * 64, "b")
        val oversized = List("a" * 10000, "b" * 10000)

        assertTrue(
          ErrorPreview.formatFields(empty) == empty.mkString(",").take(64),
          ErrorPreview.formatFields(singleEmpty) == singleEmpty.mkString(",").take(64),
          ErrorPreview.formatFields(multipleEmpty) == multipleEmpty.mkString(",").take(64),
          ErrorPreview.formatFields(atBoundaryMinusOne) == atBoundaryMinusOne.mkString(",").take(64),
          ErrorPreview.formatFields(atBoundary) == atBoundary.mkString(",").take(64),
          ErrorPreview.formatFields(oversized) == oversized.mkString(",").take(64),
        )
      },
      test("does not repeat long invalid URI or ZoneId in message") {
        case class UriZone(uri: URI, zone: ZoneId) derives CsvRecordDecoder

        val longUri = "https:\\" + ("a" * 1000) + "URITAIL"
        val longZone = "A/" + ("B" * 1000) + "ZONETAIL"
        val message = CsvRecordDecoder[UriZone].decode(Vector(longUri, longZone)).swap.toOption.map(_.getMessage)

        assertTrue(
          message.exists(m => !m.contains("URITAIL") && !m.contains("ZONETAIL") && m.length < 400),
        )
      },
      test("formats error values with toString") {
        val record: CsvRecordDecoder.Errors.Error = CsvRecordDecoder.Errors.Record("bad record")
        val invalid: CsvRecordDecoder.Errors.Error =
          CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error("x", "bad int"))
        val custom: CsvRecordDecoder.Errors.Error = CsvRecordDecoder.Errors.Field.Custom("bad field")
        val missing: CsvRecordDecoder.Errors.Error = CsvRecordDecoder.Errors.Field.Missing

        assertTrue(record.toString == "bad record") &&
        assertTrue(invalid.toString == "Failed to decode x because: bad int") &&
        assertTrue(custom.toString == "bad field") &&
        assertTrue(missing.toString == "Missing field")
      },
      suite("custom")(
        test("simple") {
          val fields = Vector("a str", "0")
          val result = CsvRecordDecoder[TestCustomError].decode(fields)
          assertTrue(result == Left(CsvRecordDecoder.Errors(
            raw = fields,
            errors = SortedMap.empty,
            records = List(CsvRecordDecoder.Errors.Record("int cannot be 0")),
          )))
        },
        test("nested") {
          val fields = Vector("str", "a str", "0", "2")
          val result = CsvRecordDecoder[TestCustomErrorNested].decode(fields)
          assertTrue(result == Left(CsvRecordDecoder.Errors(
            raw = fields,
            errors = SortedMap.empty,
            records = List(CsvRecordDecoder.Errors.Record("int cannot be 0")),
          )))
        },
        test("multiple") {
          val fields = Vector("a str", "0", "b str", "0")
          val result = CsvRecordDecoder[TestCustomErrorPair].decode(fields)
          assertTrue(result == Left(CsvRecordDecoder.Errors(
            raw = fields,
            errors = SortedMap.empty,
            records = List(
              CsvRecordDecoder.Errors.Record("int cannot be 0"),
              CsvRecordDecoder.Errors.Record("int cannot be 0"),
            ),
          )))
        },
        test("emapAtIndex shifts nested indices") {
          val innerDecoder = CsvRecordDecoder.derived[TestCustomError].emapAtIndex { v =>
            if (v.int == 0) Left((1, "int cannot be 0"))
            else Right(v)
          }
          given CsvRecordDecoder[TestCustomError] = innerDecoder
          case class Outer(prefix: String, inner: TestCustomError) derives CsvRecordDecoder

          val standaloneFields = Vector("a", "0")
          val nestedFields = Vector("p", "a", "0")

          assertTrue(innerDecoder.decode(standaloneFields) == Left(CsvRecordDecoder.Errors(
            raw = standaloneFields,
            errors = SortedMap(1 -> CsvRecordDecoder.Errors.Field.Custom("int cannot be 0")),
            records = Nil,
          ))) &&
          assertTrue(CsvRecordDecoder[Outer].decode(nestedFields) == Left(CsvRecordDecoder.Errors(
            raw = nestedFields,
            errors = SortedMap(2 -> CsvRecordDecoder.Errors.Field.Custom("int cannot be 0")),
            records = Nil,
          )))
        },
      ),
    ),
    suite("nested optional object")(
      test("not present") {
        val t = TestOptionalNestedObject("a str", None, 1, None)
        val fields = Vector("a str", "", "", "", "", "", "", "1", "")
        val encoded = CsvRecordEncoder[TestOptionalNestedObject].encode(t)
        val decoded = CsvRecordDecoder[TestOptionalNestedObject].decode(fields)
        assertTrue(encoded == fields) && assertTrue(decoded == Right(t))
      },
      test("one field present") {
        val fields = Vector("a str", "inner str", "", "", "", "", "", "1", "")
        val result = CsvRecordDecoder[TestOptionalNestedObject].decode(fields)
        assertTrue(result == Left(CsvRecordDecoder.Errors(
          raw = fields,
          errors = SortedMap(
            3 -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error("", "invalid numeric value, required int")),
            4 -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error("", "invalid numeric value, required float")),
            5 -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error(
              "",
              "invalid boolean value valid values are 't','true','y','yes' and 'f','false','n','no'",
            )),
          ),
          records = Nil,
        )))
      },
      test("present") {
        val t = TestOptionalNestedObject(
          str = "a str",
          nested = Some(Test("a str", None, 123, 123.45f, bool = true, Some(5))),
          int = 1,
          intOpt = None,
        )
        val fields = Vector("a str", "a str", "", "123", "123.45", "true", "5", "1", "")
        val encoded = CsvRecordEncoder[TestOptionalNestedObject].encode(t)
        val decoded = CsvRecordDecoder[TestOptionalNestedObject].decode(fields)
        assertTrue(encoded == fields) && assertTrue(decoded == Right(t))
      },
      test("ignores extra trailing fields when None") {
        val fields = Vector("", "", "extra")
        val decoded = CsvRecordDecoder[Option[TestCustomError]].decode(fields)
        assertTrue(decoded == Right(None))
      },
    ),
    suite("custom encoder")(
      test("composed in derived and product encoders") {
        val custom = new CsvRecordEncoder[(String, Int)] {
          override val numFields = 2
          override def encode(a: (String, Int)) = Vector(a._1, a._2.toString)
        }
        given CsvRecordEncoder[(String, Int)] = custom

        case class Wrapper(prefix: String, pair: (String, Int), suffix: Option[(String, Int)]) derives CsvRecordEncoder

        val derived = CsvRecordEncoder[Wrapper].encode(Wrapper("start", ("mid", 1), Some(("end", 2))))
        val derivedNone = CsvRecordEncoder[Wrapper].encode(Wrapper("start", ("mid", 1), None))
        val tupled = (CsvRecordEncoder[String], custom, CsvRecordEncoder[Int]).tupled.encode(("a", ("b", 2), 3))

        assertTrue(derived == Vector("start", "mid", "1", "end", "2")) &&
        assertTrue(derivedNone == Vector("start", "mid", "1", "", "")) &&
        assertTrue(tupled == Vector("a", "b", "2", "3"))
      },
      test("rejects fewer fields than numFields") {
        val tooShort = new CsvRecordEncoder[String] {
          override val numFields = 2
          override def encode(a: String) = Vector(a)
        }
        val composed = (tooShort, CsvRecordEncoder[Int]).tupled
        val result = Try(composed.encode(("a", 1)))

        assertTrue(result.failed.toOption.exists {
          case e: IllegalArgumentException => e.getMessage.contains("returned 1 fields, expected 2")
          case _ => false
        })
      },
      test("rejects more fields than numFields") {
        val tooLong = new CsvRecordEncoder[String] {
          override val numFields = 1
          override def encode(a: String) = Vector(a, "extra")
        }
        val composed = (tooLong, CsvRecordEncoder[Int]).tupled
        val result = Try(composed.encode(("a", 1)))

        assertTrue(result.failed.toOption.exists {
          case e: IllegalArgumentException => e.getMessage.contains("returned 2 fields, expected 1")
          case _ => false
        })
      },
    ),
    suite("derive")(
      test("rejects nested Option field") {
        illTyped(""" CsvRecordDecoder[Option[Option[String]]] """)
        illTyped(""" CsvRecordEncoder[Option[Option[String]]] """)
        assertCompletes
      },
      test("rejects nested Option case class") {
        illTyped(""" CsvRecordDecoder[Option[Option[Test]]] """)
        illTyped(""" CsvRecordEncoder[Option[Option[Test]]] """)
        assertCompletes
      },
      test("respects custom CsvFieldDecoder for cached primitive types") {
        given CsvFieldDecoder[Boolean] = CsvFieldDecoder.instance {
          case "1" => Right(true)
          case "0" => Right(false)
          case s => Left(CsvFieldDecoder.Error(s, "expected 0 or 1"))
        }
        given CsvFieldDecoder[Int] = CsvFieldDecoder.int.map(_ * 10)
        given CsvFieldDecoder[String] = CsvFieldDecoder.string.map(_.toUpperCase)

        case class CustomRow(flag: Boolean, optFlag: Option[Boolean], count: Int, name: String) derives CsvRecordDecoder

        val decoded = CsvRecordDecoder[CustomRow].decode(Vector("1", "0", "3", "abc"))
        val decodedNone = CsvRecordDecoder[CustomRow].decode(Vector("0", "", "2", "hi"))
        val invalid = CsvRecordDecoder[CustomRow].decode(Vector("true", "", "2", "hi"))

        assertTrue(decoded == Right(CustomRow(true, Some(false), 30, "ABC"))) &&
        assertTrue(decodedNone == Right(CustomRow(false, None, 20, "HI"))) &&
        assertTrue(invalid.isLeft)
      },
      test("respects custom CsvFieldEncoder for cached primitive types") {
        given CsvFieldEncoder[Boolean] = CsvFieldEncoder.instance(if (_) "1" else "0")
        given CsvFieldEncoder[Int] = CsvFieldEncoder.instance(i => s"#$i")
        given CsvFieldEncoder[String] = CsvFieldEncoder.instance(_.toUpperCase)

        case class CustomRow(flag: Boolean, optFlag: Option[Boolean], count: Int, name: String) derives CsvRecordEncoder

        val encoded = CsvRecordEncoder[CustomRow].encode(CustomRow(true, Some(false), 3, "abc"))
        val encodedNone = CsvRecordEncoder[CustomRow].encode(CustomRow(false, None, 2, "hi"))

        assertTrue(encoded == Vector("1", "0", "#3", "ABC")) &&
        assertTrue(encodedNone == Vector("0", "", "#2", "HI"))
      },
      test("respects custom CsvRecordDecoder for Option fields with a CsvFieldDecoder") {
        given CsvRecordDecoder[Int] = CsvRecordDecoder.fieldInt.emap { i =>
          if (i > 0) Right(i) else Left("must be positive")
        }
        given CsvRecordDecoder[java.time.LocalDate] = CsvRecordDecoder.field[java.time.LocalDate].emap { d =>
          if (d.getYear >= 2000) Right(d) else Left("too old")
        }

        case class CustomOptRow(count: Option[Int], date: Option[java.time.LocalDate]) derives CsvRecordDecoder

        val valid = CsvRecordDecoder[CustomOptRow].decode(Vector("5", "2024-01-02"))
        val empty = CsvRecordDecoder[CustomOptRow].decode(Vector("", ""))
        val invalid = CsvRecordDecoder[CustomOptRow].decode(Vector("-1", "1999-12-31"))

        assertTrue(valid == Right(CustomOptRow(Some(5), Some(java.time.LocalDate.of(2024, 1, 2))))) &&
        assertTrue(empty == Right(CustomOptRow(None, None))) &&
        assertTrue(invalid == Left(CsvRecordDecoder.Errors(
          raw = Vector("-1", "1999-12-31"),
          errors = SortedMap.empty,
          records = List(
            CsvRecordDecoder.Errors.Record("must be positive"),
            CsvRecordDecoder.Errors.Record("too old"),
          ),
        )))
      },
      test("decodes empty field as None without invoking custom CsvRecordDecoder") {
        var called = false
        given CsvRecordDecoder[String] = CsvRecordDecoder.fieldString.emap { s =>
          called = true
          if (s.nonEmpty) Right(s) else Left("must not be empty")
        }

        val empty = CsvRecordDecoder[Option[String]].decode(Vector(""))
        val calledOnEmpty = called
        val present = CsvRecordDecoder[Option[String]].decode(Vector("value"))
        val calledOnPresent = called

        assertTrue(empty == Right(None)) &&
        assertTrue(!calledOnEmpty) &&
        assertTrue(present == Right(Some("value"))) &&
        assertTrue(calledOnPresent)
      },
      test("reuses cached field codecs for default CsvFieldDecoder and CsvFieldEncoder") {
        assertTrue(CsvRecordDecoder[String] eq CsvRecordDecoder.fieldString) &&
        assertTrue(CsvRecordDecoder[Boolean] eq CsvRecordDecoder.fieldBoolean) &&
        assertTrue(CsvRecordDecoder[Int] eq CsvRecordDecoder.fieldInt) &&
        assertTrue(CsvRecordDecoder[Long] eq CsvRecordDecoder.fieldLong) &&
        assertTrue(CsvRecordDecoder[Float] eq CsvRecordDecoder.fieldFloat) &&
        assertTrue(CsvRecordDecoder[Double] eq CsvRecordDecoder.fieldDouble) &&
        assertTrue(CsvRecordDecoder[Option[String]] eq CsvRecordDecoder.fieldOptionalString) &&
        assertTrue(CsvRecordDecoder[Option[Boolean]] eq CsvRecordDecoder.fieldOptionalBoolean) &&
        assertTrue(CsvRecordDecoder[Option[Int]] eq CsvRecordDecoder.fieldOptionalInt) &&
        assertTrue(CsvRecordDecoder[Option[Long]] eq CsvRecordDecoder.fieldOptionalLong) &&
        assertTrue(CsvRecordDecoder[Option[Float]] eq CsvRecordDecoder.fieldOptionalFloat) &&
        assertTrue(CsvRecordDecoder[Option[Double]] eq CsvRecordDecoder.fieldOptionalDouble) &&
        assertTrue(CsvRecordEncoder[String] eq CsvRecordEncoder.fieldString) &&
        assertTrue(CsvRecordEncoder[Boolean] eq CsvRecordEncoder.fieldBoolean) &&
        assertTrue(CsvRecordEncoder[Int] eq CsvRecordEncoder.fieldInt) &&
        assertTrue(CsvRecordEncoder[Long] eq CsvRecordEncoder.fieldLong) &&
        assertTrue(CsvRecordEncoder[Float] eq CsvRecordEncoder.fieldFloat) &&
        assertTrue(CsvRecordEncoder[Double] eq CsvRecordEncoder.fieldDouble)
      },
      test("does not reuse cached field codecs for custom CsvFieldDecoder and CsvFieldEncoder") {
        given CsvFieldDecoder[String] = CsvFieldDecoder.string.map(identity)
        given CsvFieldDecoder[Boolean] = CsvFieldDecoder.boolean.map(identity)
        given CsvFieldDecoder[Int] = CsvFieldDecoder.int.map(identity)
        given CsvFieldDecoder[Long] = CsvFieldDecoder.long.map(identity)
        given CsvFieldDecoder[Float] = CsvFieldDecoder.float.map(identity)
        given CsvFieldDecoder[Double] = CsvFieldDecoder.double.map(identity)

        given CsvFieldEncoder[String] = CsvFieldEncoder.string.contramap(identity)
        given CsvFieldEncoder[Boolean] = CsvFieldEncoder.boolean.contramap(identity)
        given CsvFieldEncoder[Int] = CsvFieldEncoder.int.contramap(identity)
        given CsvFieldEncoder[Long] = CsvFieldEncoder.long.contramap(identity)
        given CsvFieldEncoder[Float] = CsvFieldEncoder.float.contramap(identity)
        given CsvFieldEncoder[Double] = CsvFieldEncoder.double.contramap(identity)

        assertTrue(CsvRecordDecoder[String] ne CsvRecordDecoder.fieldString) &&
        assertTrue(CsvRecordDecoder[Boolean] ne CsvRecordDecoder.fieldBoolean) &&
        assertTrue(CsvRecordDecoder[Int] ne CsvRecordDecoder.fieldInt) &&
        assertTrue(CsvRecordDecoder[Long] ne CsvRecordDecoder.fieldLong) &&
        assertTrue(CsvRecordDecoder[Float] ne CsvRecordDecoder.fieldFloat) &&
        assertTrue(CsvRecordDecoder[Double] ne CsvRecordDecoder.fieldDouble) &&
        assertTrue(CsvRecordDecoder[Option[String]] ne CsvRecordDecoder.fieldOptionalString) &&
        assertTrue(CsvRecordDecoder[Option[Boolean]] ne CsvRecordDecoder.fieldOptionalBoolean) &&
        assertTrue(CsvRecordDecoder[Option[Int]] ne CsvRecordDecoder.fieldOptionalInt) &&
        assertTrue(CsvRecordDecoder[Option[Long]] ne CsvRecordDecoder.fieldOptionalLong) &&
        assertTrue(CsvRecordDecoder[Option[Float]] ne CsvRecordDecoder.fieldOptionalFloat) &&
        assertTrue(CsvRecordDecoder[Option[Double]] ne CsvRecordDecoder.fieldOptionalDouble) &&
        assertTrue(CsvRecordEncoder[String] ne CsvRecordEncoder.fieldString) &&
        assertTrue(CsvRecordEncoder[Boolean] ne CsvRecordEncoder.fieldBoolean) &&
        assertTrue(CsvRecordEncoder[Int] ne CsvRecordEncoder.fieldInt) &&
        assertTrue(CsvRecordEncoder[Long] ne CsvRecordEncoder.fieldLong) &&
        assertTrue(CsvRecordEncoder[Float] ne CsvRecordEncoder.fieldFloat) &&
        assertTrue(CsvRecordEncoder[Double] ne CsvRecordEncoder.fieldDouble)
      },
    ),
  )
}

case class TestCustomError(
  str: String,
  int: Int,
)
object TestCustomError {
  given decoder: CsvRecordDecoder[TestCustomError] = CsvRecordDecoder.derived[TestCustomError].emap { v =>
    if (v.int == 0) Left("int cannot be 0")
    else Right(v)
  }
  given encoder: CsvRecordEncoder[TestCustomError] = CsvRecordEncoder.derived
}

case class TestCustomErrorNested(
  str: String,
  inner: TestCustomError,
  int: Int,
) derives CsvRecordDecoder

case class TestCustomErrorPair(
  first: TestCustomError,
  second: TestCustomError,
) derives CsvRecordDecoder

case class TestOptionalNestedObject(
  str: String,
  nested: Option[Test],
  int: Int,
  intOpt: Option[Int],
) derives CsvRecordDecoder, CsvRecordEncoder
