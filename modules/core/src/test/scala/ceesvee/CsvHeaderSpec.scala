package ceesvee

import ceesvee.test.illTyped
import zio.test.ZIOSpecDefault
import zio.test.assertCompletes
import zio.test.assertTrue

import scala.collection.immutable.SortedMap
import scala.util.Try

object CsvHeaderSpec extends ZIOSpecDefault {

  private val header = CsvHeader.create(::("a", List("b", "c")))(using Test.decoder)

  override val spec = suite("CsvHeader")(
    suite("missing headers")(
      test("reports missing headers") {
        val result = header.create(List("b"))
        assertTrue(result == Left(CsvHeader.MissingHeaders(::("a", List("c")))))
      },
      test("sorted regardless of declaration order") {
        val unsortedHeader = CsvHeader.create[Test](::("c", List("a", "b")))(using Test.decoder)
        val fromCreate = unsortedHeader.create(Nil)
        val fromHeaders = CsvHeader.MissingHeaders.from(::("c", List("a", "b")))

        assertTrue(fromCreate == Left(CsvHeader.MissingHeaders(::("a", List("b", "c"))))) &&
        assertTrue(fromHeaders == CsvHeader.MissingHeaders(::("a", List("b", "c")))) &&
        assertTrue(fromHeaders.getMessage == "Missing headers: a, b, c")
      },
    ),
    suite("duplicates")(
      test("first column wins") {
        val decoder = header.create(List("a", "a", "b", "c")).toOption.get
        val row = Vector("first", "second", "1", "true")

        assertTrue(decoder.withHeaders(row) == Map("a" -> "first", "b" -> "1", "c" -> "true")) &&
        assertTrue(decoder.decode(row) == Right(Test("first", 1, c = true)))
      },
      test("first column wins when reordered") {
        val decoder = header.create(List("b", "a", "a", "c")).toOption.get
        val row = Vector("1", "first", "second", "true")

        assertTrue(decoder.withHeaders(row) == Map("a" -> "first", "b" -> "1", "c" -> "true")) &&
        assertTrue(decoder.decode(row) == Right(Test("first", 1, c = true)))
      },
      test("rejects duplicate expected headers") {
        val result = Try(CsvHeader.create(::("a", List("a", "c")))(using Test.decoder))

        assertTrue(result.failed.toOption.exists {
          case e: IllegalArgumentException => e.getMessage.contains("Duplicate headers: a")
          case _ => false
        })
      },
    ),
    suite("decode")({
      val headers = List("_a", "a", "_b", "b", "_c", "c", "_d")
      val decoder = header.create(headers).toOption.get

      test("valid row") {
        val row = Vector("", "str", "", "1", "", "true", "")
        val map = decoder.withHeaders(row)
        val result = decoder.decode(row)
        assertTrue(map == Map("a" -> "str", "b" -> "1", "c" -> "true")) &&
        assertTrue(result == Right(Test("str", 1, c = true)))
      } ::
      test("invalid row") {
        val row = Vector("", "str", "", "invalid", "", "true", "")
        val map = decoder.withHeaders(row)
        val result = decoder.decode(row)
        assertTrue(map == Map("a" -> "str", "b" -> "invalid", "c" -> "true")) &&
        assertTrue(result == Left(CsvHeader.Errors(
          map,
          SortedMap(
            "b" -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error(
              "invalid",
              "invalid numeric value, required int",
            )),
          ),
          Nil,
        )))
      } :: Nil
    }*),
    suite("custom errors")(
      test("emap reports against record") {
        val recordDecoder = CsvRecordDecoder[Int].emap(i => if (i > 0) Right(i) else Left("must be positive"))
        val header = CsvHeader.create(::("a", Nil))(using recordDecoder).create(List("a")).toOption.get

        val result = header.decode(Vector("-1"))
        assertTrue(result == Left(CsvHeader.Errors(
          Map("a" -> "-1"),
          SortedMap.empty,
          List(CsvRecordDecoder.Errors.Record("must be positive")),
        ))) &&
        assertTrue(result.swap.toOption.exists(_.getMessage.endsWith("because: record must be positive")))
      },
      test("emapAtIndex maps field indices to header names") {
        val decoder = Test.decoder.emapAtIndex { t =>
          if (t.b < 0) Left((1, "b must be non-negative"))
          else if (t.b == 98) Left((-1, "negative index"))
          else if (t.b == 99) Left((5, "out of bounds"))
          else Right(t)
        }
        val h = CsvHeader.create(::("a", List("b", "c")))(using decoder)
          .create(List("b", "c", "a"))
          .toOption
          .get

        assertTrue(h.decode(Vector("-1", "true", "s")) == Left(CsvHeader.Errors(
          Map("a" -> "s", "b" -> "-1", "c" -> "true"),
          SortedMap("b" -> CsvRecordDecoder.Errors.Field.Custom("b must be non-negative")),
          Nil,
        ))) &&
        assertTrue(h.decode(Vector("98", "true", "s")) == Left(CsvHeader.Errors(
          Map("a" -> "s", "b" -> "98", "c" -> "true"),
          SortedMap("<-1>" -> CsvRecordDecoder.Errors.Field.Custom("negative index")),
          Nil,
        ))) &&
        assertTrue(h.decode(Vector("99", "true", "s")) == Left(CsvHeader.Errors(
          Map("a" -> "s", "b" -> "99", "c" -> "true"),
          SortedMap("<5>" -> CsvRecordDecoder.Errors.Field.Custom("out of bounds")),
          Nil,
        )))
      },
    ),
    suite("short rows")({
      val inOrder = header.create(List("a", "b", "c")).toOption.get
      val reordered = header.create(List("b", "a", "c")).toOption.get

      test("in header order") {
        val row = Vector("str", "1")
        assertTrue(inOrder.decode(row) == Left(CsvHeader.Errors(
          Map("a" -> "str", "b" -> "1"),
          SortedMap("c" -> CsvRecordDecoder.Errors.Field.Missing),
          Nil,
        )))
      } ::
      test("reordered header") {
        val row = Vector("1", "str")
        assertTrue(reordered.decode(row) == Left(CsvHeader.Errors(
          Map("a" -> "str", "b" -> "1"),
          SortedMap("c" -> CsvRecordDecoder.Errors.Field.Missing),
          Nil,
        )))
      } ::
      test("missing field not last in header") {
        val decoder = header.create(List("b", "c", "a")).toOption.get
        val row = Vector("1", "true")
        assertTrue(decoder.decode(row) == Left(CsvHeader.Errors(
          Map("b" -> "1", "c" -> "true"),
          SortedMap("a" -> CsvRecordDecoder.Errors.Field.Missing),
          Nil,
        )))
      } ::
      test("missing and invalid fields together") {
        val row = Vector("nope", "str")
        assertTrue(reordered.decode(row) == Left(CsvHeader.Errors(
          Map("a" -> "str", "b" -> "nope"),
          SortedMap(
            "b" -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error(
              "nope",
              "invalid numeric value, required int",
            )),
            "c" -> CsvRecordDecoder.Errors.Field.Missing,
          ),
          Nil,
        )))
      } ::
      test("skips emap on missing field") {
        val emapDecoder = Test.decoder.emap { t =>
          if (t.a.isEmpty) Left("a cannot be empty")
          else Right(t)
        }
        val header = CsvHeader.create(::("a", List("b", "c")))(using emapDecoder)
          .create(List("b", "c", "a"))
          .toOption
          .get

        val shortRow = Vector("1", "true")
        val emptyFieldRow = Vector("1", "true", "")

        assertTrue(header.decode(shortRow) == Left(CsvHeader.Errors(
          Map("b" -> "1", "c" -> "true"),
          SortedMap("a" -> CsvRecordDecoder.Errors.Field.Missing),
          Nil,
        ))) &&
        assertTrue(header.decode(emptyFieldRow) == Left(CsvHeader.Errors(
          Map("a" -> "", "b" -> "1", "c" -> "true"),
          SortedMap.empty,
          List(CsvRecordDecoder.Errors.Record("a cannot be empty")),
        )))
      } ::
      test("optional nested record reports missing field") {
        case class Inner(x: Int, y: String) derives CsvRecordDecoder
        case class Outer(a: String, inner: Option[Inner]) derives CsvRecordDecoder

        val h = CsvHeader.create[Outer](::("a", List("x", "y")))
          .create(List("x", "a", "y"))
          .toOption
          .get

        assertTrue(h.decode(Vector("", "")) == Left(CsvHeader.Errors(
          Map("a" -> "", "x" -> ""),
          SortedMap(
            "x" -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error(
              "",
              "invalid numeric value, required int",
            )),
            "y" -> CsvRecordDecoder.Errors.Field.Missing,
          ),
          Nil,
        ))) &&
        assertTrue(h.decode(Vector("", "val", "")) == Right(Outer("val", None)))
      } ::
      test("custom decoder reports missing optional column on short row") {
        given CsvRecordDecoder[String] = new CsvRecordDecoder[String] {
          override val numFields = 1
          override def decode(fields: IndexedSeq[String]) = Right(fields.headOption.getOrElse("<none>"))
        }
        case class Row(a: String, o: Option[String]) derives CsvRecordDecoder

        val inOrderRow = CsvHeader.create[Row](::("a", List("o"))).create(List("a", "o")).toOption.get
        val reorderedRow = CsvHeader.create[Row](::("a", List("o"))).create(List("a", "extra", "o")).toOption.get

        assertTrue(inOrderRow.decode(Vector("v")) == Left(CsvHeader.Errors(
          Map("a" -> "v"),
          SortedMap("o" -> CsvRecordDecoder.Errors.Field.Missing),
          Nil,
        ))) &&
        assertTrue(reorderedRow.decode(Vector("v", "x")) == Left(CsvHeader.Errors(
          Map("a" -> "v"),
          SortedMap("o" -> CsvRecordDecoder.Errors.Field.Missing),
          Nil,
        )))
      } ::
      test("custom decoder does not see missing sentinel as empty string") {
        given CsvRecordDecoder[String] = new CsvRecordDecoder[String] {
          override val numFields = 1
          override def decode(fields: IndexedSeq[String]) = {
            val s = fields.headOption.getOrElse("")
            if (s.isEmpty) Left(CsvRecordDecoder.Errors(fields, SortedMap.empty, List(CsvRecordDecoder.Errors.Record("empty"))))
            else Right(s)
          }
        }
        case class Row(a: String, o: Option[String]) derives CsvRecordDecoder

        val h = CsvHeader.create[Row](::("a", List("o"))).create(List("o", "a")).toOption.get

        assertTrue(h.decode(Vector("valO")) == Left(CsvHeader.Errors(
          Map("o" -> "valO"),
          SortedMap("a" -> CsvRecordDecoder.Errors.Field.Missing),
          Nil,
        ))) &&
        assertTrue(h.decode(Vector("valO", "")) == Left(CsvHeader.Errors(
          Map("a" -> "", "o" -> "valO"),
          SortedMap.empty,
          List(CsvRecordDecoder.Errors.Record("empty")),
        )))
      } :: Nil
    }*),
    suite("from tuple")(
      test("rejects empty tuple at compile time") {
        illTyped(""" CsvHeader.createFromTuple(EmptyTuple)(using CsvRecordDecoder[Test]) """)
        assertCompletes
      },
      test("rejects non-String element at compile time") {
        illTyped(""" CsvHeader.createFromTuple(("str", 1))(using CsvRecordDecoder[Test]) """)
        assertCompletes
      },
      test("valid") {
        val tupleHeader = CsvHeader.createFromTuple(("a", "b", "c"))(using Test.decoder)
        val decoder = tupleHeader.create(List("a", "b", "c")).toOption.get

        val row = Vector("str", "1", "true")
        val map = decoder.withHeaders(row)
        val result = decoder.decode(row)
        assertTrue(map == Map("a" -> "str", "b" -> "1", "c" -> "true")) &&
        assertTrue(result == Right(Test("str", 1, c = true)))
      },
      test("rejects wrong header count") {
        val result = Try(CsvHeader.createFromTuple(("str", "int"))(using Test.decoder))

        assertTrue(result.failed.toOption.exists {
          case e: IllegalArgumentException => e.getMessage.contains("Expected 3 headers, got 2")
          case _ => false
        })
      },
    ),
  )

  case class Test(
    a: String,
    b: Int,
    c: Boolean,
  )
  object Test {
    given decoder: CsvRecordDecoder[Test] = CsvRecordDecoder.derived
  }
}
