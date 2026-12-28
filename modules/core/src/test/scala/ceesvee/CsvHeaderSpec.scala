package ceesvee

import ceesvee.test.illTyped
import zio.test.ZIOSpecDefault
import zio.test.assertCompletes
import zio.test.assertTrue

import java.net.URI
import java.time.ZoneId
import scala.collection.immutable.AbstractMap
import scala.collection.immutable.ListMap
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
      } ::
      test("long invalid URI and ZoneId do not repeat input in message") {
        case class UriZone(uri: URI, zone: ZoneId) derives CsvRecordDecoder

        val h = CsvHeader.create[UriZone](::("uri", List("zone")))
          .create(List("uri", "zone"))
          .toOption
          .get
        val longUri = "https:\\" + ("a" * 1000) + "URITAIL"
        val longZone = "A/" + ("B" * 1000) + "ZONETAIL"
        val message = h.decode(Vector(longUri, longZone)).swap.toOption.map(_.getMessage)

        assertTrue(
          message.exists(m => !m.contains("URITAIL") && !m.contains("ZONETAIL") && m.length < 400),
        )
      } ::
      test("truncates raw map preview without scanning past the preview limit") {
        val entries = (0 until 100).map(i => s"col$i" -> ("v" * 20)).toList
        var pulled = 0
        val countingMap = new AbstractMap[String, String] {
          private val underlying = ListMap.from(entries)
          override def get(key: String): Option[String] = underlying.get(key)
          override def removed(key: String): Map[String, String] = underlying.removed(key)
          override def updated[V1 >: String](key: String, value: V1): Map[String, V1] = underlying.updated(key, value)
          override def iterator: Iterator[(String, String)] = underlying.iterator.map { entry =>
            pulled += 1
            entry
          }
        }

        val err = CsvHeader.Errors(
          countingMap,
          SortedMap("col0" -> CsvRecordDecoder.Errors.Field.Custom("bad")),
          Nil,
        )
        val expected = s"Failed to decode ${entries.map { case (k, v) => s"$k -> $v" }.mkString(",").take(64)} because: column col0 bad"

        assertTrue(
          err.getMessage == expected,
          pulled <= 4,
        )
      } ::
      test("preview matches mkString truncation at boundaries and with oversized fields") {
        val empty = ListMap.empty[String, String]
        val single = ListMap("a" -> "1")
        val atBoundaryMinusOne = ListMap("a" -> ("x" * 58), "b" -> "next")
        val atBoundary = ListMap("a" -> ("x" * 59), "b" -> "next")
        val splitArrow = ListMap("k" * 62 -> "val")
        val oversized = ListMap("a" -> ("x" * 10000), "b" -> "invalid")

        assertTrue(
          ErrorPreview.formatMap(empty) == empty.mkString(",").take(64),
          ErrorPreview.formatMap(single) == single.mkString(",").take(64),
          ErrorPreview.formatMap(atBoundaryMinusOne) == atBoundaryMinusOne.mkString(",").take(64),
          ErrorPreview.formatMap(atBoundary) == atBoundary.mkString(",").take(64),
          ErrorPreview.formatMap(splitArrow) == splitArrow.mkString(",").take(64),
          ErrorPreview.formatMap(oversized) == oversized.mkString(",").take(64),
        )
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
      test("custom decoder does not see missing field as empty string") {
        val custom = new CsvRecordDecoder[(String, String)] {
          override val numFields = 2
          override def decode(fields: IndexedSeq[String]) = {
            if (fields.length < 2) {
              Left(CsvRecordDecoder.Errors(fields, SortedMap(1 -> CsvRecordDecoder.Errors.Field.Missing), Nil))
            } else if (fields(0).isEmpty) {
              Left(CsvRecordDecoder.Errors(
                fields,
                SortedMap.empty,
                List(CsvRecordDecoder.Errors.Record("first cannot be empty")),
              ))
            } else {
              Right((fields(0), fields(1)))
            }
          }
        }

        val h = CsvHeader.create(::("a", List("b")))(using custom)
          .create(List("b", "a")).toOption.get

        val composed = custom.product(CsvRecordDecoder[Int])
        val composedHeader = CsvHeader.create(::("a", List("b", "c")))(using composed)
          .create(List("b", "c", "a")).toOption.get

        assertTrue(h.decode(Vector("valB")) == Left(CsvHeader.Errors(
          Map("b" -> "valB"),
          SortedMap("a" -> CsvRecordDecoder.Errors.Field.Missing),
          Nil,
        ))) &&
        assertTrue(h.decode(Vector("valB", "")) == Left(CsvHeader.Errors(
          Map("a" -> "", "b" -> "valB"),
          SortedMap.empty,
          List(CsvRecordDecoder.Errors.Record("first cannot be empty")),
        ))) &&
        assertTrue(composedHeader.decode(Vector("valB", "nope")) == Left(CsvHeader.Errors(
          Map("b" -> "valB", "c" -> "nope"),
          SortedMap(
            "a" -> CsvRecordDecoder.Errors.Field.Missing,
            "c" -> CsvRecordDecoder.Errors.Field.Invalid(CsvFieldDecoder.Error(
              "nope",
              "invalid numeric value, required int",
            )),
          ),
          Nil,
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
    suite("wide and colliding headers")(
      test("handles many colliding header names without quadratic degradation") {
        val colliding = (0 until 16).foldLeft(Vector("")) { (acc, _) =>
          acc.flatMap(s => Vector(s + "Aa", s + "BB"))
        }
        val expected = colliding.takeRight(3)
        val collidingHeader = CsvHeader.create(::(expected(0), List(expected(1), expected(2))))(using Test.decoder)

        val decoder = collidingHeader.create(colliding).toOption.get
        val row = Vector.fill(colliding.length - 3)("") ++ Vector("str", "1", "true")

        val missing = header.create(colliding :+ "b")

        assertTrue(
          colliding.length == 65536,
          colliding.map(_.hashCode).distinct.length == 1,
          decoder.decode(row) == Right(Test("str", 1, c = true)),
          missing == Left(CsvHeader.MissingHeaders(::("a", List("c")))),
        )
      },
      test("stops scanning header fields once all expected headers are found") {
        var pulled = 0
        val fields = new Iterable[String] {
          override def iterator: Iterator[String] = List("b", "a", "c", "d", "e").iterator.map { f =>
            pulled += 1
            f
          }
        }

        val decoder = header.create(fields).toOption.get
        val row = Vector("1", "str", "true", "extra1", "extra2")

        assertTrue(
          pulled == 3,
          decoder.decode(row) == Right(Test("str", 1, c = true)),
        )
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
