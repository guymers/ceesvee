package ceesvee

import zio.test.Assertion
import zio.test.ZIOSpecDefault
import zio.test.assert
import zio.test.assertTrue

import scala.collection.immutable.SortedMap
import scala.util.Try

object CsvReaderSpec extends ZIOSpecDefault {

  private val header = CsvHeader.create[Row](::("a", List("b", "c")))
  private val options = CsvReader.Options.Defaults

  override val spec = suite("CsvReader")(
    suite("options")(
      test("rejects negative maximumLineLength") {
        assert(CsvReader.Options.Defaults.copy(maximumLineLength = -1))(Assertion.throwsA[IllegalArgumentException])
      },
      test("rejects invalid commentPrefix") {
        assert(CsvReader.Options.Defaults.copy(commentPrefix = Some("\"")))(Assertion.throwsA[IllegalArgumentException]) &&
        assert(CsvReader.Options.Defaults.copy(commentPrefix = Some("#\n")))(Assertion.throwsA[IllegalArgumentException]) &&
        assert(CsvReader.Options.Defaults.copy(commentPrefix = Some(" #")))(Assertion.throwsA[IllegalArgumentException])
      },
    ),
    suite("decode")(
      test("valid and invalid rows") {
        val result = CsvReader.decode[Row](Iterator("s,1,true\nbad,nope,true"), options).toList
        val expectedError = CsvRecordDecoder.Errors(
          raw = Vector("bad", "nope", "true"),
          errors = SortedMap(
            1 -> CsvRecordDecoder.Errors.Field.Invalid(
              CsvFieldDecoder.Error("nope", "invalid numeric value, required int"),
            ),
          ),
          records = Nil,
        )

        assertTrue(result == List(Right(Row("s", 1, true)), Left(expectedError)))
      },
      test("skips blank and comment lines") {
        val opts = options.copy(skipBlankRows = true, commentPrefix = Some("#"))
        val result = CsvReader.decode[Row](Iterator("\n# header comment\ns,1,true\n \n"), opts).toList

        assertTrue(result == List(Right(Row("s", 1, true))))
      },
      test("throws LineTooLong") {
        val shortOptions = options.copy(maximumLineLength = 3)
        val result = Try(CsvReader.decode[Row](Iterator("s,1,true"), shortOptions).toList)

        assertTrue(result.failed.toOption.contains(CsvParser.Error.LineTooLong(3)))
      },
      test("rejects oversized BigInt and BigDecimal fields with raised maximumLineLength") {
        case class BigRow(description: String, count: BigInt, amount: BigDecimal) derives CsvRecordDecoder
        val longOptions = options.copy(maximumLineLength = 1_000_000)
        val longDescription = "d" * 50_000
        val hugeDigits = "9" * 999_000
        val csv = s"$longDescription,42,12.34\nok,$hugeDigits,1.0\nok,1,$hugeDigits\n"
        val result = CsvReader.decode[BigRow](Iterator(csv), longOptions).toList
        val maxLen = CsvFieldDecoder.DefaultMaximumBigNumberLength.toString

        assertTrue(
          result == List(
            Right(BigRow(longDescription, BigInt(42), BigDecimal("12.34"))),
            Left(
              CsvRecordDecoder.Errors(
                raw = Vector("ok", hugeDigits, "1.0"),
                errors = SortedMap(
                  1 -> CsvRecordDecoder.Errors.Field.Invalid(
                    CsvFieldDecoder.Error(hugeDigits, s"numeric value exceeded maximum length of $maxLen, required big int"),
                  ),
                ),
                records = Nil,
              ),
            ),
            Left(
              CsvRecordDecoder.Errors(
                raw = Vector("ok", "1", hugeDigits),
                errors = SortedMap(
                  2 -> CsvRecordDecoder.Errors.Field.Invalid(
                    CsvFieldDecoder.Error(hugeDigits, s"numeric value exceeded maximum length of $maxLen, required big decimal"),
                  ),
                ),
                records = Nil,
              ),
            ),
          ),
        )
      },
    ),
    suite("decodeWithHeader")(
      suite("missing headers")(
        test("missing column") {
          val result = CsvReader.decodeWithHeader(Iterator("a,b\ns,1"), header, options)

          assertTrue(result == Left(CsvHeader.MissingHeaders(::("c", Nil))))
        },
        test("empty input") {
          val result = CsvReader.decodeWithHeader(Iterator.empty[String], header, options)

          assertTrue(result == Left(CsvHeader.MissingHeaders(::("a", List("b", "c")))))
        },
        test("empty input sorts missing headers") {
          val unsortedHeader = CsvHeader.create[Row](::("c", List("a", "b")))
          val result = CsvReader.decodeWithHeader(Iterator.empty[String], unsortedHeader, options)

          assertTrue(result == Left(CsvHeader.MissingHeaders(::("a", List("b", "c")))))
        },
      ),
      test("only header row") {
        val result = CsvReader.decodeWithHeader(Iterator("a,b,c"), header, options)

        assertTrue(result.map(_.toList) == Right(List.empty))
      },
      test("valid rows") {
        val result = CsvReader.decodeWithHeader(Iterator("a,b,c\ns,1,true"), header, options)

        assertTrue(result.map(_.toList) == Right(List(Right(Row("s", 1, true)))))
      },
      test("reorders columns by header") {
        val result = CsvReader.decodeWithHeader(Iterator("c,b,a\ntrue,1,s"), header, options)

        assertTrue(result.map(_.toList) == Right(List(Right(Row("s", 1, true)))))
      },
      test("skips comments and blank lines before header") {
        val opts = options.copy(skipBlankRows = true, commentPrefix = Some("#"))
        val result = CsvReader.decodeWithHeader(Iterator("\n# comment\nc,b,a\ntrue,1,s"), header, opts)

        assertTrue(result.map(_.toList) == Right(List(Right(Row("s", 1, true)))))
      },
      test("throws LineTooLong on header or data row") {
        val shortOptions = options.copy(maximumLineLength = 5)
        val headerErr = Try(CsvReader.decodeWithHeader(Iterator("a,b,c,d\ns,1,true"), header, shortOptions))
        val rowErr = Try(CsvReader.decodeWithHeader(Iterator("a,b,c\nlong,1,true"), header, shortOptions).map(_.toList))

        assertTrue(headerErr.failed.toOption.contains(CsvParser.Error.LineTooLong(5))) &&
        assertTrue(rowErr.failed.toOption.contains(CsvParser.Error.LineTooLong(5)))
      },
    ),
  )

  private case class Row(a: String, b: Int, c: Boolean) derives CsvRecordDecoder
}
