package ceesvee

import zio.test.Assertion
import zio.test.Gen
import zio.test.ZIOSpecDefault
import zio.test.assert
import zio.test.assertCompletes
import zio.test.assertTrue
import zio.test.check

import java.net.URI
import java.time.Instant
import java.time.LocalDate
import java.time.LocalDateTime
import java.time.LocalTime
import java.time.OffsetDateTime
import java.time.ZoneId
import java.time.ZonedDateTime
import java.util.UUID

object CsvFieldSpec extends ZIOSpecDefault {
  import CsvFieldDecoder.Error

  override val spec = suite("CsvField")(
    test("string") {
      check(Gen.string) { s =>
        assertGolden(s)
      }
    },
    suite("char")(
      test("valid") {
        check(Gen.asciiChar) { c =>
          assertGolden(c)
        }
      },
      test("empty") {
        val result = CsvFieldDecoder[Char].decode("")
        assertTrue(result == Left(Error("", "invalid character value, expected a single character")))
      },
      test("invalid") {
        val result = CsvFieldDecoder[Char].decode("ab")
        assertTrue(result == Left(Error("ab", "invalid character value, expected a single character")))
      },
    ),
    suite("boolean")({
      val valid = Map(
        // true
        "t" -> true,
        "true" -> true,
        "TRUE" -> true,
        "TrUe" -> true,
        "yes" -> true,
        "Yes" -> true,
        "y" -> true,
        // false
        "f" -> false,
        "F" -> false,
        "false" -> false,
        "FALSE" -> false,
        "no" -> false,
        "No" -> false,
        "n" -> false,
      )

      List(
        test("encode") {
          assertTrue(CsvFieldEncoder[Boolean].encode(false) == "false") &&
          assertTrue(CsvFieldEncoder[Boolean].encode(true) == "true")
        },
        test("decode") {
          valid.foldLeft(assertCompletes) { case (a, (str, bool)) =>
            a && assertTrue(CsvFieldDecoder[Boolean].decode(str) == Right(bool))
          }
        },
        test("round-trip") {
          check(Gen.boolean) { b =>
            assertGolden(b)
          }
        },
        test("empty") {
          val result = CsvFieldDecoder[Boolean].decode("")
          assertTrue(result == Left(Error(
            "",
            "invalid boolean value valid values are 't','true','y','yes' and 'f','false','n','no'",
          )))
        },
        test("invalid") {
          check(Gen.string.filter(s => !valid.keys.exists(_.equalsIgnoreCase(s)))) { s =>
            val result = CsvFieldDecoder[Boolean].decode(s)
            assertTrue(result == Left(Error(
              s,
              "invalid boolean value valid values are 't','true','y','yes' and 'f','false','n','no'",
            )))
          }
        },
      )
    }*),
    suite("numbers")(
      suite("byte")(
        test("valid") {
          check(Gen.byte) { b =>
            assertGolden(b)
          }
        },
        test("empty") {
          val result = CsvFieldDecoder[Byte].decode("")
          assertTrue(result == Left(Error("", "invalid numeric value, required byte")))
        },
        test("invalid") {
          val result = CsvFieldDecoder[Byte].decode("128")
          assertTrue(result == Left(Error("128", "invalid numeric value, required byte")))
        },
      ),
      suite("short")(
        test("valid") {
          check(Gen.short) { s =>
            assertGolden(s)
          }
        },
        test("empty") {
          val result = CsvFieldDecoder[Short].decode("")
          assertTrue(result == Left(Error("", "invalid numeric value, required short")))
        },
        test("invalid") {
          val result = CsvFieldDecoder[Short].decode("32768")
          assertTrue(result == Left(Error("32768", "invalid numeric value, required short")))
        },
      ),
      suite("int")(
        test("valid") {
          check(Gen.int) { i =>
            assertGolden(i)
          }
        },
        test("empty") {
          val result = CsvFieldDecoder[Int].decode("")
          assertTrue(result == Left(Error("", "invalid numeric value, required int")))
        },
        test("invalid") {
          val result = CsvFieldDecoder[Int].decode("123.45")
          assertTrue(result == Left(Error("123.45", "invalid numeric value, required int")))
        },
      ),
      suite("long")(
        test("valid") {
          check(Gen.long) { l =>
            assertGolden(l)
          }
        },
        test("empty") {
          val result = CsvFieldDecoder[Long].decode("")
          assertTrue(result == Left(Error("", "invalid numeric value, required long")))
        },
        test("invalid") {
          val result = CsvFieldDecoder[Long].decode("123.45")
          assertTrue(result == Left(Error("123.45", "invalid numeric value, required long")))
        },
      ),
      suite("float")(
        test("valid") {
          check(Gen.float) { f =>
            assertGolden(f)
          }
        },
        test("special values") {
          assertTrue(
            CsvFieldDecoder[Float].decode("Infinity") == Right(Float.PositiveInfinity),
            CsvFieldDecoder[Float].decode("-Infinity") == Right(Float.NegativeInfinity),
            CsvFieldDecoder[Float].decode("NaN").exists(_.isNaN),
          )
        },
        test("empty") {
          val result = CsvFieldDecoder[Float].decode("")
          assertTrue(result == Left(Error("", "invalid numeric value, required float")))
        },
        test("invalid") {
          val result = CsvFieldDecoder[Float].decode("_123.45")
          assertTrue(result == Left(Error("_123.45", "invalid numeric value, required float")))
        },
      ),
      suite("double")(
        test("valid") {
          check(Gen.double) { d =>
            assertGolden(d)
          }
        },
        test("special values") {
          assertTrue(
            CsvFieldDecoder[Double].decode("Infinity") == Right(Double.PositiveInfinity),
            CsvFieldDecoder[Double].decode("-Infinity") == Right(Double.NegativeInfinity),
            CsvFieldDecoder[Double].decode("NaN").exists(_.isNaN),
          )
        },
        test("empty") {
          val result = CsvFieldDecoder[Double].decode("")
          assertTrue(result == Left(Error("", "invalid numeric value, required double")))
        },
        test("invalid") {
          val result = CsvFieldDecoder[Double].decode("_123.45")
          assertTrue(result == Left(Error("_123.45", "invalid numeric value, required double")))
        },
      ),
      suite("big int")(
        test("valid") {
          check(Gen.long.map(BigInt(_))) { i =>
            assertGolden(i)
          }
        },
        test("large") {
          assertGolden(BigInt("9" * 50))
        },
        test("at default maximum length") {
          val maxLen = CsvFieldDecoder.DefaultMaximumBigNumberLength
          assertGolden(BigInt("9" * maxLen))
        },
        test("exceeds default maximum length") {
          val maxLen = CsvFieldDecoder.DefaultMaximumBigNumberLength
          val raw = "9" * (maxLen + 1)
          val result = CsvFieldDecoder[BigInt].decode(raw)
          assertTrue(
            result == Left(Error(raw, s"numeric value exceeded maximum length of ${maxLen.toString}, required big int")),
          )
        },
        test("rejects huge digit string without quadratic parsing") {
          val raw = "9" * 1_000_000
          val result = CsvFieldDecoder.bigInt.decode(raw)
          assertTrue(
            result == Left(Error(
              raw,
              s"numeric value exceeded maximum length of ${CsvFieldDecoder.DefaultMaximumBigNumberLength.toString}, required big int",
            )),
            result.swap.toOption.exists(_.getMessage.length <= 220),
          )
        },
        test("custom maximum length") {
          val raw = "9" * (CsvFieldDecoder.DefaultMaximumBigNumberLength + 10)
          val decoder = CsvFieldDecoder.bigInt(maximumLength = raw.length)
          val tooLong = raw + "9"
          assertTrue(
            decoder.decode(raw) == Right(BigInt(raw)),
            decoder.decode(tooLong) == Left(Error(
              tooLong,
              s"numeric value exceeded maximum length of ${raw.length.toString}, required big int",
            )),
          )
        },
        test("custom maximum length overrides default in record derivation") {
          case class Row(amount: BigInt)
          val raw = "9" * (CsvFieldDecoder.DefaultMaximumBigNumberLength + 10)
          given CsvFieldDecoder[BigInt] = CsvFieldDecoder.bigInt(raw.length)
          val recordDecoder = CsvRecordDecoder.derived[Row]
          assertTrue(recordDecoder.decode(Vector(raw)) == Right(Row(BigInt(raw))))
        },
        test("rejects non-positive maximum length") {
          assert(CsvFieldDecoder.bigInt(0))(Assertion.throwsA[IllegalArgumentException]) &&
          assert(CsvFieldDecoder.bigInt(-1))(Assertion.throwsA[IllegalArgumentException])
        },
        test("empty") {
          val result = CsvFieldDecoder[BigInt].decode("")
          assertTrue(result == Left(Error("", "invalid numeric value, required big int")))
        },
        test("invalid") {
          val result = CsvFieldDecoder[BigInt].decode("_123")
          assertTrue(result == Left(Error("_123", "invalid numeric value, required big int")))
        },
      ),
      suite("big decimal")(
        test("valid") {
          check(Gen.bigDecimal(Double.MinValue, Double.MaxValue)) { d =>
            assertGolden(d)
          }
        },
        test("at default maximum length") {
          val maxLen = CsvFieldDecoder.DefaultMaximumBigNumberLength
          val raw = "9" * (maxLen - 3) + ".99"
          assertTrue(
            raw.length == maxLen,
            CsvFieldDecoder[BigDecimal].decode(raw) == Right(BigDecimal(raw)),
          )
        },
        test("exceeds default maximum length") {
          val maxLen = CsvFieldDecoder.DefaultMaximumBigNumberLength
          val raw = "9" * (maxLen - 2) + ".99"
          val result = CsvFieldDecoder[BigDecimal].decode(raw)
          assertTrue(
            raw.length == maxLen + 1,
            result == Left(Error(raw, s"numeric value exceeded maximum length of ${maxLen.toString}, required big decimal")),
          )
        },
        test("rejects huge digit string without quadratic parsing") {
          val raw = "9" * 1_000_000
          val result = CsvFieldDecoder.bigDecimal.decode(raw)
          assertTrue(
            result == Left(Error(
              raw,
              s"numeric value exceeded maximum length of ${CsvFieldDecoder.DefaultMaximumBigNumberLength.toString}, required big decimal",
            )),
            result.swap.toOption.exists(_.getMessage.length <= 220),
          )
        },
        test("custom maximum length") {
          val raw = "9" * (CsvFieldDecoder.DefaultMaximumBigNumberLength + 10) + ".5"
          val decoder = CsvFieldDecoder.bigDecimal(maximumLength = raw.length)
          val tooLong = raw + "5"
          assertTrue(
            decoder.decode(raw) == Right(BigDecimal(raw)),
            decoder.decode(tooLong) == Left(Error(
              tooLong,
              s"numeric value exceeded maximum length of ${raw.length.toString}, required big decimal",
            )),
          )
        },
        test("custom maximum length overrides default in record derivation") {
          case class Row(amount: BigDecimal)
          val raw = "9" * (CsvFieldDecoder.DefaultMaximumBigNumberLength + 10) + ".5"
          given CsvFieldDecoder[BigDecimal] = CsvFieldDecoder.bigDecimal(raw.length)
          val recordDecoder = CsvRecordDecoder.derived[Row]
          assertTrue(recordDecoder.decode(Vector(raw)) == Right(Row(BigDecimal(raw))))
        },
        test("rejects non-positive maximum length") {
          assert(CsvFieldDecoder.bigDecimal(0))(Assertion.throwsA[IllegalArgumentException]) &&
          assert(CsvFieldDecoder.bigDecimal(-1))(Assertion.throwsA[IllegalArgumentException])
        },
        suite("scale limit")(
          test("within default") {
            val max = CsvFieldDecoder.DefaultBigDecimalScaleLimit - 1
            def decodes(raw: String) = CsvFieldDecoder[BigDecimal].decode(raw) == Right(BigDecimal(raw))
            assertTrue(
              decodes(s"1e${max.toString}"),
              decodes(s"1e-${max.toString}"),
            )
          },
          test("exceeds default") {
            val limit = CsvFieldDecoder.DefaultBigDecimalScaleLimit
            val reason = s"numeric value exceeded scale limit of ${limit.toString}, required big decimal"
            def fails(raw: String) = CsvFieldDecoder[BigDecimal].decode(raw) == Left(Error(raw, reason))
            assertTrue(
              fails(s"1e${limit.toString}"),
              fails(s"1e-${limit.toString}"),
              fails("1e100000000"),
              // 1e2147483648 has a scale of Int.MinValue
              fails("1e2147483647"),
              fails("1e-2147483647"),
              fails("1e2147483648"),
            )
          },
          test("custom") {
            val decoder = CsvFieldDecoder.bigDecimal(maximumLength = 10, scaleLimit = 3)
            val reason = "numeric value exceeded scale limit of 3, required big decimal"
            assertTrue(
              decoder.decode("1.23") == Right(BigDecimal("1.23")),
              decoder.decode("1.234") == Left(Error("1.234", reason)),
              decoder.decode("1e2") == Right(BigDecimal("1e2")),
              decoder.decode("1e3") == Left(Error("1e3", reason)),
            )
          },
          test("rejects non-positive") {
            assert(CsvFieldDecoder.bigDecimal(10, 0))(Assertion.throwsA[IllegalArgumentException]) &&
            assert(CsvFieldDecoder.bigDecimal(10, -1))(Assertion.throwsA[IllegalArgumentException])
          },
        ),
        test("does not round to the default math context") {
          val raw = "1." + "3" * 100
          val result = CsvFieldDecoder[BigDecimal].decode(raw)
          assertTrue(result.map(_.toString) == Right(raw))
        },
        test("empty") {
          val result = CsvFieldDecoder[BigDecimal].decode("")
          assertTrue(result == Left(Error("", "invalid numeric value, required big decimal")))
        },
        test("invalid") {
          val result = CsvFieldDecoder[BigDecimal].decode("_123.45")
          assertTrue(result == Left(Error("_123.45", "invalid numeric value, required big decimal")))
        },
      ),
    ),
    suite("times")(
      suite("date")(
        test("valid") {
          check(Gen.localDate) { date =>
            assertGolden(date)
          }
        },
        test("empty") {
          val result = CsvFieldDecoder[LocalDate].decode("")
          assertTrue(result == Left(Error("", "invalid date, expected a value such as 2021-12-03")))
        },
        test("invalid") {
          val result = CsvFieldDecoder[LocalDate].decode("2000-00-01")
          assertTrue(result == Left(Error(
            "2000-00-01",
            "Invalid value for MonthOfYear (valid values 1 - 12): 0",
          )))
        },
        test("multiline invalid") {
          val result = CsvFieldDecoder[LocalDate].decode("2000-01-01\nbad")
          assertTrue(result == Left(Error(
            "2000-01-01\nbad",
            "invalid date, expected a value such as 2021-12-03",
          )))
        },
      ),
      suite("date time")(
        test("valid") {
          check(Gen.localDateTime) { dateTime =>
            assertGolden(dateTime)
          }
        },
        test("empty") {
          val result = CsvFieldDecoder[LocalDateTime].decode("")
          assertTrue(result == Left(Error("", "invalid date time, expected a value such as 2021-12-03T10:15:30")))
        },
        test("invalid") {
          val result = CsvFieldDecoder[LocalDateTime].decode("2000-01-01T00:00:99")
          assertTrue(result == Left(Error(
            "2000-01-01T00:00:99",
            "Invalid value for SecondOfMinute (valid values 0 - 59): 99",
          )))
        },
      ),
      suite("time")(
        test("valid") {
          check(Gen.localTime) { time =>
            assertGolden(time)
          }
        },
        test("empty") {
          val result = CsvFieldDecoder[LocalTime].decode("")
          assertTrue(result == Left(Error("", "invalid time, expected a value such as 10:15:30")))
        },
        test("invalid") {
          val result = CsvFieldDecoder[LocalTime].decode("25:00:00")
          assertTrue(result == Left(Error(
            "25:00:00",
            "Invalid value for HourOfDay (valid values 0 - 23): 25",
          )))
        },
      ),
      suite("instant")(
        test("valid") {
          check(Gen.instant) { instant =>
            assertGolden(instant)
          }
        },
        test("empty") {
          val result = CsvFieldDecoder[Instant].decode("")
          assertTrue(result == Left(Error("", "invalid instant, expected a value such as 2021-12-03T10:15:30.00Z")))
        },
        test("invalid") {
          val result = CsvFieldDecoder[Instant].decode("2000-01-01T00:99:00Z")
          assertTrue(result == Left(Error(
            "2000-01-01T00:99:00Z",
            "invalid instant, expected a value such as 2021-12-03T10:15:30.00Z",
          )))
        },
      ),
      suite("offset date time")(
        test("valid") {
          check(Gen.offsetDateTime) { dateTime =>
            assertGolden(dateTime)
          }
        },
        test("empty") {
          val result = CsvFieldDecoder[OffsetDateTime].decode("")
          assertTrue(result == Left(Error(
            "",
            "invalid date time with offset, expected a value such as 2021-12-03T10:15:30+01:00",
          )))
        },
        test("invalid") {
          val result = CsvFieldDecoder[OffsetDateTime].decode("2000-01-01T00:00:00+50:00")
          assertTrue(result.isLeft) // msg differs between Java versions
        },
      ),
      suite("zoned date time")(
        test("valid") {
          check(Gen.zonedDateTime) { dateTime =>
            assertGolden(dateTime)
          }
        },
        test("empty") {
          val result = CsvFieldDecoder[ZonedDateTime].decode("")
          assertTrue(result == Left(Error(
            "",
            "invalid date time with timezone, expected a value such as 2021-12-03T10:15:30+01:00[Europe/Paris]",
          )))
        },
        test("invalid") {
          val result = CsvFieldDecoder[ZonedDateTime].decode("2000-01-01T00:00:00+00:00[TimeZone]")
          assertTrue(result == Left(Error(
            "2000-01-01T00:00:00+00:00[TimeZone]",
            "invalid date time with timezone, expected a value such as 2021-12-03T10:15:30+01:00[Europe/Paris]",
          )))
        },
      ),
      suite("zone")(
        test("valid") {
          check(Gen.zoneId) { id =>
            assertGolden(id)
          }
        },
        test("empty") {
          val result = CsvFieldDecoder[ZoneId].decode("")
          assertTrue(result == Left(Error("", "invalid zone id")))
        },
        test("invalid") {
          val result = CsvFieldDecoder[ZoneId].decode("A/B")
          assertTrue(result == Left(Error("A/B", "unknown zone id")))
        },
        test("long invalid does not repeat input in message") {
          val unknown = "A/" + ("B" * 1000) + "TAIL"
          val invalidFormat = " " + ("B" * 1000) + "TAIL"
          val unknownResult = CsvFieldDecoder[ZoneId].decode(unknown)
          val invalidFormatResult = CsvFieldDecoder[ZoneId].decode(invalidFormat)

          assertTrue(
            unknownResult == Left(Error(unknown, "unknown zone id")),
            invalidFormatResult == Left(Error(invalidFormat, "invalid zone id")),
            unknownResult.swap.toOption.exists(e => !e.getMessage.contains("TAIL") && e.getMessage.length < 150),
            invalidFormatResult.swap.toOption.exists(e => !e.getMessage.contains("TAIL") && e.getMessage.length < 150),
          )
        },
      ),
    ),
    suite("uuid")(
      test("valid") {
        check(Gen.uuid) { uuid =>
          assertGolden(uuid)
        }
      },
      test("empty") {
        val result = CsvFieldDecoder[UUID].decode("")
        assertTrue(result.isLeft)
      },
      test("invalid") {
        val result = CsvFieldDecoder[UUID].decode("3dd8b0fc-2a20-4e4d-8c41-f0042845fa9z")
        assertTrue(result.isLeft) // msg differs between Java versions
      },
    ),
    suite("uri")(
      test("valid") {
        val valid = List(
          URI.create("https://example.com"),
          URI.create("https://example.com/path"),
          URI.create("https://example.com/path?query=q"),
        )
        valid.foldLeft(assertCompletes) { case (a, uri) =>
          a && assertGolden(uri)
        }
      },
      test("invalid") {
        val result = CsvFieldDecoder[URI].decode("https:\\example.com")
        assertTrue(result == Left(Error(
          "https:\\example.com",
          "Illegal character in opaque part at index 6",
        )))
      },
      test("long invalid does not repeat input in message") {
        val longUri = "https:\\" + ("a" * 1000) + "TAIL"
        val result = CsvFieldDecoder[URI].decode(longUri)
        assertTrue(
          result == Left(Error(longUri, "Illegal character in opaque part at index 6")),
          result.swap.toOption.exists(e => !e.getMessage.contains("TAIL") && e.getMessage.length < 150),
        )
      },
    ),
    suite("error")(
      test("truncates raw and reason in message") {
        val raw = "r" * 200
        val reason = "e" * 200
        val err = Error(raw, reason)

        assertTrue(
          err.raw == raw,
          err.reason == reason,
          err.getMessage == s"Failed to decode ${"r" * 64} because: ${"e" * 128}",
        )
      },
      test("instanceIllegalArgument truncates long exception message") {
        val decoder = CsvFieldDecoder.instanceIllegalArgument[Int](s => throw new IllegalArgumentException(s"bad: $s"))
        val raw = "x" * 1000 + "TAIL"
        val result = decoder.decode(raw)

        assertTrue(
          result.swap.toOption.exists(e => !e.getMessage.contains("TAIL") && e.getMessage.length <= 220),
        )
      },
    ),
    suite("combinators")(
      test("map") {
        val mapped = CsvFieldDecoder[Int].map(_ * 2)
        assertTrue(mapped.decode("21") == Right(42))
      },
      test("emap") {
        val emapped = CsvFieldDecoder[Int].emap(i => if (i > 0) Right(i) else Left("must be positive"))
        assertTrue(emapped.decode("5") == Right(5)) &&
        assertTrue(emapped.decode("-1") == Left(Error("-1", "must be positive")))
      },
      test("eemap") {
        val eemapped = CsvFieldDecoder[Int].eemap(i => if (i > 0) Right(i) else Left(Error(i.toString, "non-positive")))
        assertTrue(eemapped.decode("5") == Right(5)) &&
        assertTrue(eemapped.decode("0") == Left(Error("0", "non-positive")))
      },
      test("contramap") {
        val encoder = CsvFieldEncoder[Int].contramap[String](_.length)
        assertTrue(encoder.encode("hello") == "5")
      },
    ),
  )

  private def assertGolden[T: CsvFieldDecoder: CsvFieldEncoder](t: T) = {
    val encoded = CsvFieldEncoder[T].encode(t)
    val decoded = CsvFieldDecoder[T].decode(encoded)
    assertTrue(decoded == Right(t))
  }
}
