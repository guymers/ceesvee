package ceesvee

import java.net.URI
import java.net.URISyntaxException
import java.time.*
import java.time.format.DateTimeParseException
import java.time.zone.ZoneRulesException
import java.util.UUID
import scala.annotation.switch
import scala.util.control.NoStackTrace

trait CsvFieldDecoder[A] { self =>
  def decode(raw: String): Either[CsvFieldDecoder.Error, A]

  final def map[B](f: A => B): CsvFieldDecoder[B] = (raw: String) => {
    self.decode(raw).map(f(_))
  }

  final def emap[B](f: A => Either[String, B]): CsvFieldDecoder[B] = (raw: String) => {
    self.decode(raw).flatMap(a => f(a).left.map(CsvFieldDecoder.Error(raw, _)))
  }

  final def eemap[B](f: A => Either[CsvFieldDecoder.Error, B]): CsvFieldDecoder[B] = (raw: String) => {
    self.decode(raw).flatMap(f(_))
  }
}

object CsvFieldDecoder extends CsvFieldDecoder1 {

  case class Error(raw: String, reason: String)
    extends RuntimeException(s"Failed to decode ${raw.take(64)} because: ${reason.take(128)}")
    with NoStackTrace

  def apply[A](using D: CsvFieldDecoder[A]): CsvFieldDecoder[A] = D

  def instance[A](f: String => Either[Error, A]): CsvFieldDecoder[A] = f(_)

  given string: CsvFieldDecoder[String] = instance(Right(_))

  given char: CsvFieldDecoder[Char] = instance { str =>
    if (str.length == 1) Right(str.charAt(0))
    else Left(Error(str, "invalid character value, expected a single character"))
  }

  private val RightTrue: Either[Error, Boolean] = Right(true)
  private val RightFalse: Either[Error, Boolean] = Right(false)

  // "true", "t", "yes", "y" are true
  // "false", "f", "no", "n" are false
  // anything else is an error
  given boolean: CsvFieldDecoder[Boolean] = {
    val invalidReason = "invalid boolean value valid values are 't','true','y','yes' and 'f','false','n','no'"

    instance { str =>
      (str.length: @switch) match {
        case 1 =>
          (str.charAt(0): @switch) match {
            case 't' | 'T' | 'y' | 'Y' => RightTrue
            case 'f' | 'F' | 'n' | 'N' => RightFalse
            case _ => Left(Error(str, invalidReason))
          }
        case 2 =>
          if (str.equalsIgnoreCase("no")) RightFalse
          else Left(Error(str, invalidReason))
        case 3 =>
          if (str.equalsIgnoreCase("yes")) RightTrue
          else Left(Error(str, invalidReason))
        case 4 =>
          if (str.equalsIgnoreCase("true")) RightTrue
          else Left(Error(str, invalidReason))
        case 5 =>
          if (str.equalsIgnoreCase("false")) RightFalse
          else Left(Error(str, invalidReason))
        case _ =>
          Left(Error(str, invalidReason))
      }
    }
  }

  /**
   * Default maximum character length accepted by [[bigInt]] and [[bigDecimal]].
   *
   * Bounds the quadratic cost of `java.math.BigInteger`'s decimal string
   * constructor when parsing untrusted input with a raised `maximumLineLength`.
   */
  val DefaultMaximumBigNumberLength: Int = 1_000

  given short: CsvFieldDecoder[Short] = instanceNumberFormat("short")(_.toShort)
  given int: CsvFieldDecoder[Int] = instanceNumberFormat("int")(_.toInt)
  given long: CsvFieldDecoder[Long] = instanceNumberFormat("long")(_.toLong)
  given float: CsvFieldDecoder[Float] = instanceNumberFormat("float")(_.toFloat)
  given double: CsvFieldDecoder[Double] = instanceNumberFormat("double")(_.toDouble)

  private inline def instanceNumberFormat[T](typeName: String)(inline to: String => T) = instance { str =>
    try {
      Right(to(str))
    } catch {
      case _: NumberFormatException => Left(Error(str, s"invalid numeric value, required $typeName"))
    }
  }

  /**
   * Rejects inputs longer than [[DefaultMaximumBigNumberLength]] characters.
   */
  given bigInt: CsvFieldDecoder[BigInt] = bigInt(DefaultMaximumBigNumberLength)

  /**
   * Rejects inputs longer than [[DefaultMaximumBigNumberLength]] characters.
   */
  given bigDecimal: CsvFieldDecoder[BigDecimal] = bigDecimal(DefaultMaximumBigNumberLength)

  /**
   * Create a `BigInt` decoder that rejects inputs longer than `maximumLength`
   * characters.
   *
   * Pass `Int.MaxValue` to disable the length check.
   */
  def bigInt(maximumLength: Int): CsvFieldDecoder[BigInt] =
    instanceBoundedNumberFormat("big int", maximumLength)(BigInt(_))

  /**
   * Create a `BigDecimal` decoder that rejects inputs longer than
   * `maximumLength` characters.
   *
   * Pass `Int.MaxValue` to disable the length check.
   */
  def bigDecimal(maximumLength: Int): CsvFieldDecoder[BigDecimal] =
    instanceBoundedNumberFormat("big decimal", maximumLength)(BigDecimal(_))

  private inline def instanceBoundedNumberFormat[T](
    typeName: String,
    maximumLength: Int,
  )(inline to: String => T) = {
    require(
      maximumLength > 0,
      s"maximumLength must be positive, got ${maximumLength.toString}",
    )
    instance { str =>
      if (str.length > maximumLength) {
        val maxLengthReason = s"numeric value exceeded maximum length of ${maximumLength.toString}, required $typeName"
        Left(Error(str, maxLengthReason))
      } else {
        try {
          Right(to(str))
        } catch {
          case _: NumberFormatException => Left(Error(str, s"invalid numeric value, required $typeName"))
        }
      }
    }
  }

  given localDate: CsvFieldDecoder[LocalDate] =
    instanceDateTimeParse("date", "2021-12-03")(LocalDate.parse(_))
  given localDateTime: CsvFieldDecoder[LocalDateTime] =
    instanceDateTimeParse("date time", "2021-12-03T10:15:30")(LocalDateTime.parse(_))
  given localTime: CsvFieldDecoder[LocalTime] =
    instanceDateTimeParse("time", "10:15:30")(LocalTime.parse(_))
  given instant: CsvFieldDecoder[Instant] =
    instanceDateTimeParse("instant", "2021-12-03T10:15:30.00Z")(Instant.parse(_))
  given offsetDateTime: CsvFieldDecoder[OffsetDateTime] =
    instanceDateTimeParse("date time with offset", "2021-12-03T10:15:30+01:00")(OffsetDateTime.parse(_))
  given zonedDateTime: CsvFieldDecoder[ZonedDateTime] =
    instanceDateTimeParse("date time with timezone", "2021-12-03T10:15:30+01:00[Europe/Paris]")(ZonedDateTime.parse(_))

  private def instanceDateTimeParse[T](typeName: String, example: String)(parse: String => T) = instance { str =>
    try {
      Right(parse(str))
    } catch {
      case e: DateTimeParseException =>
        val reason = Option(e.getCause)
          .flatMap(c => Option(c.getMessage))
          .getOrElse(s"invalid $typeName, expected a value such as $example")
        Left(Error(str, reason))
    }
  }

  given zoneId: CsvFieldDecoder[ZoneId] = instance { str =>
    try {
      Right(ZoneId.of(str))
    } catch {
      case _: ZoneRulesException => Left(Error(str, "unknown zone id"))
      case _: DateTimeException => Left(Error(str, "invalid zone id"))
    }
  }

  given uri: CsvFieldDecoder[URI] = instance { str =>
    try {
      Right(new URI(str))
    } catch {
      case e: URISyntaxException =>
        val base = Option(e.getReason).getOrElse("invalid URI")
        val reason = if (e.getIndex >= 0) s"$base at index ${e.getIndex.toString}" else base
        Left(Error(str, reason))
    }
  }
  given uuid: CsvFieldDecoder[UUID] = instanceIllegalArgument(UUID.fromString(_))

  def instanceIllegalArgument[T](parse: String => T): CsvFieldDecoder[T] = instance { str =>
    try {
      Right(parse(str))
    } catch {
      case e: IllegalArgumentException => Left(Error(str, Option(e.getMessage).getOrElse("invalid value")))
    }
  }
}

sealed trait CsvFieldDecoder1 { self: CsvFieldDecoder.type =>

  given numeric[T](using N: Numeric[T]): CsvFieldDecoder[T] = instance { str =>
    N.parseString(str).toRight(Error(str, "invalid numeric value"))
  }
}
