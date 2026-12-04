package ceesvee

import java.net.URI
import java.time.*
import java.time.format.DateTimeParseException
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
    extends RuntimeException(s"Failed to decode ${raw.take(64)} because: $reason")
    with NoStackTrace

  def apply[A](using D: CsvFieldDecoder[A]): CsvFieldDecoder[A] = D

  def instance[A](f: String => Either[Error, A]): CsvFieldDecoder[A] = f(_)

  given string: CsvFieldDecoder[String] = instance(Right(_))

  given char: CsvFieldDecoder[Char] = instance { str =>
    if (str.length == 1) Right(str.charAt(0))
    else Left(Error(str, "invalid character value, expected a single character"))
  }

  // "true", "t", "yes", "y" are true
  // "false", "f", "no", "n" are false
  // anything else is an error
  private val RightTrue: Either[Error, Boolean] = Right(true)
  private val RightFalse: Either[Error, Boolean] = Right(false)
  private[ceesvee] val InvalidBooleanMessage =
    "invalid boolean value valid values are 't','true','y','yes' and 'f','false','n','no'"

  private[ceesvee] def parseBoolean(str: String): Int = {
    (str.length: @switch) match {
      case 1 =>
        (str.charAt(0): @switch) match {
          case 't' | 'T' | 'y' | 'Y' => 1
          case 'f' | 'F' | 'n' | 'N' => 0
          case _ => -1
        }
      case 2 =>
        if (str.equalsIgnoreCase("no")) 0 else -1
      case 3 =>
        if (str.equalsIgnoreCase("yes")) 1 else -1
      case 4 =>
        if (str.equalsIgnoreCase("true")) 1 else -1
      case 5 =>
        if (str.equalsIgnoreCase("false")) 0 else -1
      case _ =>
        -1
    }
  }

  given boolean: CsvFieldDecoder[Boolean] = instance { str =>
    (parseBoolean(str): @switch) match {
      case 1 => RightTrue
      case 0 => RightFalse
      case _ => Left(Error(str, InvalidBooleanMessage))
    }
  }

  given short: CsvFieldDecoder[Short] = instanceNumberFormat("short")(_.toShort)
  given int: CsvFieldDecoder[Int] = instanceNumberFormat("int")(_.toInt)
  given long: CsvFieldDecoder[Long] = instanceNumberFormat("long")(_.toLong)
  given float: CsvFieldDecoder[Float] = instanceNumberFormat("float")(_.toFloat)
  given double: CsvFieldDecoder[Double] = instanceNumberFormat("double")(_.toDouble)
  given bigInt: CsvFieldDecoder[BigInt] = instanceNumberFormat("big int")(BigInt(_))
  given bigDecimal: CsvFieldDecoder[BigDecimal] = instanceNumberFormat("big decimal")(BigDecimal(_))
  private def instanceNumberFormat[T](typeName: String)(to: String => T): CsvFieldDecoder[T] = instance { str =>
    try {
      Right(to(str))
    } catch {
      case _: NumberFormatException => Left(Error(str, s"invalid numeric value, required $typeName"))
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

  private val DateTimeParseMarker = "' could not be parsed"

  private def instanceDateTimeParse[T](typeName: String, example: String)(parse: String => T): CsvFieldDecoder[T] =
    instance { str =>
      try {
        Right(parse(str))
      } catch {
        case e: DateTimeParseException =>
          val fallback = s"invalid $typeName, expected a value such as $example"
          val reason = Option(e.getMessage) match {
            case Some(msg) if msg.startsWith("Text '") =>
              val markerIdx = msg.lastIndexOf(DateTimeParseMarker)
              if (markerIdx >= 0) {
                val afterMarker = markerIdx + DateTimeParseMarker.length
                if (msg.startsWith(": ", afterMarker)) {
                  msg.substring(afterMarker + 2)
                } else {
                  fallback
                }
              } else {
                msg
              }
            case Some(msg) => msg
            case None => fallback
          }

          Left(Error(str, reason))
      }
    }

  given zoneId: CsvFieldDecoder[ZoneId] = instance { str =>
    try {
      Right(ZoneId.of(str))
    } catch {
      case e: DateTimeException => Left(Error(str, Option(e.getMessage).getOrElse("invalid zone id")))
    }
  }

  given uri: CsvFieldDecoder[URI] = instanceIllegalArgument(URI.create(_))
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
