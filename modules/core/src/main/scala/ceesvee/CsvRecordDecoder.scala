package ceesvee

import ceesvee.util.<:!<

import scala.annotation.switch
import scala.collection.immutable.SortedMap
import scala.util.control.NoStackTrace

trait CsvRecordDecoder[A] { self =>
  def numFields: Int
  def decode(fields: IndexedSeq[String]): Either[CsvRecordDecoder.Errors, A]

  /**
   * Decode `length` fields starting at `offset`.
   *
   * The default implementation copies the slice. Implementations that would
   * otherwise copy on every field should override this.
   */
  private[ceesvee] def decodeAt(
    fields: IndexedSeq[String],
    offset: Int,
    length: Int,
  ): Either[CsvRecordDecoder.Errors, A] = decode(fields.slice(offset, offset + length))

  final def map[B](f: A => B): CsvRecordDecoder[B] = new CsvRecordDecoder[B] {
    override val numFields = self.numFields
    override def decode(fields: IndexedSeq[String]) = self.decode(fields).map(f)
    override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int, length: Int) = {
      self.decodeAt(fields, offset, length).map(f)
    }
  }

  /**
   * Map the decoded value, reporting a failure against the whole record rather
   * than against a single field.
   */
  final def emap[B](f: A => Either[String, B]): CsvRecordDecoder[B] = new CsvRecordDecoder[B] {
    override val numFields = self.numFields
    override def decode(fields: IndexedSeq[String]) = decodeAt(fields, 0, fields.length)
    @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
    override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int, length: Int) = {
      self.decodeAt(fields, offset, length) match {
        case Right(a) =>
          f(a) match {
            case r @ Right(_) => r.asInstanceOf[Either[CsvRecordDecoder.Errors, B]]
            case Left(reason) => Left(recordError(reason, fields))
          }
        case l @ Left(_) => l.asInstanceOf[Either[CsvRecordDecoder.Errors, B]]
      }
    }

    private def recordError(reason: String, fields: IndexedSeq[String]) =
      CsvRecordDecoder.Errors(
        fields,
        SortedMap.empty[Int, CsvRecordDecoder.Errors.Field],
        List(CsvRecordDecoder.Errors.Record(reason)),
      )
  }

  /**
   * Map the decoded value, reporting a failure against the given field index.
   *
   * Use [[emap]] to report a failure against the whole record.
   */
  final def emapAtIndex[B](f: A => Either[(Int, String), B]): CsvRecordDecoder[B] = new CsvRecordDecoder[B] {
    override val numFields = self.numFields
    override def decode(fields: IndexedSeq[String]) = decodeAt(fields, 0, fields.length)
    @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
    override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int, length: Int) = {
      self.decodeAt(fields, offset, length) match {
        case Right(a) =>
          f(a) match {
            case r @ Right(_) => r.asInstanceOf[Either[CsvRecordDecoder.Errors, B]]
            case Left(error) => Left(fieldError(error, fields))
          }
        case l @ Left(_) => l.asInstanceOf[Either[CsvRecordDecoder.Errors, B]]
      }
    }

    private def fieldError(error: (Int, String), fields: IndexedSeq[String]) = {
      val (index, reason) = error
      val fieldError = CsvRecordDecoder.Errors.Field.Custom(reason)
      CsvRecordDecoder.Errors(fields, SortedMap(index -> fieldError), Nil)
    }
  }

  final def ap[B](ff: CsvRecordDecoder[A => B]): CsvRecordDecoder[B] = new CsvRecordDecoder[B] {
    override val numFields = ff.numFields + self.numFields
    override def decode(fields: IndexedSeq[String]) = decodeAt(fields, 0, fields.length)
    override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int, length: Int) = {
      ff.decodeAt(fields, offset, ff.numFields) match {
        case Right(aToB) =>
          self.decodeAt(fields, offset + ff.numFields, self.numFields) match {
            case Right(a) => Right(aToB(a))
            case Left(error) => Left(error.shiftFieldIndices(ff.numFields).withRaw(fields))
          }
        case Left(err1) =>
          self.decodeAt(fields, offset + ff.numFields, self.numFields) match {
            case Right(_) => Left(err1.withRaw(fields))
            case Left(err2) => Left(err1.combine(err2, ff.numFields, fields))
          }
      }
    }
  }

  final def map2[B, Z](fb: CsvRecordDecoder[B])(f: (A, B) => Z): CsvRecordDecoder[Z] = new CsvRecordDecoder[Z] {
    override val numFields = self.numFields + fb.numFields
    override def decode(fields: IndexedSeq[String]) = decodeAt(fields, 0, fields.length)
    override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int, length: Int) = {
      self.decodeAt(fields, offset, self.numFields) match {
        case Right(a) =>
          fb.decodeAt(fields, offset + self.numFields, fb.numFields) match {
            case Right(b) => Right(f(a, b))
            case Left(error) => Left(error.shiftFieldIndices(self.numFields).withRaw(fields))
          }
        case Left(err1) =>
          fb.decodeAt(fields, offset + self.numFields, fb.numFields) match {
            case Right(_) => Left(err1.withRaw(fields))
            case Left(err2) => Left(err1.combine(err2, self.numFields, fields))
          }
      }
    }
  }

  final def product[B](fb: CsvRecordDecoder[B]): CsvRecordDecoder[(A, B)] = map2(fb)({ case t @ (_, _) => t })
}
object CsvRecordDecoder extends CsvRecordDecoder1 {

  /**
   * @param raw
   *   the raw record
   * @param errors
   *   errors against individual fields, keyed by the field index
   * @param records
   *   errors against the whole record
   */
  final case class Errors(
    raw: Iterable[String],
    errors: SortedMap[Int, Errors.Field],
    records: List[Errors.Record],
  ) extends RuntimeException with NoStackTrace {
    private lazy val message = {
      val recordReasons = records.map(e => s"record ${e.toString}")
      val fieldReasons = errors.toList.map({ case (i, e) => s"index ${i.toString} ${e.toString}" })
      s"Failed to decode ${raw.mkString(",").take(64)} because: ${(recordReasons ++ fieldReasons).mkString(";")}"
    }

    override def getMessage = message

    private[ceesvee] def shiftFieldIndices(offset: Int) = copy(
      errors = errors.map { case (i, error) => (i + offset, error) },
    )

    private[ceesvee] def withRaw(fields: IndexedSeq[String]): Errors = {
      if (raw eq fields) this else copy(raw = fields)
    }

    @SuppressWarnings(Array("org.wartremover.warts.MutableDataStructures"))
    private[ceesvee] def combine(other: Errors, offset: Int, fields: IndexedSeq[String]): Errors = {
      val fieldErrors = SortedMap.newBuilder[Int, Errors.Field]
      val _ = fieldErrors.addAll(errors)
      other.errors.foreachEntry { case (i, error) =>
        val _ = fieldErrors.addOne((i + offset, error))
      }
      Errors(fields, fieldErrors.result(), records ::: other.records)
    }
  }
  object Errors {

    sealed trait Error

    final case class Record(error: String) extends Error {
      override def toString = error
    }

    sealed trait Field extends Error {
      override def toString = this match {
        case Field.Invalid(error) => error.getMessage
        case Field.Custom(error) => error
        case Field.Missing => "Missing field"
      }
    }
    object Field {
      final case class Invalid(error: CsvFieldDecoder.Error) extends Field
      final case class Custom(error: String) extends Field
      case object Missing extends Field
    }
  }

  def apply[T](using D: CsvRecordDecoder[T]): CsvRecordDecoder[T] = D

  // Distinct empty String instance used internally to mark missing columns in reordered rows.
  private[ceesvee] val MissingField: String = new String("")

  private[ceesvee] object DirectFieldDecoder {
    inline val TagString = 0
    inline val TagBoolean = 1
    inline val TagInt = 2
    inline val TagLong = 3
    inline val TagFloat = 4
    inline val TagDouble = 5
    inline val TagOptString = 6
    inline val TagOptBoolean = 7
    inline val TagOptInt = 8
    inline val TagOptLong = 9
    inline val TagOptFloat = 10
    inline val TagOptDouble = 11
    inline val TagGeneric = 12
    inline val TagOptGeneric = 13

    private val RightTrueRecord: Either[Errors, Boolean] = Right(true)
    private val RightFalseRecord: Either[Errors, Boolean] = Right(false)
    private val SomeTrue: Option[Boolean] = Some(true)
    private val SomeFalse: Option[Boolean] = Some(false)
    private val RightSomeTrueRecord: Either[Errors, Option[Boolean]] = Right(SomeTrue)
    private val RightSomeFalseRecord: Either[Errors, Option[Boolean]] = Right(SomeFalse)
  }

  private[ceesvee] final class DirectFieldDecoder[A](
    tag: Int,
    genericDecoder: CsvFieldDecoder[?],
  ) extends CsvRecordDecoder[A] {
    import DirectFieldDecoder.*

    override val numFields = 1

    override def decode(fields: IndexedSeq[String]) = decodeAt(fields, 0, fields.length)

    @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf", "org.wartremover.warts.SeqApply"))
    override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int, length: Int) = {
      if (offset >= fields.length) {
        Left(Errors(fields, SortedMap(0 -> Errors.Field.Missing), Nil))
      } else {
        val field = fields(offset)
        if (field eq MissingField) {
          Left(Errors(fields, SortedMap(0 -> Errors.Field.Missing), Nil))
        } else {
          (tag: @switch) match {
            case TagString =>
              Right(field).asInstanceOf[Either[Errors, A]]
            case TagBoolean =>
              CsvFieldDecoder.parseBoolean(field) match {
                case 1 => RightTrueRecord.asInstanceOf[Either[Errors, A]]
                case 0 => RightFalseRecord.asInstanceOf[Either[Errors, A]]
                case _ => invalid(fields, field, CsvFieldDecoder.InvalidBooleanMessage)
              }
            case TagInt =>
              try Right(field.toInt).asInstanceOf[Either[Errors, A]]
              catch { case _: NumberFormatException => invalid(fields, field, "invalid numeric value, required int") }
            case TagLong =>
              try Right(field.toLong).asInstanceOf[Either[Errors, A]]
              catch { case _: NumberFormatException => invalid(fields, field, "invalid numeric value, required long") }
            case TagFloat =>
              try Right(field.toFloat).asInstanceOf[Either[Errors, A]]
              catch { case _: NumberFormatException => invalid(fields, field, "invalid numeric value, required float") }
            case TagDouble =>
              try Right(field.toDouble).asInstanceOf[Either[Errors, A]]
              catch {
                case _: NumberFormatException => invalid(fields, field, "invalid numeric value, required double")
              }
            case TagOptString =>
              if (isNone(field)) RightNone.asInstanceOf[Either[Errors, A]]
              else Right(Some(field)).asInstanceOf[Either[Errors, A]]
            case TagOptBoolean =>
              if (isNone(field)) RightNone.asInstanceOf[Either[Errors, A]]
              else {
                CsvFieldDecoder.parseBoolean(field) match {
                  case 1 => RightSomeTrueRecord.asInstanceOf[Either[Errors, A]]
                  case 0 => RightSomeFalseRecord.asInstanceOf[Either[Errors, A]]
                  case _ => invalid(fields, field, CsvFieldDecoder.InvalidBooleanMessage)
                }
              }
            case TagOptInt =>
              if (isNone(field)) RightNone.asInstanceOf[Either[Errors, A]]
              else {
                try Right(Some(field.toInt)).asInstanceOf[Either[Errors, A]]
                catch { case _: NumberFormatException => invalid(fields, field, "invalid numeric value, required int") }
              }
            case TagOptLong =>
              if (isNone(field)) RightNone.asInstanceOf[Either[Errors, A]]
              else {
                try Right(Some(field.toLong)).asInstanceOf[Either[Errors, A]]
                catch {
                  case _: NumberFormatException => invalid(fields, field, "invalid numeric value, required long")
                }
              }
            case TagOptFloat =>
              if (isNone(field)) RightNone.asInstanceOf[Either[Errors, A]]
              else {
                try Right(Some(field.toFloat)).asInstanceOf[Either[Errors, A]]
                catch {
                  case _: NumberFormatException => invalid(fields, field, "invalid numeric value, required float")
                }
              }
            case TagOptDouble =>
              if (isNone(field)) RightNone.asInstanceOf[Either[Errors, A]]
              else {
                try Right(Some(field.toDouble)).asInstanceOf[Either[Errors, A]]
                catch {
                  case _: NumberFormatException => invalid(fields, field, "invalid numeric value, required double")
                }
              }
            case TagGeneric =>
              genericDecoder.decode(field) match {
                case r @ Right(_) => r.asInstanceOf[Either[Errors, A]]
                case Left(err) => Left(Errors(fields, SortedMap(0 -> Errors.Field.Invalid(err)), Nil))
              }
            case _ =>
              if (isNone(field)) RightNone.asInstanceOf[Either[Errors, A]]
              else {
                genericDecoder.decode(field) match {
                  case Right(v) => Right(Some(v)).asInstanceOf[Either[Errors, A]]
                  case Left(err) => Left(Errors(fields, SortedMap(0 -> Errors.Field.Invalid(err)), Nil))
                }
              }
          }
        }
      }
    }

    @SuppressWarnings(Array("org.wartremover.warts.SeqApply"))
    def decodeAtInto(
      fields: IndexedSeq[String],
      offset: Int,
      values: Array[Any],
      valueIndex: Int,
    ): Option[Errors] = {
      if (offset >= fields.length) {
        Some(Errors(fields, SortedMap(0 -> Errors.Field.Missing), Nil))
      } else {
        val field = fields(offset)
        if (field eq MissingField) {
          Some(Errors(fields, SortedMap(0 -> Errors.Field.Missing), Nil))
        } else {
          (tag: @switch) match {
            case TagString =>
              values.update(valueIndex, field)
              None
            case TagBoolean =>
              CsvFieldDecoder.parseBoolean(field) match {
                case 1 =>
                  values.update(valueIndex, java.lang.Boolean.TRUE)
                  None
                case 0 =>
                  values.update(valueIndex, java.lang.Boolean.FALSE)
                  None
                case _ =>
                  invalidSome(fields, field, CsvFieldDecoder.InvalidBooleanMessage)
              }
            case TagInt =>
              try {
                values.update(valueIndex, Integer.valueOf(java.lang.Integer.parseInt(field)))
                None
              } catch {
                case _: NumberFormatException => invalidSome(fields, field, "invalid numeric value, required int")
              }
            case TagLong =>
              try {
                values.update(valueIndex, java.lang.Long.valueOf(java.lang.Long.parseLong(field)))
                None
              } catch {
                case _: NumberFormatException => invalidSome(fields, field, "invalid numeric value, required long")
              }
            case TagFloat =>
              try {
                values.update(valueIndex, java.lang.Float.valueOf(java.lang.Float.parseFloat(field)))
                None
              } catch {
                case _: NumberFormatException => invalidSome(fields, field, "invalid numeric value, required float")
              }
            case TagDouble =>
              try {
                values.update(valueIndex, java.lang.Double.valueOf(java.lang.Double.parseDouble(field)))
                None
              } catch {
                case _: NumberFormatException => invalidSome(fields, field, "invalid numeric value, required double")
              }
            case TagOptString =>
              values.update(valueIndex, if (isNone(field)) None else Some(field))
              None
            case TagOptBoolean =>
              if (isNone(field)) {
                values.update(valueIndex, None)
                None
              } else {
                CsvFieldDecoder.parseBoolean(field) match {
                  case 1 =>
                    values.update(valueIndex, SomeTrue)
                    None
                  case 0 =>
                    values.update(valueIndex, SomeFalse)
                    None
                  case _ =>
                    invalidSome(fields, field, CsvFieldDecoder.InvalidBooleanMessage)
                }
              }
            case TagOptInt =>
              if (isNone(field)) {
                values.update(valueIndex, None)
                None
              } else {
                try {
                  values.update(valueIndex, Some(Integer.valueOf(java.lang.Integer.parseInt(field))))
                  None
                } catch {
                  case _: NumberFormatException => invalidSome(fields, field, "invalid numeric value, required int")
                }
              }
            case TagOptLong =>
              if (isNone(field)) {
                values.update(valueIndex, None)
                None
              } else {
                try {
                  values.update(valueIndex, Some(java.lang.Long.valueOf(java.lang.Long.parseLong(field))))
                  None
                } catch {
                  case _: NumberFormatException => invalidSome(fields, field, "invalid numeric value, required long")
                }
              }
            case TagOptFloat =>
              if (isNone(field)) {
                values.update(valueIndex, None)
                None
              } else {
                try {
                  values.update(valueIndex, Some(java.lang.Float.valueOf(java.lang.Float.parseFloat(field))))
                  None
                } catch {
                  case _: NumberFormatException => invalidSome(fields, field, "invalid numeric value, required float")
                }
              }
            case TagOptDouble =>
              if (isNone(field)) {
                values.update(valueIndex, None)
                None
              } else {
                try {
                  values.update(valueIndex, Some(java.lang.Double.valueOf(java.lang.Double.parseDouble(field))))
                  None
                } catch {
                  case _: NumberFormatException => invalidSome(fields, field, "invalid numeric value, required double")
                }
              }
            case TagGeneric =>
              genericDecoder.decode(field) match {
                case Right(v) =>
                  values.update(valueIndex, v)
                  None
                case Left(err) =>
                  Some(Errors(fields, SortedMap(0 -> Errors.Field.Invalid(err)), Nil))
              }
            case _ =>
              if (isNone(field)) {
                values.update(valueIndex, None)
                None
              } else {
                genericDecoder.decode(field) match {
                  case Right(v) =>
                    values.update(valueIndex, Some(v))
                    None
                  case Left(err) =>
                    Some(Errors(fields, SortedMap(0 -> Errors.Field.Invalid(err)), Nil))
                }
              }
          }
        }
      }
    }

    private def invalid(fields: IndexedSeq[String], field: String, msg: String): Either[Errors, A] = {
      Left(Errors(fields, SortedMap(0 -> Errors.Field.Invalid(CsvFieldDecoder.Error(field, msg))), Nil))
    }

    private def invalidSome(fields: IndexedSeq[String], field: String, msg: String): Option[Errors] = {
      Some(Errors(fields, SortedMap(0 -> Errors.Field.Invalid(CsvFieldDecoder.Error(field, msg))), Nil))
    }
  }

  private[ceesvee] def createField[T](using D: CsvFieldDecoder[T]): CsvRecordDecoder[T] = {
    new DirectFieldDecoder[T](DirectFieldDecoder.TagGeneric, D)
  }

  private[ceesvee] def createFieldOptional[T](using D: CsvFieldDecoder[T]): CsvRecordDecoder[Option[T]] = {
    new DirectFieldDecoder[Option[T]](DirectFieldDecoder.TagOptGeneric, D)
  }

  // an empty string is considered `None`
  def isNone(str: String): Boolean = str.isEmpty
}

// cache common field record decoders
sealed trait CsvRecordDecoder1 extends CsvRecordDecoder2 { self: CsvRecordDecoder.type =>

  given fieldString: CsvRecordDecoder[String] =
    new DirectFieldDecoder[String](DirectFieldDecoder.TagString, CsvFieldDecoder.string)
  given fieldBoolean: CsvRecordDecoder[Boolean] =
    new DirectFieldDecoder[Boolean](DirectFieldDecoder.TagBoolean, CsvFieldDecoder.boolean)
  given fieldInt: CsvRecordDecoder[Int] =
    new DirectFieldDecoder[Int](DirectFieldDecoder.TagInt, CsvFieldDecoder.int)
  given fieldLong: CsvRecordDecoder[Long] =
    new DirectFieldDecoder[Long](DirectFieldDecoder.TagLong, CsvFieldDecoder.long)
  given fieldFloat: CsvRecordDecoder[Float] =
    new DirectFieldDecoder[Float](DirectFieldDecoder.TagFloat, CsvFieldDecoder.float)
  given fieldDouble: CsvRecordDecoder[Double] =
    new DirectFieldDecoder[Double](DirectFieldDecoder.TagDouble, CsvFieldDecoder.double)

  given fieldOptionalString: CsvRecordDecoder[Option[String]] =
    new DirectFieldDecoder[Option[String]](DirectFieldDecoder.TagOptString, CsvFieldDecoder.string)
  given fieldOptionalBoolean: CsvRecordDecoder[Option[Boolean]] =
    new DirectFieldDecoder[Option[Boolean]](DirectFieldDecoder.TagOptBoolean, CsvFieldDecoder.boolean)
  given fieldOptionalInt: CsvRecordDecoder[Option[Int]] =
    new DirectFieldDecoder[Option[Int]](DirectFieldDecoder.TagOptInt, CsvFieldDecoder.int)
  given fieldOptionalLong: CsvRecordDecoder[Option[Long]] =
    new DirectFieldDecoder[Option[Long]](DirectFieldDecoder.TagOptLong, CsvFieldDecoder.long)
  given fieldOptionalFloat: CsvRecordDecoder[Option[Float]] =
    new DirectFieldDecoder[Option[Float]](DirectFieldDecoder.TagOptFloat, CsvFieldDecoder.float)
  given fieldOptionalDouble: CsvRecordDecoder[Option[Double]] =
    new DirectFieldDecoder[Option[Double]](DirectFieldDecoder.TagOptDouble, CsvFieldDecoder.double)
}

sealed trait CsvRecordDecoder2 extends CsvRecordDecoder3 { self: CsvRecordDecoder.type =>

  given field[T](using CsvFieldDecoder[T]): CsvRecordDecoder[T] = createField[T]
  given fieldOptional[T](using CsvFieldDecoder[T], T <:!< Option[?]): CsvRecordDecoder[Option[T]] =
    createFieldOptional[T]
}

sealed trait CsvRecordDecoder3 extends CsvRecordDecoder4 { self: CsvRecordDecoder.type =>

  given optional[T](using D: CsvRecordDecoder[T], ev: T <:!< Option[?]): CsvRecordDecoder[Option[T]] = {
    new CsvRecordDecoder[Option[T]] {
      override val numFields = D.numFields

      override def decode(fields: IndexedSeq[String]) = decodeAt(fields, 0, fields.length)

      @SuppressWarnings(Array(
        "org.wartremover.warts.SeqApply",
        "org.wartremover.warts.Var",
        "org.wartremover.warts.While",
      ))
      override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int, length: Int) = {
        val end = offset + numFields
        var i = offset
        var allNone = fields.lengthIs >= end

        while (i < end && allNone) {
          val field = fields(i)
          if ((field ne CsvRecordDecoder.MissingField) && CsvRecordDecoder.isNone(field)) {
            i += 1
          } else {
            allNone = false
          }
        }

        if (allNone) RightNone
        else D.decodeAt(fields, offset, numFields) match {
          case Right(v) => Right(Some(v))
          case Left(err) => Left(err.withRaw(fields))
        }
      }
    }
  }
}

sealed trait CsvRecordDecoder4 extends CsvRecordDecoderDerive { self: CsvRecordDecoder.type =>

  @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
  given ApplyCsvRecordDecoder[F[_[_]]](using CatsApply[F]): F[CsvRecordDecoder] = {
    new cats.Apply[CsvRecordDecoder] {
      override def map[A, B](fa: CsvRecordDecoder[A])(f: A => B) = fa.map(f)
      override def ap[A, B](ff: CsvRecordDecoder[A => B])(fa: CsvRecordDecoder[A]) = fa.ap(ff)
      override def map2[A, B, Z](fa: CsvRecordDecoder[A], fb: CsvRecordDecoder[B])(f: (A, B) => Z) = fa.map2(fb)(f)
      override def product[A, B](fa: CsvRecordDecoder[A], fb: CsvRecordDecoder[B]) = fa.product(fb)
    }.asInstanceOf[F[CsvRecordDecoder]]
  }
}

// https://blog.7mind.io/no-more-orphans.html
final abstract class CatsApply[F[_[_]]]
object CatsApply {
  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  @inline given get: CatsApply[cats.Apply] = null
}
