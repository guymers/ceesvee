package ceesvee

import ceesvee.util.<:!<

import scala.collection.immutable.SortedMap
import scala.collection.mutable
import scala.util.control.NoStackTrace

trait CsvRecordDecoder[A] { self =>
  def numFields: Int
  def decode(fields: IndexedSeq[String]): Either[CsvRecordDecoder.Errors, A]

  /**
   * Decode `numFields` fields starting at `offset`.
   *
   * The default implementation copies the slice and intercepts internal
   * `MissingField` sentinels so custom decoders never see them as empty
   * strings. Implementations that would otherwise copy on every field should
   * override this.
   */
  @SuppressWarnings(Array(
    "org.wartremover.warts.MutableDataStructures",
    "org.wartremover.warts.SeqApply",
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int): Either[CsvRecordDecoder.Errors, A] = {
    val sliceEnd = offset + numFields
    val presentEnd = math.min(sliceEnd, fields.length)
    var missing: Option[mutable.Builder[(Int, CsvRecordDecoder.Errors.Field), SortedMap[Int, CsvRecordDecoder.Errors.Field]]] = None
    var i = offset
    while (i < presentEnd) {
      if (fields(i) eq CsvRecordDecoder.MissingField) {
        val builder = missing.getOrElse {
          val b = SortedMap.newBuilder[Int, CsvRecordDecoder.Errors.Field]
          missing = Some(b)
          b
        }
        val _ = builder.addOne((i - offset, CsvRecordDecoder.Errors.Field.Missing))
      }
      i += 1
    }

    missing match {
      case Some(builder) =>
        var j = presentEnd
        while (j < sliceEnd) {
          val _ = builder.addOne((j - offset, CsvRecordDecoder.Errors.Field.Missing))
          j += 1
        }
        Left(CsvRecordDecoder.Errors(fields, builder.result(), Nil))
      case None =>
        decode(fields.slice(offset, sliceEnd)).left.map(_.withRaw(fields))
    }
  }

  final def map[B](f: A => B): CsvRecordDecoder[B] = new CsvRecordDecoder[B] {
    override val numFields = self.numFields
    override def decode(fields: IndexedSeq[String]) = self.decode(fields).map(f)
    override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int) = {
      self.decodeAt(fields, offset).map(f)
    }
  }

  /**
   * Map the decoded value, reporting a failure against the whole record rather
   * than against a single field.
   */
  final def emap[B](f: A => Either[String, B]): CsvRecordDecoder[B] = new CsvRecordDecoder[B] {
    override val numFields = self.numFields
    override def decode(fields: IndexedSeq[String]) = {
      self.decode(fields).flatMap(a => f(a).left.map(recordError(_, fields)))
    }
    override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int) = {
      self.decodeAt(fields, offset).flatMap(a => f(a).left.map(recordError(_, fields)))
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
    override def decode(fields: IndexedSeq[String]) = {
      self.decode(fields).flatMap(a => f(a).left.map(fieldError(_, fields)))
    }
    override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int) = {
      self.decodeAt(fields, offset).flatMap(a => f(a).left.map(fieldError(_, fields)))
    }

    private def fieldError(error: (Int, String), fields: IndexedSeq[String]) = {
      val (index, reason) = error
      val fieldError = CsvRecordDecoder.Errors.Field.Custom(reason)
      CsvRecordDecoder.Errors(fields, SortedMap(index -> fieldError), Nil)
    }
  }

  final def ap[B](ff: CsvRecordDecoder[A => B]): CsvRecordDecoder[B] = ff.map2(self)((aToB, a) => aToB(a))

  final def map2[B, Z](fb: CsvRecordDecoder[B])(f: (A, B) => Z): CsvRecordDecoder[Z] = new CsvRecordDecoder[Z] {
    private val leftNumFields = self.numFields
    override val numFields = leftNumFields + fb.numFields
    override def decode(fields: IndexedSeq[String]) = decodeAt(fields, 0)
    override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int) = {
      self.decodeAt(fields, offset) match {
        case Right(a) =>
          fb.decodeAt(fields, offset + leftNumFields) match {
            case Right(b) => Right(f(a, b))
            case Left(error) => Left(error.shiftFieldIndices(leftNumFields))
          }
        case Left(err1) =>
          fb.decodeAt(fields, offset + leftNumFields) match {
            case Right(_) => Left(err1)
            case Left(err2) => Left(err1.combine(err2, leftNumFields, fields))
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
      s"Failed to decode ${ErrorPreview.formatFields(raw)} because: ${(recordReasons ++ fieldReasons).mkString(";")}"
    }

    override def getMessage = message

    private[ceesvee] def shiftFieldIndices(offset: Int): Errors = {
      if (offset == 0 || errors.isEmpty) this
      else copy(errors = errors.map { case (i, error) => (i + offset, error) })
    }

    private[ceesvee] def withRaw(fields: IndexedSeq[String]): Errors = {
      if (raw eq fields) this else copy(raw = fields)
    }

    @SuppressWarnings(Array("org.wartremover.warts.MutableDataStructures"))
    private[ceesvee] def combine(other: Errors, offset: Int, fields: IndexedSeq[String]): Errors = {
      val fieldErrors =
        if (other.errors.isEmpty) {
          errors
        } else {
          val builder = SortedMap.newBuilder[Int, Errors.Field]
          val _ = builder.addAll(errors)
          other.errors.foreachEntry { case (i, error) =>
            val _ = builder.addOne((i + offset, error))
          }
          builder.result()
        }
      Errors(fields, fieldErrors, records ::: other.records)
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

  // Cache hit is keyed on the default field codec instance; newField is the uncached constructor.
  @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
  private[ceesvee] def cachedField[T](using D: CsvFieldDecoder[T]): CsvRecordDecoder[T] = {
    if (D eq CsvFieldDecoder.string) fieldString.asInstanceOf[CsvRecordDecoder[T]]
    else if (D eq CsvFieldDecoder.boolean) fieldBoolean.asInstanceOf[CsvRecordDecoder[T]]
    else if (D eq CsvFieldDecoder.int) fieldInt.asInstanceOf[CsvRecordDecoder[T]]
    else if (D eq CsvFieldDecoder.long) fieldLong.asInstanceOf[CsvRecordDecoder[T]]
    else if (D eq CsvFieldDecoder.float) fieldFloat.asInstanceOf[CsvRecordDecoder[T]]
    else if (D eq CsvFieldDecoder.double) fieldDouble.asInstanceOf[CsvRecordDecoder[T]]
    else newField(D)
  }

  @SuppressWarnings(Array("org.wartremover.warts.SeqApply"))
  private inline def decodeFieldAt[A](
    fields: IndexedSeq[String],
    offset: Int,
  )(inline f: String => Either[Errors, A]): Either[Errors, A] = {
    if (offset >= fields.length) {
      Left(Errors(fields, SortedMap(0 -> Errors.Field.Missing), Nil))
    } else {
      val field = fields(offset)
      if (field eq MissingField) {
        Left(Errors(fields, SortedMap(0 -> Errors.Field.Missing), Nil))
      } else {
        f(field)
      }
    }
  }

  private[ceesvee] final class FieldDecoder[T](val fieldDecoder: CsvFieldDecoder[T]) extends CsvRecordDecoder[T] {
    override val numFields = 1
    override def decode(fields: IndexedSeq[String]) = decodeAt(fields, 0)
    override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int) =
      decodeFieldAt(fields, offset) { field =>
        fieldDecoder.decode(field).left.map { err =>
          Errors(fields, SortedMap(0 -> Errors.Field.Invalid(err)), Nil)
        }
      }
  }

  private[ceesvee] def newField[T](D: CsvFieldDecoder[T]): CsvRecordDecoder[T] = new FieldDecoder(D)

  // Cache hit is keyed on the default field codec instance; newFieldOptional is the uncached constructor.
  @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
  private[ceesvee] def cachedFieldOptional[T](using D: CsvFieldDecoder[T]): CsvRecordDecoder[Option[T]] = {
    if (D eq CsvFieldDecoder.string) fieldOptionalString.asInstanceOf[CsvRecordDecoder[Option[T]]]
    else if (D eq CsvFieldDecoder.boolean) fieldOptionalBoolean.asInstanceOf[CsvRecordDecoder[Option[T]]]
    else if (D eq CsvFieldDecoder.int) fieldOptionalInt.asInstanceOf[CsvRecordDecoder[Option[T]]]
    else if (D eq CsvFieldDecoder.long) fieldOptionalLong.asInstanceOf[CsvRecordDecoder[Option[T]]]
    else if (D eq CsvFieldDecoder.float) fieldOptionalFloat.asInstanceOf[CsvRecordDecoder[Option[T]]]
    else if (D eq CsvFieldDecoder.double) fieldOptionalDouble.asInstanceOf[CsvRecordDecoder[Option[T]]]
    else newFieldOptional(D)
  }

  private[ceesvee] final class FieldOptionalDecoder[T](fieldDecoder: CsvFieldDecoder[T]) extends CsvRecordDecoder[Option[T]] {
    override val numFields = 1
    override def decode(fields: IndexedSeq[String]) = decodeAt(fields, 0)
    override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int) =
      decodeFieldAt(fields, offset) { field =>
        if (isNone(field)) {
          RightNone
        } else {
          fieldDecoder.decode(field) match {
            case Right(v) => Right(Some(v))
            case Left(err) => Left(Errors(fields, SortedMap(0 -> Errors.Field.Invalid(err)), Nil))
          }
        }
      }
  }

  private[ceesvee] def newFieldOptional[T](D: CsvFieldDecoder[T]): CsvRecordDecoder[Option[T]] =
    new FieldOptionalDecoder(D)

  private[ceesvee] final class OptionalDecoder[T](D: CsvRecordDecoder[T]) extends CsvRecordDecoder[Option[T]] {
    override val numFields = D.numFields
    override def decode(fields: IndexedSeq[String]) = decodeAt(fields, 0)
    @SuppressWarnings(Array("org.wartremover.warts.SeqApply", "org.wartremover.warts.Var", "org.wartremover.warts.While"))
    override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int) = {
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

      if (allNone) RightNone else D.decodeAt(fields, offset).map(Some(_))
    }
  }

  // an empty string is considered `None`
  def isNone(str: String): Boolean = str.isEmpty
}

// cache common field record decoders
sealed trait CsvRecordDecoder1 extends CsvRecordDecoder2 { self: CsvRecordDecoder.type =>

  lazy val fieldString: CsvRecordDecoder[String] = newField(CsvFieldDecoder.string)
  lazy val fieldBoolean: CsvRecordDecoder[Boolean] = newField(CsvFieldDecoder.boolean)
  lazy val fieldInt: CsvRecordDecoder[Int] = newField(CsvFieldDecoder.int)
  lazy val fieldLong: CsvRecordDecoder[Long] = newField(CsvFieldDecoder.long)
  lazy val fieldFloat: CsvRecordDecoder[Float] = newField(CsvFieldDecoder.float)
  lazy val fieldDouble: CsvRecordDecoder[Double] = newField(CsvFieldDecoder.double)

  lazy val fieldOptionalString: CsvRecordDecoder[Option[String]] = newFieldOptional(CsvFieldDecoder.string)
  lazy val fieldOptionalBoolean: CsvRecordDecoder[Option[Boolean]] = newFieldOptional(CsvFieldDecoder.boolean)
  lazy val fieldOptionalInt: CsvRecordDecoder[Option[Int]] = newFieldOptional(CsvFieldDecoder.int)
  lazy val fieldOptionalLong: CsvRecordDecoder[Option[Long]] = newFieldOptional(CsvFieldDecoder.long)
  lazy val fieldOptionalFloat: CsvRecordDecoder[Option[Float]] = newFieldOptional(CsvFieldDecoder.float)
  lazy val fieldOptionalDouble: CsvRecordDecoder[Option[Double]] = newFieldOptional(CsvFieldDecoder.double)
}

sealed trait CsvRecordDecoder2 extends CsvRecordDecoder3 { self: CsvRecordDecoder.type =>

  given field[T](using CsvFieldDecoder[T]): CsvRecordDecoder[T] = cachedField[T]

  @deprecated("Use CsvRecordDecoder.optional instead", "2.0.2")
  def fieldOptional[T](using CsvFieldDecoder[T], T <:!< Option[?]): CsvRecordDecoder[Option[T]] = cachedFieldOptional[T]
}

sealed trait CsvRecordDecoder3 extends CsvRecordDecoder4 { self: CsvRecordDecoder.type =>

  /**
   * Decode an optional value by returning `None` when every field for `T` is
   * empty (per [[CsvRecordDecoder.isNone]]) without invoking the underlying
   * decoder, and otherwise delegating to it.
   *
   * Provide a custom `CsvRecordDecoder[Option[T]]` if empty fields should be
   * handled differently.
   */
  given optional[T](using D: CsvRecordDecoder[T], ev: T <:!< Option[?]): CsvRecordDecoder[Option[T]] = D match {
    case fd: CsvRecordDecoder.FieldDecoder[?] => cachedFieldOptional(using fd.fieldDecoder)
    case _ => new CsvRecordDecoder.OptionalDecoder(D)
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
