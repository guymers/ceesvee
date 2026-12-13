package ceesvee

import ceesvee.util.<:!<

import scala.collection.immutable.ArraySeq

trait CsvRecordEncoder[A] { self =>
  def numFields: Int
  def encode(a: A): IndexedSeq[String]

  /**
   * Encode `a` directly into `out` starting at `offset`.
   *
   * The default implementation copies from `encode` and verifies that it
   * returns `numFields` values. Implementations that would otherwise allocate
   * intermediate collections should override this.
   */
  @SuppressWarnings(Array(
    "org.wartremover.warts.SeqApply",
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  private[ceesvee] def encodeInto(a: A, out: Array[String], offset: Int): Unit = {
    val encoded = encode(a)
    val len = encoded.length
    val expected = numFields
    require(
      len == expected,
      s"CsvRecordEncoder.encode returned ${len.toString} fields, expected ${expected.toString} (numFields)",
    )
    var i = 0
    while (i < len) {
      out.update(offset + i, encoded(i))
      i += 1
    }
  }

  final def contramap[B](f: B => A): CsvRecordEncoder[B] = new CsvRecordEncoder[B] {
    override val numFields = self.numFields
    override def encode(b: B) = self.encode(f(b))
    override private[ceesvee] def encodeInto(b: B, out: Array[String], offset: Int) = {
      self.encodeInto(f(b), out, offset)
    }
  }

  final def product[B](fb: CsvRecordEncoder[B]): CsvRecordEncoder[(A, B)] = new CsvRecordEncoder[(A, B)] {
    private val selfNumFields = self.numFields
    override val numFields = selfNumFields + fb.numFields
    override def encode(t: (A, B)) = {
      val out = new Array[String](numFields)
      encodeInto(t, out, 0)
      ArraySeq.unsafeWrapArray(out)
    }
    override private[ceesvee] def encodeInto(t: (A, B), out: Array[String], offset: Int) = {
      self.encodeInto(t._1, out, offset)
      fb.encodeInto(t._2, out, offset + selfNumFields)
    }
  }
}
object CsvRecordEncoder extends CsvRecordEncoder1 {

  def apply[T](using E: CsvRecordEncoder[T]): CsvRecordEncoder[T] = E

  // Cache hit is keyed on the default field codec instance; newField is the uncached constructor.
  @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
  private[ceesvee] def cachedField[T](using E: CsvFieldEncoder[T]): CsvRecordEncoder[T] = {
    if (E eq CsvFieldEncoder.string) fieldString.asInstanceOf[CsvRecordEncoder[T]]
    else if (E eq CsvFieldEncoder.boolean) fieldBoolean.asInstanceOf[CsvRecordEncoder[T]]
    else if (E eq CsvFieldEncoder.int) fieldInt.asInstanceOf[CsvRecordEncoder[T]]
    else if (E eq CsvFieldEncoder.long) fieldLong.asInstanceOf[CsvRecordEncoder[T]]
    else if (E eq CsvFieldEncoder.float) fieldFloat.asInstanceOf[CsvRecordEncoder[T]]
    else if (E eq CsvFieldEncoder.double) fieldDouble.asInstanceOf[CsvRecordEncoder[T]]
    else newField(E)
  }

  private[ceesvee] final class FieldEncoder[T](fieldEncoder: CsvFieldEncoder[T]) extends CsvRecordEncoder[T] {
    override val numFields = 1
    override def encode(t: T) = ArraySeq.unsafeWrapArray(Array(fieldEncoder.encode(t)))
    override private[ceesvee] def encodeInto(t: T, out: Array[String], offset: Int) = {
      out.update(offset, fieldEncoder.encode(t))
    }
  }

  private[ceesvee] def newField[T](E: CsvFieldEncoder[T]): CsvRecordEncoder[T] = new FieldEncoder(E)

  private[ceesvee] final class OptionalEncoder[T](E: CsvRecordEncoder[T]) extends CsvRecordEncoder[Option[T]] {
    private val empty = ArraySeq.fill(E.numFields)("")
    override val numFields = E.numFields
    override def encode(t: Option[T]) = t match {
      case Some(v) => E.encode(v)
      case None => empty
    }

    @SuppressWarnings(Array("org.wartremover.warts.Var", "org.wartremover.warts.While"))
    override private[ceesvee] def encodeInto(t: Option[T], out: Array[String], offset: Int) = {
      t match {
        case Some(v) => E.encodeInto(v, out, offset)
        case None =>
          var i = 0
          while (i < numFields) {
            out.update(offset + i, "")
            i += 1
          }
      }
    }
  }
}

// cache common field record encoders
sealed trait CsvRecordEncoder1 extends CsvRecordEncoder2 { self: CsvRecordEncoder.type =>

  lazy val fieldString: CsvRecordEncoder[String] = newField(CsvFieldEncoder.string)
  lazy val fieldBoolean: CsvRecordEncoder[Boolean] = newField(CsvFieldEncoder.boolean)
  lazy val fieldInt: CsvRecordEncoder[Int] = newField(CsvFieldEncoder.int)
  lazy val fieldLong: CsvRecordEncoder[Long] = newField(CsvFieldEncoder.long)
  lazy val fieldFloat: CsvRecordEncoder[Float] = newField(CsvFieldEncoder.float)
  lazy val fieldDouble: CsvRecordEncoder[Double] = newField(CsvFieldEncoder.double)
}

sealed trait CsvRecordEncoder2 extends CsvRecordEncoder3 { self: CsvRecordEncoder.type =>

  given field[T](using CsvFieldEncoder[T]): CsvRecordEncoder[T] = cachedField[T]
}

sealed trait CsvRecordEncoder3 extends CsvRecordEncoder4 { self: CsvRecordEncoder.type =>

  given optional[T](using E: CsvRecordEncoder[T], ev: T <:!< Option[?]): CsvRecordEncoder[Option[T]] =
    new CsvRecordEncoder.OptionalEncoder(E)
}

sealed trait CsvRecordEncoder4 extends CsvRecordEncoderDerive { self: CsvRecordEncoder.type =>

  @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
  given ContravariantSemigroupalCsvRecordEncoder[F[_[_]]](using
    CatsContravariantSemigroupal[F],
  ): F[CsvRecordEncoder] = {
    new cats.ContravariantSemigroupal[CsvRecordEncoder] {
      override def contramap[A, B](fa: CsvRecordEncoder[A])(f: B => A) = fa.contramap(f)
      override def product[A, B](fa: CsvRecordEncoder[A], fb: CsvRecordEncoder[B]) = fa.product(fb)
    }.asInstanceOf[F[CsvRecordEncoder]]
  }
}

// https://blog.7mind.io/no-more-orphans.html
final abstract class CatsContravariantSemigroupal[F[_[_]]]
object CatsContravariantSemigroupal {
  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  @inline given get: CatsContravariantSemigroupal[cats.ContravariantSemigroupal] = null
}
