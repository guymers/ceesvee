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

  /**
   * Append `a` directly as formatted CSV fields to `builder`.
   *
   * `hasField` indicates whether a field has already been appended to `builder`
   * (and therefore whether a leading comma is required before the next field).
   * Returns `true` if any field has been appended (either previously or by this
   * call), or `false` otherwise.
   *
   * The default implementation delegates to `encode` and verifies that it
   * returns `numFields` values. Implementations that would otherwise allocate
   * intermediate collections should override this.
   */
  @SuppressWarnings(Array(
    "org.wartremover.warts.SeqApply",
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  private[ceesvee] def appendTo(a: A, builder: java.lang.StringBuilder, hasField: Boolean): Boolean = {
    val encoded = encode(a)
    val len = encoded.length
    val expected = numFields
    require(
      len == expected,
      s"CsvRecordEncoder.encode returned ${len.toString} fields, expected ${expected.toString} (numFields)",
    )
    var written = hasField
    var i = 0
    while (i < len) {
      if (written) {
        val _ = builder.append(',')
      }
      CsvWriter.appendField(builder, encoded(i))
      written = true
      i += 1
    }
    written
  }

  final def contramap[B](f: B => A): CsvRecordEncoder[B] = new CsvRecordEncoder[B] {
    override val numFields = self.numFields
    override def encode(b: B) = self.encode(f(b))
    override private[ceesvee] def encodeInto(b: B, out: Array[String], offset: Int) = {
      self.encodeInto(f(b), out, offset)
    }
    override private[ceesvee] def appendTo(b: B, builder: java.lang.StringBuilder, hasField: Boolean) = {
      self.appendTo(f(b), builder, hasField)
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
    override private[ceesvee] def appendTo(t: (A, B), builder: java.lang.StringBuilder, hasField: Boolean) = {
      val afterFirst = self.appendTo(t._1, builder, hasField)
      fb.appendTo(t._2, builder, afterFirst)
    }
  }
}
object CsvRecordEncoder extends CsvRecordEncoder1 {

  def apply[T](using E: CsvRecordEncoder[T]): CsvRecordEncoder[T] = E

  private[ceesvee] def createField[T](using E: CsvFieldEncoder[T]): CsvRecordEncoder[T] = {
    new CsvRecordEncoder[T] {
      override val numFields = 1
      override def encode(t: T) = ArraySeq.unsafeWrapArray(Array(E.encode(t)))
      override private[ceesvee] def encodeInto(t: T, out: Array[String], offset: Int) = {
        out.update(offset, E.encode(t))
      }
      override private[ceesvee] def appendTo(t: T, builder: java.lang.StringBuilder, hasField: Boolean) = {
        if (hasField) {
          val _ = builder.append(',')
        }
        CsvWriter.appendField(builder, E.encode(t))
        true
      }
    }
  }
}

// cache common field record encoders
sealed trait CsvRecordEncoder1 extends CsvRecordEncoder2 { self: CsvRecordEncoder.type =>

  given fieldString: CsvRecordEncoder[String] = createField[String]
  given fieldBoolean: CsvRecordEncoder[Boolean] = new CsvRecordEncoder[Boolean] {
    override val numFields = 1
    override def encode(t: Boolean) = ArraySeq.unsafeWrapArray(Array(if (t) "true" else "false"))
    override private[ceesvee] def encodeInto(t: Boolean, out: Array[String], offset: Int) = {
      out.update(offset, if (t) "true" else "false")
    }
    override private[ceesvee] def appendTo(t: Boolean, builder: java.lang.StringBuilder, hasField: Boolean) = {
      if (hasField) {
        val _ = builder.append(',')
      }
      val _ = builder.append(if (t) "true" else "false")
      true
    }
  }
  given fieldInt: CsvRecordEncoder[Int] = new CsvRecordEncoder[Int] {
    override val numFields = 1
    override def encode(t: Int) = ArraySeq.unsafeWrapArray(Array(t.toString))
    override private[ceesvee] def encodeInto(t: Int, out: Array[String], offset: Int) = {
      out.update(offset, t.toString)
    }
    override private[ceesvee] def appendTo(t: Int, builder: java.lang.StringBuilder, hasField: Boolean) = {
      if (hasField) {
        val _ = builder.append(',')
      }
      val _ = builder.append(t)
      true
    }
  }
  given fieldLong: CsvRecordEncoder[Long] = new CsvRecordEncoder[Long] {
    override val numFields = 1
    override def encode(t: Long) = ArraySeq.unsafeWrapArray(Array(t.toString))
    override private[ceesvee] def encodeInto(t: Long, out: Array[String], offset: Int) = {
      out.update(offset, t.toString)
    }
    override private[ceesvee] def appendTo(t: Long, builder: java.lang.StringBuilder, hasField: Boolean) = {
      if (hasField) {
        val _ = builder.append(',')
      }
      val _ = builder.append(t)
      true
    }
  }
  given fieldFloat: CsvRecordEncoder[Float] = new CsvRecordEncoder[Float] {
    override val numFields = 1
    override def encode(t: Float) = ArraySeq.unsafeWrapArray(Array(t.toString))
    override private[ceesvee] def encodeInto(t: Float, out: Array[String], offset: Int) = {
      out.update(offset, t.toString)
    }
    override private[ceesvee] def appendTo(t: Float, builder: java.lang.StringBuilder, hasField: Boolean) = {
      if (hasField) {
        val _ = builder.append(',')
      }
      val _ = builder.append(t)
      true
    }
  }
  given fieldDouble: CsvRecordEncoder[Double] = new CsvRecordEncoder[Double] {
    override val numFields = 1
    override def encode(t: Double) = ArraySeq.unsafeWrapArray(Array(t.toString))
    override private[ceesvee] def encodeInto(t: Double, out: Array[String], offset: Int) = {
      out.update(offset, t.toString)
    }
    override private[ceesvee] def appendTo(t: Double, builder: java.lang.StringBuilder, hasField: Boolean) = {
      if (hasField) {
        val _ = builder.append(',')
      }
      val _ = builder.append(t)
      true
    }
  }
}

sealed trait CsvRecordEncoder2 extends CsvRecordEncoder3 { self: CsvRecordEncoder.type =>

  given field[T](using CsvFieldEncoder[T]): CsvRecordEncoder[T] = createField[T]
}

sealed trait CsvRecordEncoder3 extends CsvRecordEncoder4 { self: CsvRecordEncoder.type =>

  given optional[T](using E: CsvRecordEncoder[T], ev: T <:!< Option[?]): CsvRecordEncoder[Option[T]] = {
    val empty = ArraySeq.fill(E.numFields)("")

    new CsvRecordEncoder[Option[T]] {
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

      @SuppressWarnings(Array("org.wartremover.warts.Var", "org.wartremover.warts.While"))
      override private[ceesvee] def appendTo(t: Option[T], builder: java.lang.StringBuilder, hasField: Boolean) = {
        t match {
          case Some(v) => E.appendTo(v, builder, hasField)
          case None =>
            var written = hasField
            var i = 0
            while (i < numFields) {
              if (written) {
                val _ = builder.append(',')
              }
              written = true
              i += 1
            }
            written
        }
      }
    }
  }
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
