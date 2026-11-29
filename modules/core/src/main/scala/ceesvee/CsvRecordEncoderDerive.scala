package ceesvee

import scala.collection.immutable.ArraySeq
import scala.compiletime.erasedValue
import scala.compiletime.summonInline
import scala.deriving.Mirror

@SuppressWarnings(Array("org.wartremover.warts.Recursion"))
trait CsvRecordEncoderDerive { self: CsvRecordEncoder.type =>

  inline def summonAll[T <: Tuple]: List[CsvRecordEncoder[?]] = inline erasedValue[T] match {
    case _: EmptyTuple => Nil
    case _: (t *: ts) => summonInline[CsvRecordEncoder[t]] :: summonAll[ts]
  }

  inline def derived[A](using m: Mirror.ProductOf[A]): CsvRecordEncoder[A] = {
    lazy val encoders = summonAll[m.MirroredElemTypes]
    new CsvRecordEncoderInstance(encoders)
  }
}

class CsvRecordEncoderInstance[A](encoders: => List[CsvRecordEncoder[?]]) extends CsvRecordEncoder[A] {
  private lazy val state = {
    val instances = encoders.toArray
    val fieldCounts = instances.map(_.numFields)
    new CsvRecordEncoderInstance.State(instances, fieldCounts, fieldCounts.sum)
  }

  override def numFields = state.numFields

  override def encode(a: A) = {
    val s = state
    val out = new Array[String](s.numFields)
    encodeIntoState(s, a, out, 0)
    ArraySeq.unsafeWrapArray(out)
  }

  override private[ceesvee] def encodeInto(a: A, out: Array[String], offset: Int) = {
    encodeIntoState(state, a, out, offset)
  }

  @SuppressWarnings(Array(
    "org.wartremover.warts.AsInstanceOf",
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  private def encodeIntoState(s: CsvRecordEncoderInstance.State, a: A, out: Array[String], offset: Int): Unit = {
    val instances = s.instances
    val fieldCounts = s.fieldCounts
    val count = instances.length
    val product: Product = a.asInstanceOf[Product]

    var index = 0
    var currentOffset = offset
    while (index < count) {
      val encoder = instances(index).asInstanceOf[CsvRecordEncoder[Any]]
      encoder.encodeInto(product.productElement(index), out, currentOffset)
      currentOffset += fieldCounts(index)
      index += 1
    }
  }

  @SuppressWarnings(Array(
    "org.wartremover.warts.AsInstanceOf",
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  override private[ceesvee] def appendTo(a: A, builder: java.lang.StringBuilder, hasField: Boolean): Boolean = {
    val instances = state.instances
    val count = instances.length
    val product: Product = a.asInstanceOf[Product]

    var index = 0
    var written = hasField
    while (index < count) {
      val encoder = instances(index).asInstanceOf[CsvRecordEncoder[Any]]
      written = encoder.appendTo(product.productElement(index), builder, written)
      index += 1
    }
    written
  }
}
private object CsvRecordEncoderInstance {
  private final class State(
    val instances: Array[CsvRecordEncoder[?]],
    val fieldCounts: Array[Int],
    val numFields: Int,
  )
}
