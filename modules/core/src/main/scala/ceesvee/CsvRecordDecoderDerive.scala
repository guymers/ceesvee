package ceesvee

import scala.collection.immutable.SortedMap
import scala.compiletime.erasedValue
import scala.compiletime.summonInline
import scala.deriving.Mirror

@SuppressWarnings(Array("org.wartremover.warts.Recursion"))
trait CsvRecordDecoderDerive { self: CsvRecordDecoder.type =>

  inline def summonAll[T <: Tuple]: List[CsvRecordDecoder[?]] = inline erasedValue[T] match {
    case _: EmptyTuple => Nil
    case _: (t *: ts) => summonInline[CsvRecordDecoder[t]] :: summonAll[ts]
  }

  inline def derived[A](using m: Mirror.ProductOf[A]): CsvRecordDecoder[A] = {
    lazy val decoders = summonAll[m.MirroredElemTypes]
    new CsvRecordDecoderInstance[A](m, decoders)
  }
}

class CsvRecordDecoderInstance[A](
  m: Mirror.ProductOf[A],
  decoders: => List[CsvRecordDecoder[?]],
) extends CsvRecordDecoder[A] {
  private lazy val state = {
    val instances = decoders.toArray
    val fieldCounts = instances.map(_.numFields)
    new CsvRecordDecoderInstance.State(instances, fieldCounts, fieldCounts.sum)
  }

  override def numFields = state.numFields

  override def decode(fields: IndexedSeq[String]) = decodeAt(fields, 0, fields.length)

  @SuppressWarnings(Array(
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  override private[ceesvee] def decodeAt(fields: IndexedSeq[String], offset: Int, length: Int) = {
    val s = state
    val instances = s.instances
    val fieldCounts = s.fieldCounts
    val count = instances.length
    val values = Array.ofDim[Any](count)

    var errors: Option[CsvRecordDecoderInstance.ErrorsBuilder] = None

    var index = 0
    var localOffset = 0
    var absoluteOffset = offset

    while (index < count) {
      val num = fieldCounts(index)
      val errOpt: Option[CsvRecordDecoder.Errors] = instances(index) match {
        case direct: CsvRecordDecoder.DirectFieldDecoder[?] =>
          direct.decodeAtInto(fields, absoluteOffset, values, index)
        case other =>
          other.decodeAt(fields, absoluteOffset, num) match {
            case Right(v) =>
              values.update(index, v)
              None
            case Left(error) =>
              Some(error)
          }
      }
      errOpt match {
        case Some(error) =>
          val acc = errors match {
            case Some(a) => a
            case None =>
              val a = new CsvRecordDecoderInstance.ErrorsBuilder
              errors = Some(a)
              a
          }
          acc.add(error, localOffset)
        case None => ()
      }
      index += 1
      localOffset += num
      absoluteOffset += num
    }

    errors match {
      case Some(acc) => Left(acc.result(fields))
      case None => Right(m.fromProduct(new CsvRecordDecoderInstance.ArrayProduct(values)))
    }
  }
}
private object CsvRecordDecoderInstance {
  private final class State(
    val instances: Array[CsvRecordDecoder[?]],
    val fieldCounts: Array[Int],
    val numFields: Int,
  )

  @SuppressWarnings(Array("org.wartremover.warts.MutableDataStructures"))
  private final class ErrorsBuilder {
    private val fieldErrors = SortedMap.newBuilder[Int, CsvRecordDecoder.Errors.Field]
    private val recordErrors = List.newBuilder[CsvRecordDecoder.Errors.Record]

    def add(error: CsvRecordDecoder.Errors, localOffset: Int): Unit = {
      // Field indices are relative to the nested decoder, so shift them by this field's offset.
      error.errors.foreachEntry { case (k, v) =>
        val _ = fieldErrors.addOne((k + localOffset, v))
      }
      val _ = recordErrors.addAll(error.records)
    }

    def result(fields: IndexedSeq[String]): CsvRecordDecoder.Errors = {
      CsvRecordDecoder.Errors(fields, fieldErrors.result(), recordErrors.result())
    }
  }

  private final class ArrayProduct(elems: Array[Any]) extends Product {
    override def productArity = elems.length
    override def productElement(n: Int) = elems(n)
    override def canEqual(that: Any) = true
  }
}
