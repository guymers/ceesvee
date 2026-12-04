package ceesvee

import scala.collection.immutable.ArraySeq
import scala.collection.immutable.SortedMap
import scala.util.control.NoStackTrace

final class CsvHeader[T] private (
  val headers: ::[String],
  private[ceesvee] val D: CsvRecordDecoder[T],
) {

  /**
   * Create a decoder that maps the given header columns to the expected
   * headers.
   *
   * If a column name occurs more than once the first occurrence is used.
   */
  def create(headerFields: Iterable[String]): Either[CsvHeader.MissingHeaders, CsvHeader.Decoder[T]] = {
    val headerFieldsWithIndex = headerFields.iterator.zipWithIndex.distinctBy(_._1).toMap
    val (missing, ordering) = headers.partitionMap { header =>
      headerFieldsWithIndex.get(header).toRight(header)
    }

    missing match {
      case Nil => Right(CsvHeader.Decoder.create(headers, ordering)(using D))
      case h :: t => Left(CsvHeader.MissingHeaders.from(::(h, t)))
    }
  }
}
object CsvHeader {

  final case class MissingHeaders(missing: ::[String])
    extends RuntimeException(s"Missing headers: ${missing.mkString(", ")}")
    with NoStackTrace
  object MissingHeaders {

    @SuppressWarnings(Array("org.wartremover.warts.IterableOps"))
    private[ceesvee] def from(missing: ::[String]): MissingHeaders = {
      val sorted = missing.sorted
      // `missing` is non-empty, so `sorted` is too
      MissingHeaders(::(sorted.head, sorted.tail))
    }
  }

  /**
   * @param raw
   *   the raw record, keyed by header
   * @param errors
   *   errors against individual columns, keyed by header
   * @param records
   *   errors against the whole record
   */
  final case class Errors(
    raw: Map[String, String],
    errors: SortedMap[String, CsvRecordDecoder.Errors.Field],
    records: List[CsvRecordDecoder.Errors.Record],
  ) extends RuntimeException with NoStackTrace {
    private lazy val message = {
      val recordReasons = records.map(e => s"record ${e.toString}")
      val columnReasons = errors.toList.map({ case (h, e) => s"column $h ${e.toString}" })
      s"Failed to decode ${raw.mkString(",").take(64)} because: ${(recordReasons ++ columnReasons).mkString(";")}"
    }

    override def getMessage = message
  }

  /**
   * A record decoder that decodes fields based on the names of the headers
   * provided.
   *
   * The number of headers must equal the number of fields `D` decodes, which is
   * checked at runtime. Header names must be unique, which is also checked at
   * runtime.
   */
  def create[T](headers: ::[String])(using D: CsvRecordDecoder[T]): CsvHeader[T] = {
    createUnsafe(headers, D)
  }

  /**
   * A record decoder that decodes fields based on the names of the headers
   * provided.
   *
   * The number of headers must equal the number of fields `D` decodes, which is
   * checked at runtime. Header names must be unique, which is also checked at
   * runtime.
   */
  @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
  def createFromTuple[T, H <: Tuple](headers: H)(using
    D: CsvRecordDecoder[T],
    evNonEmpty: H <:< NonEmptyTuple,
    evAllStrings: Tuple.Union[H] <:< String,
  ): CsvHeader[T] = {
    val nonEmpty: NonEmptyTuple = evNonEmpty(headers)
    val cons = ::(nonEmpty.head.asInstanceOf[String], nonEmpty.tail.toList.asInstanceOf[List[String]])

    createUnsafe(cons, D)
  }

  private[ceesvee] def createUnsafe[T](headers: ::[String], D: CsvRecordDecoder[T]): CsvHeader[T] = {
    require(
      headers.sizeIs == D.numFields,
      s"Expected ${D.numFields.toString} headers, got ${headers.length.toString}",
    )

    val duplicates = headers.diff(headers.distinct).distinct
    require(duplicates.isEmpty, s"Duplicate headers: ${duplicates.mkString(", ")}")

    new CsvHeader[T](headers, D)
  }

  sealed trait Decoder[A] {
    def withHeaders(fields: IndexedSeq[String]): Map[String, String]
    def decode(fields: IndexedSeq[String]): Either[Errors, A]
  }
  object Decoder {

    /**
     * A record decoder that re-orders the record to match the expected
     * ordering.
     *
     * @param ordering
     *   maps the expected index to the index of the header column.
     */
    private[ceesvee] def create[T](
      headers: ::[String],
      ordering: Seq[Int],
    )(using D: CsvRecordDecoder[T]): Decoder[T] = {

      val length = ordering.length
      val headerIndices = ordering.zip(headers)
      val headerArray = headers.toArray

      def convertError(error: CsvRecordDecoder.Errors, fields: Map[String, String]) = {
        val fieldErrors = error.errors.map { case (i, error) =>
          val headerName =
            if (i >= 0 && i < headerArray.length) headerArray(i)
            else s"<${i.toString}>"
          headerName -> error
        }
        Errors(fields, fieldErrors, error.records)
      }

      if (ordering.zipWithIndex.forall({ case (a, b) => a == b })) {
        new Decoder[T] {
          override def withHeaders(fields: IndexedSeq[String]) = headers.iterator.zip(fields).toMap
          @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
          override def decode(fields: IndexedSeq[String]) = D.decode(fields) match {
            case r @ Right(_) => r.asInstanceOf[Either[Errors, T]]
            case Left(err) => Left(convertError(err, withHeaders(fields)))
          }
        }
      } else {
        // number of row fields needed to cover every expected header
        val requiredFieldsCount = ordering.maxOption.getOrElse(0) + 1
        val orderingArray = ordering.toArray

        new Decoder[T] {
          @SuppressWarnings(Array("org.wartremover.warts.SeqApply"))
          override def withHeaders(fields: IndexedSeq[String]) = {
            val fieldsLength = fields.length

            headerIndices.flatMap { case (fieldIndex, header) =>
              if (fieldIndex < fieldsLength) Some((header, fields(fieldIndex))) else None
            }.toMap
          }
          @SuppressWarnings(Array(
            "org.wartremover.warts.AsInstanceOf",
            "org.wartremover.warts.MutableDataStructures",
            "org.wartremover.warts.SeqApply",
            "org.wartremover.warts.Var",
            "org.wartremover.warts.While",
          ))
          override def decode(fields: IndexedSeq[String]) = {
            val fieldsLength = fields.length
            val reordered = Array.ofDim[String](length)

            if (fieldsLength >= requiredFieldsCount) {
              var i = 0
              while (i < length) {
                reordered.update(i, fields(orderingArray(i)))
                i += 1
              }

              D.decode(ArraySeq.unsafeWrapArray(reordered)) match {
                case r @ Right(_) => r.asInstanceOf[Either[Errors, T]]
                case Left(err) => Left(convertError(err, withHeaders(fields)))
              }
            } else {
              val missingBuilder = SortedMap.newBuilder[Int, CsvRecordDecoder.Errors.Field]
              var i = 0
              while (i < length) {
                val fieldIndex = orderingArray(i)
                if (fieldIndex < fieldsLength) {
                  reordered.update(i, fields(fieldIndex))
                } else {
                  reordered.update(i, CsvRecordDecoder.MissingField)
                  val _ = missingBuilder.addOne((i, CsvRecordDecoder.Errors.Field.Missing))
                }
                i += 1
              }
              val missing = missingBuilder.result()

              D.decode(ArraySeq.unsafeWrapArray(reordered)) match {
                case Right(_) =>
                  Left(convertError(CsvRecordDecoder.Errors(fields, missing, Nil), withHeaders(fields)))
                case Left(error) =>
                  val errors = SortedMap.from(error.errors ++ missing)
                  Left(convertError(error.copy(errors = errors), withHeaders(fields)))
              }
            }
          }
        }
      }
    }
  }
}
