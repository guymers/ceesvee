package ceesvee

import cats.Apply
import cats.Eq
import cats.laws.discipline.ApplyTests
import cats.syntax.apply.*
import cats.syntax.eq.*
import munit.DisciplineSuite
import org.scalacheck.Arbitrary
import org.scalacheck.Cogen
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

import scala.collection.immutable.SortedMap

class CsvRecordDecoderLaws extends DisciplineSuite {
  import CsvRecordDecoderLaws.*

  checkAll(
    "Apply[CsvRecordDecoder]",
    ApplyTests[CsvRecordDecoder].apply[A, B, C],
  )

  property("Apply[CsvRecordDecoder]: ap consistent with product and map") {
    forAll { (fab: CsvRecordDecoder[A => B], fa: CsvRecordDecoder[A]) =>
      val F = Apply[CsvRecordDecoder]
      F.ap(fab)(fa) === F.map(F.product(fab, fa)) { case (f, a) => f(a) }
    }
  }

  property("Apply[CsvRecordDecoder]: map2 consistent with ap and map") {
    forAll { (fa: CsvRecordDecoder[A], fb: CsvRecordDecoder[B], f: (A, B) => C) =>
      val F = Apply[CsvRecordDecoder]
      F.map2(fa, fb)(f) === F.ap(F.map(fa)(a => (b: B) => f(a, b)))(fb)
    }
  }

  property("Apply[CsvRecordDecoder]: mapN consistent with derived") {
    forAll { (fa: CsvRecordDecoder[A], fb: CsvRecordDecoder[B], fc: CsvRecordDecoder[C]) =>
      given CsvRecordDecoder[A] = fa
      given CsvRecordDecoder[B] = fb
      given CsvRecordDecoder[C] = fc
      val derived = CsvRecordDecoder.derived[ABC]
      val composed = (fa, fb, fc).mapN(ABC.apply)
      composed === derived
    }
  }
}

object CsvRecordDecoderLaws {

  case class A(v: Boolean) derives CsvRecordDecoder
  case class B(v: Int) derives CsvRecordDecoder
  case class C(v: String) derives CsvRecordDecoder
  case class Pair(b: Boolean, i: Int) derives CsvRecordDecoder
  case class ABC(a: A, b: B, c: C)

  given arbitraryA: Arbitrary[A] = Arbitrary(Arbitrary.arbBool.arbitrary.map(A.apply))
  given arbitraryB: Arbitrary[B] = Arbitrary(Arbitrary.arbInt.arbitrary.map(B.apply))
  given arbitraryC: Arbitrary[C] = Arbitrary(Arbitrary.arbString.arbitrary.map(C.apply))

  given cogenA: Cogen[A] = Cogen.cogenBoolean.contramap(_.v)
  given cogenB: Cogen[B] = Cogen.cogenInt.contramap(_.v)
  given cogenC: Cogen[C] = Cogen.cogenString.contramap(_.v)
  given cogenPair: Cogen[Pair] = Cogen[(Boolean, Int)].contramap(p => (p.b, p.i))

  given eqA: Eq[A] = Eq.fromUniversalEquals
  given eqB: Eq[B] = Eq.fromUniversalEquals
  given eqC: Eq[C] = Eq.fromUniversalEquals
  given eqABC: Eq[ABC] = Eq.fromUniversalEquals
  given eqErrors: Eq[CsvRecordDecoder.Errors] = Eq.fromUniversalEquals

  private val genReason: Gen[String] = Gen.oneOf("err1", "err2", "err3", "bad record", "invalid")

  private def genNonEmptyBaseDecoder[T](using Arbitrary[T]): Gen[CsvRecordDecoder[T]] = Gen.oneOf(
    // 1-field built-in decoders
    Arbitrary.arbitrary[Boolean => T].map(CsvRecordDecoder[Boolean].map),
    Arbitrary.arbitrary[Int => T].map(CsvRecordDecoder[Int].map),
    Arbitrary.arbitrary[String => T].map(CsvRecordDecoder[String].map),
    Arbitrary.arbitrary[Option[Int] => T].map(CsvRecordDecoder[Option[Int]].map),
    // 2-field derived and optional derived decoders
    Arbitrary.arbitrary[Pair => T].map(CsvRecordDecoder[Pair].map),
    Arbitrary.arbitrary[Option[Pair] => T].map(CsvRecordDecoder[Option[Pair]].map),
    // 1-field custom decoder overriding only `decode` (exercises default `decodeAt` slicing + `withRaw`)
    for {
      f <- Arbitrary.arbitrary[String => T]
      fieldErr <- genReason
      recordErr <- genReason
    } yield new CsvRecordDecoder[T] {
      override val numFields = 1
      override def decode(fields: IndexedSeq[String]) = {
        if (fields.isEmpty || (fields.head eq CsvRecordDecoder.MissingField)) {
          Left(CsvRecordDecoder.Errors(fields, SortedMap(0 -> CsvRecordDecoder.Errors.Field.Missing), Nil))
        } else {
          fields.head match {
            case "bad" =>
              Left(CsvRecordDecoder.Errors(
                fields,
                SortedMap(0 -> CsvRecordDecoder.Errors.Field.Custom(fieldErr)),
                List(CsvRecordDecoder.Errors.Record(recordErr)),
              ))
            case "" =>
              Left(CsvRecordDecoder.Errors(
                fields,
                SortedMap.empty,
                List(CsvRecordDecoder.Errors.Record(recordErr)),
              ))
            case s => Right(f(s))
          }
        }
      }
    },
    // 2-field custom decoder overriding only `decode`
    for {
      f <- Arbitrary.arbitrary[(String, String) => T]
      err0 <- genReason
      err1 <- genReason
      recErr <- genReason
    } yield new CsvRecordDecoder[T] {
      override val numFields = 2
      override def decode(fields: IndexedSeq[String]) = {
        val e0 =
          if (fields.isEmpty || (fields(0) eq CsvRecordDecoder.MissingField)) Some(0 -> CsvRecordDecoder.Errors.Field.Missing)
          else if (fields(0) == "bad") Some(0 -> CsvRecordDecoder.Errors.Field.Custom(err0))
          else None
        val e1 =
          if (fields.length < 2 || (fields(1) eq CsvRecordDecoder.MissingField)) Some(1 -> CsvRecordDecoder.Errors.Field.Missing)
          else if (fields(1) == "bad") Some(1 -> CsvRecordDecoder.Errors.Field.Custom(err1))
          else None
        val fieldErrors = SortedMap.from(e0.toList ++ e1.toList)
        val recordErrors = if (fields.nonEmpty && fields(0) == "0") List(CsvRecordDecoder.Errors.Record(recErr)) else Nil
        if (fieldErrors.nonEmpty || recordErrors.nonEmpty) {
          Left(CsvRecordDecoder.Errors(fields, fieldErrors, recordErrors))
        } else {
          Right(f(fields(0), fields(1)))
        }
      }
    },
  )

  private def genBaseDecoder[T](using Arbitrary[T]): Gen[CsvRecordDecoder[T]] = Gen.frequency(
    // 0-field constant success
    1 -> Arbitrary.arbitrary[T].map { value =>
      new CsvRecordDecoder[T] {
        override val numFields = 0
        override def decode(fields: IndexedSeq[String]) = Right(value)
      }
    },
    // 0-field constant record failure (using default decodeAt)
    1 -> genReason.map { reason =>
      new CsvRecordDecoder[T] {
        override val numFields = 0
        override def decode(fields: IndexedSeq[String]) = {
          Left(CsvRecordDecoder.Errors(fields, SortedMap.empty, List(CsvRecordDecoder.Errors.Record(reason))))
        }
      }
    },
    8 -> genNonEmptyBaseDecoder[T],
  )

  private def genDecoder[T](depth: Int)(using Arbitrary[T]): Gen[CsvRecordDecoder[T]] = {
    if (depth <= 0) {
      genBaseDecoder[T]
    } else {
      Gen.oneOf(
        genBaseDecoder[T],
        // emap with conditional or unconditional record error
        for {
          base <- genBaseDecoder[Int]
          f <- Arbitrary.arbitrary[Int => T]
          reason <- genReason
          alwaysFail <- Arbitrary.arbBool.arbitrary
        } yield base.emap { i =>
          if (alwaysFail || i == 0) Left(reason) else Right(f(i))
        },
        // emapAtIndex with custom field error on a valid field index
        for {
          base <- Gen.oneOf(
            CsvRecordDecoder[Pair],
            CsvRecordDecoder[Int].map(i => Pair(i % 2 == 0, i)),
          )
          f <- Arbitrary.arbitrary[Pair => T]
          idx <- Gen.choose(0, base.numFields - 1)
          reason <- genReason
          alwaysFail <- Arbitrary.arbBool.arbitrary
        } yield base.emapAtIndex { p =>
          if (alwaysFail || p.i == 0) Left((idx, reason)) else Right(f(p))
        },
        // optional wrapping a generated non-Option, non-empty decoder (including custom decoders)
        for {
          base <- genNonEmptyBaseDecoder[Int]
          f <- Arbitrary.arbitrary[Option[Int] => T]
        } yield CsvRecordDecoder.optional(using base).map(f),
        // composed with map2
        for {
          left <- genBaseDecoder[Boolean]
          right <- genDecoder[Int](depth - 1)
          f <- Arbitrary.arbitrary[(Boolean, Int) => T]
        } yield left.map2(right)(f),
        // composed with ap
        for {
          left <- genBaseDecoder[Int]
          right <- genDecoder[String](depth - 1)
          f <- Arbitrary.arbitrary[(Int, String) => T]
        } yield right.ap(left.map(i => (s: String) => f(i, s))),
      )
    }
  }

  given arbitraryFA: Arbitrary[CsvRecordDecoder[A]] = Arbitrary(
    Gen.frequency(1 -> Gen.const(CsvRecordDecoder[A]), 4 -> genDecoder[A](depth = 1)),
  )
  given arbitraryFB: Arbitrary[CsvRecordDecoder[B]] = Arbitrary(
    Gen.frequency(1 -> Gen.const(CsvRecordDecoder[B]), 4 -> genDecoder[B](depth = 1)),
  )
  given arbitraryFC: Arbitrary[CsvRecordDecoder[C]] = Arbitrary(
    Gen.frequency(1 -> Gen.const(CsvRecordDecoder[C]), 4 -> genDecoder[C](depth = 1)),
  )
  given arbitraryFAB: Arbitrary[CsvRecordDecoder[A => B]] = Arbitrary(genDecoder[A => B](depth = 1))
  given arbitraryFBC: Arbitrary[CsvRecordDecoder[B => C]] = Arbitrary(genDecoder[B => C](depth = 1))

  private val uniformTokens = {
    Vector("true", "false", "0", "1", "42", "", "bad", CsvRecordDecoder.MissingField)
  }

  private val mixedPatterns = Vector(
    Vector("true", "42", "hello"),
    Vector("false", "0", ""),
    Vector("bad", "42", "true"),
    Vector("true", "bad", "0"),
    Vector("42", "true", "bad"),
    Vector("bad", "", "true", "0"),
    Vector("", "bad", "false", "1"),
    Vector(CsvRecordDecoder.MissingField, "bad", "0", "true"),
  )

  private def cycleTo(pattern: Vector[String], length: Int) = {
    Vector.tabulate(length)(i => pattern(i % pattern.length))
  }

  private def sampleRows(numFields: Int) = {
    val shortRows =
      if (numFields <= 1) Vector.empty
      else Vector(
        Vector.fill(numFields - 1)("true"),
        Vector.fill(numFields - 1)("42"),
        Vector.fill(numFields / 2)("bad"),
      )

    val uniformExact = uniformTokens.map(t => Vector.fill(numFields)(t))
    val uniformExtra = uniformTokens.map(t => Vector.fill(numFields + 1)(t))

    val mixedExact = mixedPatterns.map(cycleTo(_, numFields))
    val mixedExtra = mixedPatterns.map(cycleTo(_, numFields + 2))

    val base = Vector.tabulate(numFields)(j => if (j % 2 == 0) "true" else "42")
    val singleFailures = (0 until math.min(numFields, 6)).toVector.flatMap { i =>
      Vector(
        base.updated(i, "bad"),
        base.updated(i, ""),
        base.updated(i, CsvRecordDecoder.MissingField),
      )
    }

    Vector(Vector.empty[String]) ++ shortRows ++ uniformExact ++ uniformExtra ++ mixedExact ++ mixedExtra ++ singleFailures
  }

  private val decodeAtPrefix = Vector("prefix", "bad")
  private val decodeAtSuffix = Vector("suffix")

  private def sampleDecodeAtInputs(numFields: Int) = {
    val exactAndLong = Vector(
      Vector.fill(numFields)("true"),
      Vector.fill(numFields)("42"),
      Vector.fill(numFields)("bad"),
      Vector.fill(numFields)(""),
      cycleTo(Vector("true", "bad", "0", "42"), numFields),
      cycleTo(Vector("bad", "", "true", "42"), numFields + 1),
      cycleTo(Vector(CsvRecordDecoder.MissingField, "bad", "0"), numFields),
    ).map(row => (decodeAtPrefix ++ row ++ decodeAtSuffix, decodeAtPrefix.length))

    val short =
      if (numFields == 0) Vector.empty
      else Vector(
        (decodeAtPrefix, decodeAtPrefix.length),
        (decodeAtPrefix ++ Vector.fill(numFields - 1)("true"), decodeAtPrefix.length),
      )

    exactAndLong ++ short
  }

  given eqDecoder[T](using Eq[T]): Eq[CsvRecordDecoder[T]] = Eq.instance { (x, y) =>
    x.numFields == y.numFields && {
      val n = x.numFields
      sampleRows(n).forall(row => x.decode(row) === y.decode(row)) &&
      sampleDecodeAtInputs(n).forall { case (fields, offset) =>
        x.decodeAt(fields, offset, n) === y.decodeAt(fields, offset, n)
      }
    }
  }
}
