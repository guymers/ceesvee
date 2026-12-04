package ceesvee

import cats.Eq
import cats.laws.discipline.ApplyTests
import munit.DisciplineSuite
import org.scalacheck.Arbitrary
import org.scalacheck.Cogen
import org.scalacheck.Gen

class CsvRecordDecoderLaws extends DisciplineSuite {
  import CsvRecordDecoderLaws.*

  checkAll(
    "Apply[CsvRecordDecoder]",
    ApplyTests[CsvRecordDecoder].apply[A, B, C],
  )
}

object CsvRecordDecoderLaws {

  case class A(v: Boolean) derives CsvRecordDecoder
  case class B(v: Int) derives CsvRecordDecoder
  case class C(v: String) derives CsvRecordDecoder

  given arbitraryA: Arbitrary[A] = Arbitrary { Arbitrary.arbBool.arbitrary.map(A(_)) }
  given arbitraryFA: Arbitrary[CsvRecordDecoder[A]] = Arbitrary { Gen.const(CsvRecordDecoder[A]) }

  given arbitraryB: Arbitrary[B] = Arbitrary { Arbitrary.arbInt.arbitrary.map(B(_)) }
  given arbitraryFB: Arbitrary[CsvRecordDecoder[B]] = Arbitrary { Gen.const(CsvRecordDecoder[B]) }

  given arbitraryC: Arbitrary[C] = Arbitrary { Arbitrary.arbString.arbitrary.map(C(_)) }
  given arbitraryFC: Arbitrary[CsvRecordDecoder[C]] = Arbitrary { Gen.const(CsvRecordDecoder[C]) }

  given arbitraryFAB: Arbitrary[CsvRecordDecoder[A => B]] = Arbitrary {
    Gen.oneOf(
      CsvRecordDecoder[Int].map(offset => (a: A) => B(if (a.v) offset + 1 else offset)),
      CsvRecordDecoder[Int].emap(n => if (n >= 0) Right(n) else Left("negative"))
        .map(offset => (a: A) => B(if (a.v) offset else -offset)),
    )
  }

  given arbitraryFBC: Arbitrary[CsvRecordDecoder[B => C]] = Arbitrary {
    Gen.oneOf(
      CsvRecordDecoder[String].map(prefix => (b: B) => C(s"$prefix:${b.v}")),
      CsvRecordDecoder[Int].map(n => (b: B) => C((b.v + n).toString)),
    )
  }

  given cogenA: Cogen[A] = Cogen.cogenBoolean.contramap(_.v)
  given cogenB: Cogen[B] = Cogen.cogenInt.contramap(_.v)
  given cogenC: Cogen[C] = Cogen.cogenString.contramap(_.v)

  private def eqOn[T](samples: IndexedSeq[IndexedSeq[String]]): Eq[CsvRecordDecoder[T]] = Eq.instance {
    case (x, y) =>
      x.numFields == y.numFields && samples.forall(v => x.decode(v) == y.decode(v))
  }

  given eqA: Eq[CsvRecordDecoder[A]] = eqOn(IndexedSeq(
    IndexedSeq("true"),
    IndexedSeq("false"),
    IndexedSeq("invalid"),
    IndexedSeq.empty,
  ))

  given eqB: Eq[CsvRecordDecoder[B]] = eqOn(IndexedSeq(
    IndexedSeq("42"),
    IndexedSeq("-1"),
    IndexedSeq("nope"),
    IndexedSeq.empty,
  ))

  given eqC: Eq[CsvRecordDecoder[C]] = eqOn(IndexedSeq(
    IndexedSeq("a string"),
    IndexedSeq("10", "20", "true"),
    IndexedSeq("-5", "not-int", "bad-bool"),
    IndexedSeq("bad", "1"),
    IndexedSeq.empty,
  ))

  given eqABC: Eq[CsvRecordDecoder[(A, B, C)]] = eqOn(IndexedSeq(
    IndexedSeq("true", "42", "a string"),
    IndexedSeq("false", "-1", ""),
    IndexedSeq("bad-bool", "not-int", "s"),
    IndexedSeq("true", "not-int"),
    IndexedSeq.empty,
  ))
}
