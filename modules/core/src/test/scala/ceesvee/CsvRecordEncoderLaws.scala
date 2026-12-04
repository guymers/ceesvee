package ceesvee

import cats.Eq
import cats.laws.discipline.ContravariantSemigroupalTests
import munit.DisciplineSuite
import org.scalacheck.Arbitrary
import org.scalacheck.Cogen
import org.scalacheck.Gen

class CsvRecordEncoderLaws extends DisciplineSuite {
  import CsvRecordEncoderLaws.*

  checkAll(
    "ContravariantSemigroupalTests[CsvRecordEncoder]",
    ContravariantSemigroupalTests[CsvRecordEncoder].contravariantSemigroupal[A, B, C],
  )
}

object CsvRecordEncoderLaws {

  case class A(v: Boolean) derives CsvRecordEncoder
  object A {
    val instance = A(v = true)
  }

  case class B(v: Int) derives CsvRecordEncoder
  object B {
    val instance = B(42)
  }

  case class C(v: String) derives CsvRecordEncoder
  object C {
    val instance = C("a string")
  }

  given arbitraryA: Arbitrary[A] = Arbitrary { Arbitrary.arbBool.arbitrary.map(A(_)) }
  given arbitraryFA: Arbitrary[CsvRecordEncoder[A]] = Arbitrary { Gen.const(CsvRecordEncoder[A]) }

  given arbitraryB: Arbitrary[B] = Arbitrary { Arbitrary.arbInt.arbitrary.map(B(_)) }
  given arbitraryFB: Arbitrary[CsvRecordEncoder[B]] = Arbitrary { Gen.const(CsvRecordEncoder[B]) }

  given arbitraryC: Arbitrary[C] = Arbitrary { Arbitrary.arbString.arbitrary.map(C(_)) }
  given arbitraryFC: Arbitrary[CsvRecordEncoder[C]] = Arbitrary { Gen.const(CsvRecordEncoder[C]) }

  given cogenA: Cogen[A] = Cogen.cogenBoolean.contramap(_.v)
  given cogenB: Cogen[B] = Cogen.cogenInt.contramap(_.v)
  given cogenC: Cogen[C] = Cogen.cogenString.contramap(_.v)

  private def eqOn[T](samples: IndexedSeq[T]): Eq[CsvRecordEncoder[T]] = Eq.instance { case (x, y) =>
    x.numFields == y.numFields && samples.forall(v => x.encode(v) == y.encode(v))
  }

  given eqA: Eq[CsvRecordEncoder[A]] = eqOn(IndexedSeq(A(v = true), A(v = false)))
  given eqB: Eq[CsvRecordEncoder[B]] = eqOn(IndexedSeq(B(42), B(0), B(-7)))
  given eqC: Eq[CsvRecordEncoder[C]] = eqOn(IndexedSeq(C("a string"), C(""), C("a, \"b\"\nc")))
  given eqABC: Eq[CsvRecordEncoder[(A, B, C)]] = eqOn(IndexedSeq(
    (A(v = true), B(42), C("a string")),
    (A(v = false), B(-1), C("")),
  ))
}
