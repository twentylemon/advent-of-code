package org.lemon.advent.lib

import org.lemon.advent.*
import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*

import scala.math.Fractional.Implicits.*
import scala.math.Ordering.Implicits.*

class FracTest extends UnitTest:
  val fractional = summon[Fractional[Frac[Int]]]
  // small enough that the products inside every law here, up to a fourth power, fit in an Int
  val small = Gen.chooseNum(-128, 128)
  val nonZero = small.map(n => if n >= 0 then n + 1 else n)
  val zero = 0.toFrac
  val one = 1.toFrac

  val frac =
    for
      numerator <- small
      denominator <- nonZero
    yield Frac(numerator, denominator)

  val nonZeroFrac =
    for
      numerator <- nonZero
      denominator <- nonZero
    yield Frac(numerator, denominator)

  val positive =
    for
      numerator <- nonZero
      denominator <- nonZero
    yield Frac(numerator.abs, denominator.abs)

  test("a fraction's denominator is positive") {
    check(forAll(frac)(r => r.denominator > 0))
  }

  test("a fraction is in lowest terms") {
    check(forAll(frac)(r => r.numerator.gcd(r.denominator) == 1))
  }

  test("equal fractions are equal") {
    check(forAll(small, nonZero, nonZero) { (numerator, denominator, scale) =>
      Frac(numerator * scale, denominator * scale) == Frac(numerator, denominator)
    })
  }

  test("a zero denominator is rejected") {
    check((numerator: Int) => Prop.throws(classOf[IllegalArgumentException])(Frac(numerator, 0)))
  }

  test("a fraction is its numerator divided by its denominator") {
    check(forAll(small, nonZero) { (numerator, denominator) =>
      Frac(numerator, denominator) == Frac(numerator) / Frac(denominator)
    })
  }

  test("zero is the additive identity") {
    check(forAll(frac)(x => x + zero == x))
  }

  test("adding a negation gives zero") {
    check(forAll(frac)(x => x + -x == zero))
  }

  test("addition is commutative") {
    check(forAll(frac, frac)((x, y) => x + y == y + x))
  }

  test("addition is associative") {
    check(forAll(frac, frac, frac)((x, y, z) => (x + y) + z == x + (y + z)))
  }

  test("one is the multiplicative identity") {
    check(forAll(frac)(x => x * one == x))
  }

  test("multiplying by a reciprocal gives one") {
    check(forAll(nonZeroFrac)(x => x * (one / x) == one))
  }

  test("multiplication is commutative") {
    check(forAll(frac, frac)((x, y) => x * y == y * x))
  }

  test("multiplication is associative") {
    check(forAll(frac, frac, frac)((x, y, z) => (x * y) * z == x * (y * z)))
  }

  test("multiplication distributes over addition") {
    check(forAll(frac, frac, frac)((x, y, z) => x * (y + z) == x * y + x * z))
  }

  test("subtraction undoes addition") {
    check(forAll(frac, frac)((x, y) => (x - y) + y == x))
  }

  test("division undoes multiplication") {
    check(forAll(frac, nonZeroFrac)((x, divisor) => (x / divisor) * divisor == x))
  }

  test("whole numbers are ordered like the integers") {
    check((a: Int, b: Int) => (Frac(a) <= Frac(b)) == (a <= b))
  }

  test("adding to both sides keeps the order") {
    check(forAll(frac, frac, frac)((x, y, z) => (x <= y) == (x + z <= y + z)))
  }

  test("multiplying both sides by a positive keeps the order") {
    check(forAll(frac, frac, positive)((x, y, k) => (x <= y) == (x * k <= y * k)))
  }

  test("toLong truncates like integer division") {
    check(forAll(small, nonZero) { (numerator, denominator) =>
      Frac(numerator, denominator).toLong == (numerator / denominator).toLong
    })
  }

  test("parseString reads back a fraction") {
    check(forAll(frac)(r => fractional.parseString(s"${r.numerator}/${r.denominator}").contains(r)))
  }

  test("parseString reads a whole number") {
    check((whole: Int) => fractional.parseString(whole.toString).contains(Frac(whole)))
  }

  test("parseString rejects a zero denominator") {
    check((numerator: Int) => fractional.parseString(s"$numerator/0").isEmpty)
  }
