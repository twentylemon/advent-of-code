package org.lemon.advent.lib

import org.lemon.advent.*
import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*

import scala.math.Fractional.Implicits.*
import scala.math.Ordering.Implicits.*

class RationalTest extends UnitTest:
  val fractional = summon[Fractional[Rational[Int]]]
  // small enough that the products inside every law here, up to a fourth power, fit in an Int
  val small = Gen.chooseNum(-128, 128)
  val nonZero = small.map(n => if n >= 0 then n + 1 else n)
  val zero = Rational(0)
  val one = Rational(1)

  val rational =
    for
      numerator <- small
      denominator <- nonZero
    yield Rational(numerator, denominator)

  val nonZeroRational =
    for
      numerator <- nonZero
      denominator <- nonZero
    yield Rational(numerator, denominator)

  val positive =
    for
      numerator <- nonZero
      denominator <- nonZero
    yield Rational(numerator.abs, denominator.abs)

  test("a rational's denominator is positive") {
    check(forAll(rational)(r => r.denominator > 0))
  }

  test("a rational is in lowest terms") {
    check(forAll(rational)(r => r.numerator.gcd(r.denominator) == 1))
  }

  test("equal fractions are equal rationals") {
    check(forAll(small, nonZero, nonZero) { (numerator, denominator, scale) =>
      Rational(numerator * scale, denominator * scale) == Rational(numerator, denominator)
    })
  }

  test("a zero denominator is rejected") {
    check((numerator: Int) => Prop.throws(classOf[IllegalArgumentException])(Rational(numerator, 0)))
  }

  test("a rational is its numerator divided by its denominator") {
    check(forAll(small, nonZero) { (numerator, denominator) =>
      Rational(numerator, denominator) == Rational(numerator) / Rational(denominator)
    })
  }

  test("zero is the additive identity") {
    check(forAll(rational)(x => x + zero == x))
  }

  test("adding a negation gives zero") {
    check(forAll(rational)(x => x + -x == zero))
  }

  test("addition is commutative") {
    check(forAll(rational, rational)((x, y) => x + y == y + x))
  }

  test("addition is associative") {
    check(forAll(rational, rational, rational)((x, y, z) => (x + y) + z == x + (y + z)))
  }

  test("one is the multiplicative identity") {
    check(forAll(rational)(x => x * one == x))
  }

  test("multiplying by a reciprocal gives one") {
    check(forAll(nonZeroRational)(x => x * (one / x) == one))
  }

  test("multiplication is commutative") {
    check(forAll(rational, rational)((x, y) => x * y == y * x))
  }

  test("multiplication is associative") {
    check(forAll(rational, rational, rational)((x, y, z) => (x * y) * z == x * (y * z)))
  }

  test("multiplication distributes over addition") {
    check(forAll(rational, rational, rational)((x, y, z) => x * (y + z) == x * y + x * z))
  }

  test("subtraction undoes addition") {
    check(forAll(rational, rational)((x, y) => (x - y) + y == x))
  }

  test("division undoes multiplication") {
    check(forAll(rational, nonZeroRational)((x, divisor) => (x / divisor) * divisor == x))
  }

  test("whole numbers are ordered like the integers") {
    check((a: Int, b: Int) => (Rational(a) <= Rational(b)) == (a <= b))
  }

  test("adding to both sides keeps the order") {
    check(forAll(rational, rational, rational)((x, y, z) => (x <= y) == (x + z <= y + z)))
  }

  test("multiplying both sides by a positive keeps the order") {
    check(forAll(rational, rational, positive)((x, y, k) => (x <= y) == (x * k <= y * k)))
  }

  test("toLong truncates like integer division") {
    check(forAll(small, nonZero) { (numerator, denominator) =>
      Rational(numerator, denominator).toLong == (numerator / denominator).toLong
    })
  }

  test("parseString reads back a fraction") {
    check(forAll(rational)(r => fractional.parseString(s"${r.numerator}/${r.denominator}").contains(r)))
  }

  test("parseString reads a whole number") {
    check((whole: Int) => fractional.parseString(whole.toString).contains(Rational(whole)))
  }

  test("parseString rejects a zero denominator") {
    check((numerator: Int) => fractional.parseString(s"$numerator/0").isEmpty)
  }
