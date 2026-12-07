package org.lemon.advent.lib

import org.lemon.advent.*
import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*

import scala.math.Fractional.Implicits.*
import scala.math.Ordering.Implicits.*

class RationalTest extends UnitTest:
  val fractional = summon[Fractional[Rational[BigInt]]]
  val nonZero = arbitrary[BigInt].map(n => if n >= 0 then n + 1 else n)
  val zero = Rational(BigInt(0))
  val one = Rational(BigInt(1))

  val rational =
    for
      numerator <- arbitrary[BigInt]
      denominator <- nonZero
    yield Rational(numerator, denominator)

  val nonZeroRational =
    for
      numerator <- nonZero
      denominator <- nonZero
    yield Rational(numerator, denominator)

  test("a rational's denominator is positive") {
    check(forAll(rational)(r => r.denominator > 0))
  }

  test("a rational is in lowest terms") {
    check(forAll(rational)(r => r.numerator.gcd(r.denominator) == 1))
  }

  test("equal fractions are equal rationals") {
    check(forAll(arbitrary[BigInt], nonZero, nonZero) { (numerator, denominator, scale) =>
      Rational(numerator * scale, denominator * scale) == Rational(numerator, denominator)
    })
  }

  test("a zero denominator is rejected") {
    check((numerator: BigInt) => Prop.throws(classOf[IllegalArgumentException])(Rational(numerator, BigInt(0))))
  }

  test("a rational is its numerator divided by its denominator") {
    check(forAll(arbitrary[BigInt], nonZero) { (numerator, denominator) =>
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
    check((a: BigInt, b: BigInt) => (Rational(a) <= Rational(b)) == (a <= b))
  }

  test("adding to both sides keeps the order") {
    check(forAll(rational, rational, rational)((x, y, z) => (x <= y) == (x + z <= y + z)))
  }

  test("multiplying both sides by a positive keeps the order") {
    check(forAll(rational, rational, nonZeroRational) { (x, y, scale) =>
      val positive = scale * scale
      (x <= y) == (x * positive <= y * positive)
    })
  }

  test("toLong truncates like integer division") {
    check(forAll(arbitrary[BigInt], nonZero) { (numerator, denominator) =>
      Rational(numerator, denominator).toLong == (numerator / denominator).toLong
    })
  }

  test("parseString reads back a fraction") {
    check(forAll(rational)(r => fractional.parseString(s"${r.numerator}/${r.denominator}").contains(r)))
  }

  test("parseString reads a whole number") {
    check((whole: BigInt) => fractional.parseString(whole.toString).contains(Rational(whole)))
  }

  test("parseString rejects a zero denominator") {
    check((numerator: BigInt) => fractional.parseString(s"$numerator/0").isEmpty)
  }
