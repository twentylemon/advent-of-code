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

  test("a rational is in lowest terms, with a positive denominator") {
    check(forAll(rational) { r =>
      r.denominator > 0 && r.numerator.gcd(r.denominator) == 1
    })
  }

  test("equal fractions are equal rationals") {
    check(forAll(arbitrary[BigInt], nonZero, nonZero) { (numerator, denominator, scale) =>
      Rational(numerator * scale, denominator * scale) == Rational(numerator, denominator)
    })
  }

  test("a zero denominator is rejected") {
    check((numerator: BigInt) => Prop(Prop.throws(classOf[IllegalArgumentException])(Rational(numerator, BigInt(0)))))
  }

  test("a rational is its numerator divided by its denominator") {
    check(forAll(arbitrary[BigInt], nonZero) { (numerator, denominator) =>
      Rational(numerator, denominator) == Rational(numerator) / Rational(denominator)
    })
  }

  test("addition has an identity and inverses, and is commutative and associative") {
    check(forAll(rational, rational, rational) { (x, y, z) =>
      x + zero == x && x + -x == zero &&
      x + y == y + x && (x + y) + z == x + (y + z)
    })
  }

  test("multiplication has an identity and inverses, is commutative and associative, and distributes over addition") {
    check(forAll(rational, nonZeroRational, rational, rational) { (x, inverted, y, z) =>
      x * one == x && inverted * (one / inverted) == one &&
      x * y == y * x && (x * y) * z == x * (y * z) &&
      x * (y + z) == x * y + x * z
    })
  }

  test("subtraction and division undo addition and multiplication") {
    check(forAll(rational, rational, nonZeroRational) { (x, y, divisor) =>
      (x - y) + y == x && (x / divisor) * divisor == x
    })
  }

  test("whole numbers are ordered like the integers") {
    check((a: BigInt, b: BigInt) => (Rational(a) <= Rational(b)) == (a <= b))
  }

  test("order is kept by adding anything and by multiplying by a positive") {
    check(forAll(rational, rational, rational, nonZeroRational) { (x, y, z, scale) =>
      val positive = scale * scale
      (x <= y) == (x + z <= y + z) && (x <= y) == (x * positive <= y * positive)
    })
  }

  test("toLong truncates like integer division") {
    check(forAll(arbitrary[BigInt], nonZero) { (numerator, denominator) =>
      Rational(numerator, denominator).toLong == (numerator / denominator).toLong
    })
  }

  test("parseString reads a fraction or a whole number") {
    check(forAll(rational, arbitrary[BigInt]) { (r, whole) =>
      fractional.parseString(s"${r.numerator}/${r.denominator}").contains(r) &&
      fractional.parseString(whole.toString).contains(Rational(whole)) &&
      fractional.parseString(s"$whole/0").isEmpty
    })
  }
