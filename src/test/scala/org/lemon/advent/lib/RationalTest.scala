package org.lemon.advent.lib

import org.lemon.advent.*
import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*

import scala.math.Fractional.Implicits.*

class RationalTest extends UnitTest:
  val fractional = summon[Fractional[Rational[BigInt]]]
  val nonZero = arbitrary[BigInt].map(n => if n >= 0 then n + 1 else n)

  val rational =
    for
      numerator <- arbitrary[BigInt]
      denominator <- nonZero
    yield Rational(numerator, denominator)

  test("a rational is in lowest terms, with a positive denominator, and keeps its value") {
    check(forAll(arbitrary[BigInt], nonZero) { (numerator, denominator) =>
      val r = Rational(numerator, denominator)
      r.denominator > 0 && r.numerator.gcd(r.denominator) == 1 && r.numerator * denominator == numerator * r.denominator
    })
  }

  test("scaling the numerator and denominator gives the same rational") {
    check(forAll(arbitrary[BigInt], nonZero, nonZero) { (numerator, denominator, scale) =>
      Rational(numerator * scale, denominator * scale) == Rational(numerator, denominator)
    })
  }

  test("a zero denominator is rejected") {
    check((numerator: BigInt) => Prop(Prop.throws(classOf[IllegalArgumentException])(Rational(numerator, BigInt(0)))))
  }

  test("whole numbers add, subtract, and multiply like the integers") {
    check((a: BigInt, b: BigInt) =>
      Rational(a) + Rational(b) == Rational(a + b) &&
        Rational(a) - Rational(b) == Rational(a - b) &&
        Rational(a) * Rational(b) == Rational(a * b)
    )
  }

  test("multiplying by the denominator gives back the numerator") {
    check(forAll(arbitrary[BigInt], nonZero) { (numerator, denominator) =>
      Rational(numerator, denominator) * Rational(denominator) == Rational(numerator)
    })
  }

  test("addition and multiplication are commutative, associative, and distributive") {
    check(forAll(rational, rational, rational) { (x, y, z) =>
      x + y == y + x && x * y == y * x &&
      (x + y) + z == x + (y + z) && (x * y) * z == x * (y * z) &&
      x * (y + z) == x * y + x * z
    })
  }

  test("subtraction and division undo addition and multiplication") {
    check(forAll(rational, rational, nonZero) { (x, y, n) =>
      val nonZeroRational = y + Rational(n) - y
      (x + y) - y == x && x - x == Rational(BigInt(0)) && (x * nonZeroRational) / nonZeroRational == x
    })
  }

  test("compare has the sign of the difference") {
    check(forAll(rational, rational) { (x, y) =>
      fractional.compare(x, y).sign == (x - y).numerator.sign.toInt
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
