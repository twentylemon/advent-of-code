package org.lemon.advent.lib

import scala.math.Integral.Implicits.*

object Rational:
  private def fromReduced[N: Integral](numerator: N, denominator: N) = new Rational(numerator, denominator)

  /** Returns `numerator / denominator` in lowest terms.
    *
    * @throws IllegalArgumentException if `denominator` is zero
    */
  def apply[N: Integral](numerator: N, denominator: N): Rational[N] =
    require(denominator != `0`, s"$numerator / $denominator has a zero denominator")
    val divisor = numerator.gcd(denominator) * denominator.sign
    fromReduced(numerator / divisor, denominator / divisor)

  def apply[N: Integral](whole: N): Rational[N] = fromReduced(whole, `1`)

  given [N: Integral]: Fractional[Rational[N]] with
    def plus(x: Rational[N], y: Rational[N]) =
      Rational(x.numerator * y.denominator + y.numerator * x.denominator, x.denominator * y.denominator)
    def minus(x: Rational[N], y: Rational[N]) = plus(x, negate(y))
    def times(x: Rational[N], y: Rational[N]) = Rational(x.numerator * y.numerator, x.denominator * y.denominator)
    def div(x: Rational[N], y: Rational[N]) = Rational(x.numerator * y.denominator, x.denominator * y.numerator)
    def negate(x: Rational[N]) = fromReduced(-x.numerator, x.denominator)
    def fromInt(x: Int) = Rational(Integral[N].fromInt(x))
    def parseString(str: String) = str match
      case s"$numerator/$denominator" =>
        for
          n <- Integral[N].parseString(numerator.trim)
          d <- Integral[N].parseString(denominator.trim) if d != `0`
        yield Rational(n, d)
      case whole => Integral[N].parseString(whole.trim).map(Rational(_))
    def toInt(x: Rational[N]) = (x.numerator / x.denominator).toInt
    def toLong(x: Rational[N]) = (x.numerator / x.denominator).toLong
    def toFloat(x: Rational[N]) = toDouble(x).toFloat
    def toDouble(x: Rational[N]) = x.numerator.toDouble / x.denominator.toDouble
    def compare(x: Rational[N], y: Rational[N]) =
      Integral[N].compare(x.numerator * y.denominator, y.numerator * x.denominator)

/** A fraction in lowest terms, with a positive denominator. Arithmetic overflows the way `N` does. */
case class Rational[N: Integral] private (numerator: N, denominator: N)
