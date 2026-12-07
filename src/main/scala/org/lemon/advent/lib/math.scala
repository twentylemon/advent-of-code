package org.lemon.advent.lib

import scala.annotation.tailrec
import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

def `0`[N: Numeric]: N = Numeric[N].zero
def `1`[N: Numeric]: N = Numeric[N].one
def `-1`[N: Numeric]: N = Numeric[N].negate(`1`)
def fromInt[N: Numeric](n: Int): N = Numeric[N].fromInt(n)
def fromString[N: Numeric](s: String): N = Numeric[N].parseString(s).get

extension [N: Integral](a: N)
  /** @return this modulo `n`, in `[0, |n|)` */
  def +%(n: N): N =
    val mod = a % n
    if mod < `0` then mod + n.abs else mod

  /** @return `this / n`, rounded up */
  def /^(n: N): N =
    val (quotient, remainder) = a /% n
    if remainder != `0` && (remainder > `0`) == (n > `0`) then quotient + `1` else quotient

  /** @return the greatest common divisor of this and `b` */
  def gcd(b: N): N =
    @tailrec
    def loop(a: N, b: N): N = if b == `0` then a.abs else loop(b, a % b)
    loop(a, b)

  /** @return the least common multiple of this and `b` */
  def lcm(b: N): N = if a == `0` || b == `0` then `0` else (a / a.gcd(b) * b).abs

extension [N: Integral](it: Iterable[N])
  /** @return the greatest common divisor of all elements in the iterable
    * @throws UnsupportedOperationException if the iterable is empty
    */
  def gcd: N = it.reduce(_ `gcd` _)

  /** @return the least common multiple of all elements in the iterable
    * @throws UnsupportedOperationException if the iterable is empty
    */
  def lcm: N = it.reduce(_ `lcm` _)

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

  given [N: Integral]: Ordering[Rational[N]] = summon[Fractional[Rational[N]]]

  given [N: Integral]: Fractional[Rational[N]] with
    def plus(x: Rational[N], y: Rational[N]) =
      val shared = x.denominator.gcd(y.denominator)
      val numerator = x.numerator * (y.denominator / shared) + y.numerator * (x.denominator / shared)
      val common = numerator.gcd(shared)
      Rational(numerator / common, x.denominator / shared * (y.denominator / common))
    def minus(x: Rational[N], y: Rational[N]) = plus(x, negate(y))
    def times(x: Rational[N], y: Rational[N]) =
      val (left, right) = (x.numerator.gcd(y.denominator), y.numerator.gcd(x.denominator))
      fromReduced(x.numerator / left * (y.numerator / right), x.denominator / right * (y.denominator / left))
    def div(x: Rational[N], y: Rational[N]) = times(x, Rational(y.denominator, y.numerator))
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
      val shared = x.denominator.gcd(y.denominator)
      Integral[N].compare(x.numerator * (y.denominator / shared), y.numerator * (x.denominator / shared))

/** A fraction in lowest terms, with a positive denominator. */
case class Rational[N: Integral] private (numerator: N, denominator: N)
