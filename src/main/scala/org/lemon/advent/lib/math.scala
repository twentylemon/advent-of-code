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

  /** @return this as a whole-number fraction */
  def toFrac: Frac[N] = Frac(a)

  /** @return `this / denominator` as a fraction in lowest terms
    * @throws IllegalArgumentException if `denominator` is zero
    */
  infix def over(denominator: N): Frac[N] = Frac(a, denominator)

extension (str: String)
  /** Parses the string into a fraction, either `numerator/denominator` or a whole number.
    *
    * @return the string as a fraction
    * @throws NoSuchElementException if the string is not a fraction
    */
  def toFrac[N: Integral]: Frac[N] = fromString(str.trim)

extension [N: Integral](it: IterableOnce[N])
  /** @return the greatest common divisor of all elements in the iterable
    * @throws UnsupportedOperationException if the iterable is empty
    */
  def gcd: N = it.iterator.reduce(_ `gcd` _)

  /** @return the least common multiple of all elements in the iterable
    * @throws UnsupportedOperationException if the iterable is empty
    */
  def lcm: N = it.iterator.reduce(_ `lcm` _)

private object GenericFrac:
  @tailrec
  private def gcd[N: Integral](a: N, b: N): N = if b == `0` then a.abs else gcd(b, a % b)

  /** Returns `numerator / denominator` in lowest terms.
    *
    * @throws IllegalArgumentException if `denominator` is zero
    */
  def apply[N: Integral](numerator: N, denominator: N): Frac[N] =
    require(denominator != `0`, s"$numerator / $denominator has a zero denominator")
    val divisor = gcd(numerator, denominator) * denominator.sign
    new GenericFrac(numerator / divisor, denominator / divisor)

  def apply[N: Integral](whole: N): Frac[N] = new GenericFrac(whole, `1`)

  given [N: Integral]: Ordering[Frac[N]] = summon[Fractional[Frac[N]]]

  given [N: Integral]: Fractional[Frac[N]] with
    def plus(x: Frac[N], y: Frac[N]) = x + y
    def minus(x: Frac[N], y: Frac[N]) = x - y
    def times(x: Frac[N], y: Frac[N]) = x * y
    def div(x: Frac[N], y: Frac[N]) = x / y
    def negate(x: Frac[N]) = -x
    def fromInt(x: Int) = Frac(Integral[N].fromInt(x))
    def parseString(str: String) = str match
      case s"$numerator/$denominator" =>
        for
          n <- Integral[N].parseString(numerator.trim)
          d <- Integral[N].parseString(denominator.trim) if d != `0`
        yield Frac(n, d)
      case whole => Integral[N].parseString(whole.trim).map(Frac(_))
    def toInt(x: Frac[N]) = (x.numerator / x.denominator).toInt
    def toLong(x: Frac[N]) = (x.numerator / x.denominator).toLong
    def toFloat(x: Frac[N]) = toDouble(x).toFloat
    def toDouble(x: Frac[N]) = x.numerator.toDouble / x.denominator.toDouble
    def compare(x: Frac[N], y: Frac[N]) =
      val shared = gcd(x.denominator, y.denominator)
      Integral[N].compare(x.numerator * (y.denominator / shared), y.numerator * (x.denominator / shared))

/** A fraction in lowest terms, with a positive denominator. */
private case class GenericFrac[@specialize(Int, Long) N: Integral] private (numerator: N, denominator: N)
    extends FracOps[N]:
  def +(rhs: Frac[N]): Frac[N] =
    val shared = GenericFrac.gcd(denominator, rhs.denominator)
    val sum = numerator * (rhs.denominator / shared) + rhs.numerator * (denominator / shared)
    val common = GenericFrac.gcd(sum, shared)
    new GenericFrac(sum / common, denominator / shared * (rhs.denominator / common))

  def -(rhs: Frac[N]): Frac[N] = this + -rhs

  def *(rhs: Frac[N]): Frac[N] =
    val (left, right) = (GenericFrac.gcd(numerator, rhs.denominator), GenericFrac.gcd(rhs.numerator, denominator))
    new GenericFrac(numerator / left * (rhs.numerator / right), denominator / right * (rhs.denominator / left))

  /** @return `this / rhs`
    * @throws IllegalArgumentException if `rhs` is zero
    */
  def /(rhs: Frac[N]): Frac[N] =
    require(rhs.numerator != `0`, s"$this / $rhs divides by zero")
    val sign = rhs.numerator.sign
    this * new GenericFrac(rhs.denominator * sign, rhs.numerator * sign)

  def unary_- : Frac[N] = copy(numerator = -numerator)

  override def equals(that: Any): Boolean = that match
    // specialize: [Int]
    // case that: IntFrac => numerator == that.numerator && denominator == that.denominator
    // specialize: [Long]
    // case that: LongFrac => numerator == that.numerator && denominator == that.denominator
    // specialize: end
    case that: FracOps[?] => numerator == that.numerator && denominator == that.denominator
    case _ => false

  override def hashCode: Int =
    // specialize: [Int]
    // numerator * 0x9e3779b9 + denominator
    // specialize: else
    numerator.## * 0x9e3779b9 + denominator.##
    // specialize: end
