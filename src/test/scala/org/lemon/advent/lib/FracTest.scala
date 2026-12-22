package org.lemon.advent.lib

import org.lemon.advent.*

import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*
import org.scalacheck.commands.Commands

import java.math.MathContext
import scala.math.Fractional.Implicits.*
import scala.math.Ordering.Implicits.*
import scala.util.{Failure, Success, Try}

object FracTest:
  def genericSum[N: Integral](x: Frac[N], y: Frac[N]): Frac[N] = x + y

abstract class FracTest[N](using num: Num[N], fractional: Fractional[Frac[N]]) extends UnitTest:
  import FracTest.*
  import num.given

  // small enough that the products inside every law here, up to a fourth power, fit in an Int
  val small = Gen.chooseNum(-128, 128)
  val nonZero = small.map(n => if n >= 0 then n + 1 else n)

  val frac =
    for
      numerator <- small
      denominator <- nonZero
    yield Frac(fromInt[N](numerator), fromInt[N](denominator))

  val positive =
    for
      numerator <- nonZero
      denominator <- nonZero
    yield Frac(fromInt[N](numerator.abs), fromInt[N](denominator.abs))

  def big(x: Frac[N]) = Frac(num.toBigInt(x.numerator), num.toBigInt(x.denominator))

  test("apply builds the copy for the type") {
    check((n: N) => Seq(Frac(n), n.toFrac, n over `1`[N]).forall(_.getClass.getSimpleName == s"${num.copy}Frac"))
  }

  test("generic code builds the copy for the type") {
    check(forAll(frac, frac)((x, y) => genericSum[N](x, y).getClass.getSimpleName == s"${num.copy}Frac"))
  }

  test("+ matches BigInt fractions") {
    check(forAll(frac, frac)((x, y) => x + y == big(x) + big(y)))
  }

  test("- matches BigInt fractions") {
    check(forAll(frac, frac)((x, y) => x - y == big(x) - big(y)))
  }

  test("* matches BigInt fractions") {
    check(forAll(frac, frac)((x, y) => x * y == big(x) * big(y)))
  }

  test("/ matches BigInt fractions") {
    check(forAll(frac, frac)((x, y) => (y != fractional.zero) ==> (x / y == big(x) / big(y))))
  }

  test("unary - matches BigInt fractions") {
    check(forAll(frac)(x => -x == -big(x)))
  }

  test("toInt matches BigInt fractions") {
    check(forAll(frac)(x => x.toInt == big(x).toInt))
  }

  test("toLong matches BigInt fractions") {
    check(forAll(frac)(x => x.toLong == big(x).toLong))
  }

  test("toFloat matches BigInt fractions") {
    check(forAll(frac)(x => x.toFloat == big(x).toFloat))
  }

  test("toDouble matches BigInt fractions") {
    check(forAll(frac)(x => x.toDouble == big(x).toDouble))
  }

  test("a zero denominator throws IllegalArgumentException") {
    check((numerator: N) => Prop.throws(classOf[IllegalArgumentException])(Frac(numerator, `0`[N])))
  }

  test("whole numbers are ordered like the integers") {
    check((a: N, b: N) => (Frac(a) <= Frac(b)) == (a <= b))
  }

  test("compare is antisymmetric") {
    check(forAll(frac, frac)((x, y) => fractional.compare(x, y).sign == -fractional.compare(y, x).sign))
  }

  test("the order is transitive") {
    check(forAll(frac, frac, frac)((x, y, z) => !(x <= y && y <= z) || x <= z))
  }

  test("the absolute value of a sum is at most the sum of the absolute values") {
    check(forAll(frac, frac)((x, y) => (x + y).abs <= x.abs + y.abs))
  }

  test("adding to both sides keeps the order") {
    check(forAll(frac, frac, frac)((x, y, z) => (x <= y) == (x + z <= y + z)))
  }

  test("multiplying both sides by a positive keeps the order") {
    check(forAll(frac, frac, positive)((x, y, k) => (x <= y) == (x * k <= y * k)))
  }

  test("parseString reads back a fraction") {
    check(forAll(frac)(r => fractional.parseString(s"${r.numerator}/${r.denominator}").contains(r)))
  }

  test("parseString reads a whole number") {
    check((whole: N) => fractional.parseString(whole.toString).contains(Frac(whole)))
  }

  test("parseString rejects a zero denominator") {
    check((numerator: N) => fractional.parseString(s"$numerator/0").isEmpty)
  }

  test("fractions equal across numeric types hash equally") {
    check(forAll(small, nonZero)((n, d) =>
      val frac = Frac(fromInt[N](n), fromInt[N](d))
      val others = Seq(Frac(n, d), Frac(n.toLong, d.toLong), Frac(BigInt(n), BigInt(d)))
      others.forall(other => frac == other && frac.## == other.##)
    ))
  }

class IntFracTest extends FracTest[Int]
class LongFracTest extends FracTest[Long]
class BigIntFracTest extends FracTest[BigInt]

class FracCommandsTest extends UnitTest:
  object FracCommands extends Commands:
    type State = BigDecimal
    final class Sut(var frac: Frac[BigInt])

    val precision = MathContext(128)
    val tolerance = BigDecimal("1e-64")
    val int = arbitrary[Int].map(BigInt(_))
    val nonZeroInt = int.map(n => if n >= 0 then n + 1 else n)
    def decimal(numerator: BigInt, denominator: BigInt) = BigDecimal(numerator, precision) / BigDecimal(denominator)
    def slack(model: BigDecimal) = tolerance * (model.abs max 1)
    def matches(frac: Frac[BigInt], model: BigDecimal) =
      frac.denominator > 0 && frac.numerator.gcd(frac.denominator) == 1 &&
        (decimal(frac.numerator, frac.denominator) - model).abs <= slack(model)
    def truncations(model: BigDecimal) = Set(model - slack(model), model + slack(model)).map(_.toBigInt)

    override def canCreateNewSut(newState: State, initSuts: Iterable[State], runningSuts: Iterable[Sut]) = true
    override def newSut(state: State) = Sut(BigInt(0).toFrac)
    override def destroySut(sut: Sut) = ()
    override def initialPreCondition(state: State) = state == 0
    override def genInitialState = Gen.const(BigDecimal(0, precision))
    override def genCommand(state: State) =
      val operand = Gen.zip(int, nonZeroInt)
      val operations = Seq[Gen[Command]](
        operand.map(Plus(_, _)),
        operand.map(Minus(_, _)),
        operand.map(Times(_, _)),
        operand.map(Div(_, _)),
        Gen.const(Negate),
      )
      val conversions = Seq(ToInt, ToLong).filter(_.preCondition(state)).map(Gen.const)
      Gen.oneOf(operations ++ conversions).flatMap(identity)

    trait Operation extends Command:
      type Result = Frac[BigInt]
      def apply(frac: Frac[BigInt]): Frac[BigInt]
      override def run(sut: Sut) =
        sut.frac = apply(sut.frac)
        sut.frac
      override def preCondition(state: State) = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        result.map(matches(_, nextState(state))) == Success(true)

    case class Plus(numerator: BigInt, denominator: BigInt) extends Operation:
      override def apply(frac: Frac[BigInt]) = frac + (numerator over denominator)
      override def nextState(state: State) = state + decimal(numerator, denominator)

    case class Minus(numerator: BigInt, denominator: BigInt) extends Operation:
      override def apply(frac: Frac[BigInt]) = frac - (numerator over denominator)
      override def nextState(state: State) = state - decimal(numerator, denominator)

    case class Times(numerator: BigInt, denominator: BigInt) extends Operation:
      override def apply(frac: Frac[BigInt]) = frac * (numerator over denominator)
      override def nextState(state: State) = state * decimal(numerator, denominator)

    case class Div(numerator: BigInt, denominator: BigInt) extends Operation:
      override def apply(frac: Frac[BigInt]) = frac / (numerator over denominator)
      override def nextState(state: State) = if numerator == 0 then state else state / decimal(numerator, denominator)
      override def postCondition(state: State, result: Try[Result]): Prop =
        if numerator == 0 then
          result match
            case Failure(_: IllegalArgumentException) => true
            case _ => false
        else super.postCondition(state, result)

    case object Negate extends Operation:
      override def apply(frac: Frac[BigInt]) = -frac
      override def nextState(state: State) = -state

    trait Query extends Command:
      override def nextState(state: State) = state
      override def preCondition(state: State) = true

    case object ToInt extends Query:
      type Result = Int
      override def run(sut: Sut) = sut.frac.toInt
      override def preCondition(state: State) = state.abs <= Int.MaxValue
      override def postCondition(state: State, result: Try[Result]): Prop =
        result.map(truncations(state).map(_.toInt).contains) == Success(true)

    case object ToLong extends Query:
      type Result = Long
      override def run(sut: Sut) = sut.frac.toLong
      override def preCondition(state: State) = state.abs <= Long.MaxValue
      override def postCondition(state: State, result: Try[Result]): Prop =
        result.map(truncations(state).map(_.toLong).contains) == Success(true)

  test("every operation stays in lowest terms and matches BigDecimal") {
    check(FracCommands.property())
  }
