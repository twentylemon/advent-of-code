package org.lemon.advent.lib.expressions

import org.lemon.advent.*
import org.lemon.advent.lib.*
import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*

import scala.math.Fractional.Implicits.*

class LinearTest extends UnitTest:
  val names = Seq("a", "b", "c")

  // small enough that the deepest expression or law here stays within an Int
  val small = Gen.chooseNum(-8, 8)
  val zero = Rational(0)
  val constant = small.map(Rational(_))
  val nonZero = small.map(n => Rational(if n >= 0 then n + 1 else n))

  def linearExpression(depth: Int): Gen[Expression[Rational[Int]]] =
    val leaf = Gen.oneOf[Expression[Rational[Int]]](constant.map(Literal(_)), Gen.oneOf(names).map(Reference(_)))
    if depth == 0 then leaf
    else
      val sub = linearExpression(depth - 1)
      Gen.oneOf(
        leaf,
        sub.map(Negate(_)),
        Gen.zip(sub, sub).map(Add(_, _)),
        Gen.zip(sub, sub).map(Subtract(_, _)),
        Gen.zip(sub, constant).map((expression, k) => Multiply(expression, Literal(k))),
        Gen.zip(constant, sub).map((k, expression) => Multiply(Literal(k), expression)),
        Gen.zip(sub, nonZero).map((expression, k) => Divide(expression, Literal(k))),
      )

  val expression = Gen.choose(0, 4).flatMap(linearExpression)

  test("linearize evaluates to what resolve does") {
    check(forAll(expression, Gen.listOfN(names.size, constant)) { (expression, values) =>
      val assignment = names.zip(values).toMap
      val linear = expression.linearize.get
      val evaluated = linear.terms.map((name, k) => k * assignment(name)).sum + linear.constant
      expression.resolve(ExpressionContext(assignment.view.mapValues(Literal(_)).toMap)).contains(evaluated)
    })
  }

  val linear =
    for
      terms <- Gen.mapOf(Gen.zip(Gen.oneOf(names), nonZero))
      constant <- constant
    yield Linear(terms, constant)

  val none = Linear.constant(zero)
  val one = Rational(1)

  test("adding no names and no constant leaves a linear form unchanged") {
    check(forAll(linear)(x => x + none == x))
  }

  test("adding a negated linear form leaves no names and no constant") {
    check(forAll(linear)(x => x + -x == none))
  }

  test("adding linear forms is commutative") {
    check(forAll(linear, linear)((x, y) => x + y == y + x))
  }

  test("adding linear forms is associative") {
    check(forAll(linear, linear, linear)((x, y, z) => (x + y) + z == x + (y + z)))
  }

  test("subtracting undoes adding linear forms") {
    check(forAll(linear, linear)((x, y) => (x - y) + y == x))
  }

  test("scaling a linear form by one leaves it unchanged") {
    check(forAll(linear)(x => x * one == x))
  }

  test("scaling a linear form by zero leaves no names and no constant") {
    check(forAll(linear)(x => x * zero == none))
  }

  test("scaling distributes over adding linear forms") {
    check(forAll(linear, linear, constant)((x, y, k) => (x + y) * k == x * k + y * k))
  }

  test("scaling a linear form twice scales it by the product") {
    check(forAll(linear, constant, constant)((x, a, b) => (x * a) * b == x * (a * b)))
  }

  test("a product linearizes only when one side references no names") {
    check(forAll(expression, expression) { (lhs, rhs) =>
      val constant = Seq(lhs, rhs).exists(_.linearize.get.terms.isEmpty)
      Multiply(lhs, rhs).linearize.isDefined == constant
    })
  }

  test("a division linearizes only when its divisor references no names") {
    check(forAll(expression, expression) { (lhs, rhs) =>
      val divisor = rhs.linearize.get
      (divisor.terms.nonEmpty || divisor.constant != zero) ==>
        (Divide(lhs, rhs).linearize.isDefined == divisor.terms.isEmpty)
    })
  }

  val system =
    for
      size <- Gen.choose(1, 6)
      values <- Gen.listOfN(size, arbitrary[BigInt])
      weighted <- Gen.listOf(
        Gen.zip(
          Gen.choose(0, size - 1),
          Gen.choose(0, size).flatMap(Gen.listOfN(_, Gen.zip(Gen.choose(0, size - 1), arbitrary[BigInt]))),
        )
      )
      pinned <- Gen.nonEmptyListOf(Gen.choose(0, size - 1))
    yield (values, weighted, pinned)

  def constraints(values: Seq[BigInt], weighted: Seq[(Int, Seq[(Int, BigInt)])], pinned: Seq[Int]) =
    val sums = weighted.map((name, terms) =>
      val constant = values(name) - terms.map((ref, k) => k * values(ref)).sum
      s"x$name" -> terms.foldLeft[Expression[Rational[BigInt]]](Literal(Rational(constant))) {
        case (sum, (ref, k)) => Add(sum, Multiply(Literal(Rational(k)), Reference(s"x$ref")))
      }
    )
    sums ++ pinned.map(i => s"x$i" -> Literal(Rational(values(i))))

  test("solve determines every name pinned to a literal") {
    check(forAllNoShrink(system) { (values, weighted, pinned) =>
      Linear.solve(constraints(values, weighted, pinned)).exists(solved => pinned.forall(i => solved.contains(s"x$i")))
    })
  }

  test("every value solve finds is the value the constraints were built from") {
    check(forAllNoShrink(system) { (values, weighted, pinned) =>
      Linear.solve(constraints(values, weighted, pinned)).exists(solved =>
        solved.forall((name, value) => value == Rational(values(name.drop(1).toInt)))
      )
    })
  }

  test("solve finds no solution when the constraints contradict each other") {
    check(forAllNoShrink(system) { (values, weighted, pinned) =>
      val contradiction = s"x${pinned.head}" -> Literal(Rational(values(pinned.head) + 1))
      Linear.solve(constraints(values, weighted, pinned) :+ contradiction).isEmpty
    })
  }

  test("solve rejects a constraint that is not linear, naming it") {
    val product = Multiply(Reference[Rational[Int]]("a"), Reference("b"))
    val thrown = the[IllegalArgumentException] thrownBy Linear.solve(Seq("a" -> Reference("b"), "c" -> product))
    thrown.getMessage should include(s"c = $product")
  }
