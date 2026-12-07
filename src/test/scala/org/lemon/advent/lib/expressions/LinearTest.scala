package org.lemon.advent.lib.expressions

import org.lemon.advent.*
import org.lemon.advent.lib.*
import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*

class LinearTest extends UnitTest:
  val names = Seq("a", "b", "c")

  def linearExpression(depth: Int): Gen[Expression[Long]] =
    val leaf = Gen.oneOf[Expression[Long]](arbitrary[Long].map(Literal(_)), Gen.oneOf(names).map(Reference(_)))
    if depth == 0 then leaf
    else
      val sub = linearExpression(depth - 1)
      Gen.oneOf(
        leaf,
        sub.map(Negate(_)),
        Gen.zip(sub, sub).map(Add(_, _)),
        Gen.zip(sub, sub).map(Subtract(_, _)),
        Gen.zip(sub, arbitrary[Long]).map((expression, k) => Multiply(expression, Literal(k))),
        Gen.zip(arbitrary[Long], sub).map((k, expression) => Multiply(Literal(k), expression)),
      )

  val expression = Gen.choose(0, 4).flatMap(linearExpression)
  val zero = Rational(BigInt(0))

  def toRational(expression: Expression[Long]): Expression[Rational[BigInt]] = expression match
    case Literal(n) => Literal(Rational(BigInt(n)))
    case Reference(name) => Reference(name)
    case Negate(operand) => Negate(toRational(operand))
    case Add(lhs, rhs) => Add(toRational(lhs), toRational(rhs))
    case Subtract(lhs, rhs) => Subtract(toRational(lhs), toRational(rhs))
    case Multiply(lhs, rhs) => Multiply(toRational(lhs), toRational(rhs))

  test("linearize evaluates to what resolve does") {
    check(forAll(expression, Gen.listOfN(names.size, arbitrary[Long])) { (expression, values) =>
      val assignment = names.zip(values).toMap
      val linear = expression.linearize.get
      val evaluated = linear.terms.map((name, k) => k * assignment(name)).sum + linear.constant
      expression.resolve(ExpressionContext(assignment.view.mapValues(Literal(_)).toMap)).contains(evaluated)
    })
  }

  test("a linear form drops weights that cancel or are multiplied by zero") {
    check(forAll(expression.map(toRational)) { expression =>
      val linear = expression.linearize.get
      (linear - linear).terms.isEmpty && (linear * zero).terms.isEmpty
    })
  }

  test("a product linearizes only when one side references no names") {
    check(forAll(expression, expression) { (lhs, rhs) =>
      val constant = Seq(lhs, rhs).exists(_.linearize.get.terms.isEmpty)
      Multiply(lhs, rhs).linearize.isDefined == constant
    })
  }

  test("a division linearizes only when its divisor references no names") {
    val fractional = expression.map(toRational)
    check(forAll(fractional, fractional) { (lhs, rhs) =>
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

  test("solve finds the value of every name the constraints determine") {
    check(forAllNoShrink(system) { (values, weighted, pinned) =>
      Linear.solve(constraints(values, weighted, pinned)).exists(solved =>
        pinned.forall(i => solved.contains(s"x$i")) &&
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

  test("solve rejects a constraint that is not linear") {
    an[IllegalArgumentException] should be thrownBy
      Linear.solve(Seq("a" -> Multiply(Reference[Rational[BigInt]]("a"), Reference("b"))))
  }
