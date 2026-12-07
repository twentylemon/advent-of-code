package org.lemon.advent.lib.expressions

import org.lemon.advent.*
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

  def toBigDecimal(expression: Expression[Long]): Expression[BigDecimal] = expression match
    case Literal(n) => Literal(BigDecimal(n))
    case Reference(name) => Reference(name)
    case Negate(operand) => Negate(toBigDecimal(operand))
    case Add(lhs, rhs) => Add(toBigDecimal(lhs), toBigDecimal(rhs))
    case Subtract(lhs, rhs) => Subtract(toBigDecimal(lhs), toBigDecimal(rhs))
    case Multiply(lhs, rhs) => Multiply(toBigDecimal(lhs), toBigDecimal(rhs))

  test("linearize evaluates to what resolve does") {
    check(forAll(expression, Gen.listOfN(names.size, arbitrary[Long])) { (expression, values) =>
      val assignment = names.zip(values).toMap
      val linear = expression.linearize.get
      val evaluated = linear.terms.map((name, k) => k * assignment(name)).sum + linear.constant
      expression.resolve(ExpressionContext(assignment.view.mapValues(Literal(_)).toMap)).contains(evaluated)
    })
  }

  test("a product linearizes only when one side references no names") {
    check(forAll(expression, expression) { (lhs, rhs) =>
      val constant = Seq(lhs, rhs).exists(_.linearize.get.terms.isEmpty)
      Multiply(lhs, rhs).linearize.isDefined == constant
    })
  }

  test("a quotient linearizes only when its divisor references no names") {
    val fractional = expression.map(toBigDecimal)
    check(forAll(fractional, fractional) { (lhs, rhs) =>
      val divisor = rhs.linearize.get
      (divisor.terms.nonEmpty || divisor.constant != 0) ==>
        (Quotient(lhs, rhs).linearize.isDefined == divisor.terms.isEmpty)
    })
  }

  // weights stay small so that BigDecimal's 34 digits keep elimination well within the tolerance
  val tolerance = BigDecimal("1e-15")

  val system =
    for
      size <- Gen.choose(1, 6)
      values <- Gen.listOfN(size, arbitrary[Int])
      weighted <- Gen.listOf(
        Gen.zip(
          Gen.choose(0, size - 1),
          Gen.choose(0, 3).flatMap(Gen.listOfN(_, Gen.zip(Gen.choose(0, size - 1), Gen.choose(-9, 9))))
        )
      )
      pinned <- Gen.nonEmptyListOf(Gen.choose(0, size - 1))
    yield (values, weighted, pinned)

  def definitions(values: Seq[Int], weighted: Seq[(Int, Seq[(Int, Int)])], pinned: Seq[Int]) =
    val value = values.map(BigDecimal(_))
    val sums = weighted.map((name, terms) =>
      val constant = value(name) - terms.map((ref, k) => k * value(ref)).sum
      s"x$name" -> terms.foldLeft[Expression[BigDecimal]](Literal(constant)) { case (sum, (ref, k)) =>
        Add(sum, Multiply(Literal(BigDecimal(k)), Reference(s"x$ref")))
      }
    )
    sums ++ pinned.map(i => s"x$i" -> Literal(value(i)))

  test("solve finds the value of every name the definitions determine") {
    check(forAllNoShrink(system) { (values, weighted, pinned) =>
      Linear.solve(definitions(values, weighted, pinned), tolerance).exists(solved =>
        pinned.forall(i => solved.contains(s"x$i")) &&
          solved.forall((name, value) => (value - values(name.drop(1).toInt)).abs <= tolerance)
      )
    })
  }

  test("solve finds no solution when the definitions contradict each other") {
    check(forAllNoShrink(system) { (values, weighted, pinned) =>
      val contradiction = s"x${pinned.head}" -> Literal(BigDecimal(values(pinned.head)) + 1)
      Linear.solve(definitions(values, weighted, pinned) :+ contradiction, tolerance).isEmpty
    })
  }

  test("solve rejects a definition that is not linear") {
    an[IllegalArgumentException] should be thrownBy
      Linear.solve(Seq("a" -> Multiply(Reference[BigDecimal]("a"), Reference("b"))), tolerance)
  }
