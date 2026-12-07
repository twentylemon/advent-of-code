package org.lemon.advent.year2022

import org.lemon.advent.lib.Rational
import org.lemon.advent.lib.expressions.*

import scala.math.Numeric.Implicits.*

private object Day21:

  def parseExpression(line: String): (String, Expression[Rational[BigInt]]) = line match
    case s"$v: $lhs $op $rhs" => (
        v,
        op match
          case "+" => Add(Reference(lhs), Reference(rhs))
          case "-" => Subtract(Reference(lhs), Reference(rhs))
          case "*" => Multiply(Reference(lhs), Reference(rhs))
          case "/" => Divide(Reference(lhs), Reference(rhs))
      )
    case s"$v: $lit" => (v, Literal(Rational(BigInt(lit))))

  def part1(input: String) =
    val monkeys = input.linesIterator.map(parseExpression).toMap
    ExpressionContext(monkeys)("root").toLong

  def part2(input: String) =
    val monkeys = input.linesIterator.map(parseExpression).toMap
    val context = ExpressionContext(monkeys - "humn")
    val root = monkeys("root").asInstanceOf[BinaryOperation[Rational[BigInt]]]
    val sides = Seq(root.lhs, root.rhs).map(side => "root" -> side.simplify(context))
    Linear.solve(sides, tolerance = Rational(BigInt(0))).flatMap(_.get("humn")).get.toLong
