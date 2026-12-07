package org.lemon.advent.year2022

import org.lemon.advent.lib.expressions.*

private object Day21:

  def parseExpression(line: String): (String, Expression[Double]) = line match
    case s"$v: $lhs $op $rhs" => (
        v,
        op match
          case "+" => Add(Reference(lhs), Reference(rhs))
          case "-" => Subtract(Reference(lhs), Reference(rhs))
          case "*" => Multiply(Reference(lhs), Reference(rhs))
          case "/" => Quotient(Reference(lhs), Reference(rhs))
      )
    case s"$v: $lit" => (v, Literal(lit.toDouble))

  def part1(input: String) =
    val monkeys = input.linesIterator.map(parseExpression).toMap
    ExpressionContext(monkeys)("root").round

  def part2(input: String) =
    val monkeys = input.linesIterator.map(parseExpression).toMap
    val context = ExpressionContext(monkeys - "humn")
    val root = monkeys("root").asInstanceOf[BinaryOperation[Double]]
    val sides = Seq(root.lhs, root.rhs).map(side => "root" -> side.simplify(context))
    Linear.solve(sides, tolerance = 1e-9).flatMap(_.get("humn")).get.round
