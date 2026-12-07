package org.lemon.advent.year2026

import org.lemon.advent.lib.*
import org.lemon.advent.lib.expressions.*
import org.lemon.advent.lib.geometry.*

private object Day07:

  case class Relative(operand: Expression[Coord], offset: Coord) extends UnaryOperation[Coord]:
    override def apply(operand: Coord) = operand + offset
    override def copy(operand: Expression[Coord]) = Relative(operand, offset)

  case class Between(lhs: Expression[Coord], rhs: Expression[Coord]) extends BinaryOperation[Coord]:
    override def apply(left: Coord, right: Coord) = Coord((left.x + right.x) / 2, (left.y + right.y) / 2)
    override def copy(lhs: Expression[Coord], rhs: Expression[Coord]) = Between(lhs, rhs)

  def parse(input: String) = input.linesIterator.toSeq
    .map[(String, Expression[Coord])] {
      case s"$name is at $x,$y" => name -> Literal(Coord(x.toInt, y.toInt))
      case s"$name is $dx,$dy from $from" => name -> Relative(Reference(from), Coord(dx.toInt, dy.toInt))
      case s"$name is between $lhs and $rhs" => name -> Between(Reference(lhs), Reference(rhs))
    }

  def context(definitions: Seq[(String, Expression[Coord])]) =
    ExpressionContext(definitions.groupMapReduce(_._1)(_._2)(OrElse(_, _)))

  def part1(input: String) =
    val shovel = context(parse(input))("SHOVEL")
    s"${shovel.x},${shovel.y}"

  def part2(input: String) =
    val definitions = parse(input)
    val aliases = definitions
      .groupMap {
        case (_, Between(lhs, rhs)) => Set(lhs, rhs)
        case (_, expression) => expression
      }(_._1)
      .values
      .flatMap(names => for name <- names; alias <- names if name != alias yield name -> Reference[Coord](alias))
    val at = context(definitions ++ aliases)("X")
    s"${at.x},${at.y}"
