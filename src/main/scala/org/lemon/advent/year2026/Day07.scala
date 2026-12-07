package org.lemon.advent.year2026

import org.lemon.advent.lib.*
import org.lemon.advent.lib.expressions.*
import org.lemon.advent.lib.geometry.*
import org.lemon.advent.lib.ortools.*

import scala.util.Using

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
    val names = definitions.flatMap {
      case (name, Relative(Reference(from), _)) => Seq(name, from)
      case (name, Between(Reference(lhs), Reference(rhs))) => Seq(name, lhs, rhs)
      case (name, _) => Seq(name)
    }.distinct
    Using.resource(MipModel()) { model =>
      def constrain(axis: Coord => Int, label: String) =
        val at = names.map(name => name -> model.numVar(s"$name.$label")).toMap
        definitions.foreach {
          case (name, Literal(coord)) => model.subjectTo(LinearExpr(at(name)) === axis(coord))
          case (name, Relative(Reference(from), offset)) =>
            model.subjectTo(LinearExpr(at(name)) === LinearExpr(at(from)) + axis(offset))
          case (name, Between(Reference(lhs), Reference(rhs))) =>
            model.subjectTo(2 * at(name) === LinearExpr(at(lhs)) + LinearExpr(at(rhs)))
          case _ => ()
        }
        at("X")
      val x = constrain(_.x, "x")
      val y = constrain(_.y, "y")
      model.solve()
      s"${x.solutionValue.round},${y.solutionValue.round}"
    }
