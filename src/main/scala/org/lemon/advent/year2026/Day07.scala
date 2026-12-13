package org.lemon.advent.year2026

import org.lemon.advent.lib.*
import org.lemon.advent.lib.expressions.*
import org.lemon.advent.lib.geometry.*

import scala.math.Numeric.Implicits.*

private object Day07:

  enum Definition:
    case At(coord: Coord)
    case Offset(from: String, by: Coord)
    case Between(lhs: String, rhs: String)

  import Definition.*

  def parse(input: String) = input.linesIterator.toSeq
    .map {
      case s"$name is at $x,$y" => name -> At(Coord(x.toInt, y.toInt))
      case s"$name is $dx,$dy from $from" => name -> Offset(from, Coord(dx.toInt, dy.toInt))
      case s"$name is between $lhs and $rhs" => name -> Between(lhs, rhs)
    }

  def locate(definitions: Seq[(String, Definition)], target: String) =
    def solve(axis: Coord => Int) =
      val equations = definitions.map[(String, Expression[Frac[Int]])] {
        case (name, At(coord)) => name -> Literal(axis(coord).toFrac)
        case (name, Offset(from, by)) => name -> Add(Reference(from), Literal(axis(by).toFrac))
        case (name, Between(lhs, rhs)) => name -> Multiply(Add(Reference(lhs), Reference(rhs)), Literal(1 over 2))
      }
      Linear.solve(equations).flatMap(_.get(target)).get.toInt
    Coord(solve(_.x), solve(_.y))

  def part1(input: String) =
    val shovel = locate(parse(input), "SHOVEL")
    s"${shovel.x},${shovel.y}"

  def part2(input: String) =
    val x = locate(parse(input), "X")
    s"${x.x},${x.y}"
