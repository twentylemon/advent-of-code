package org.lemon.advent.year2017

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

private object Day03:

  def parse(input: String) = input.trim.toInt

  def spiral: Iterator[Coord] =
    val directions = Iterator.iterate(Direction.Right)(_.turnLeft)
    val lengths = Iterator.from(1).flatMap(n => Iterator(n, n))
    directions.zip(lengths)
      .flatMap((direction, length) => Iterator.fill(length)(direction))
      .scanLeft(Coord.origin)(_ + _)

  def part1(input: String) =
    spiral.nth(parse(input) - 1).manhattan(Coord.origin)

  def part2(input: String) =
    val target = parse(input)
    spiral.drop(1)
      .scanLeft((Map(Coord.origin -> 1), 1)) { case ((values, _), coord) =>
        val value = coord.surrounding.flatMap(values.get).sum
        (values + (coord -> value), value)
      }
      .map((_, value) => value)
      .find(_ > target)
      .get
