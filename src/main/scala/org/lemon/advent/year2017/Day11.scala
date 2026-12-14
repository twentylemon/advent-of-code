package org.lemon.advent.year2017

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

private object Day11:

  val moves = Map(
    "n" -> Coord(0, 1),
    "ne" -> Coord(1, 0),
    "se" -> Coord(1, -1),
    "s" -> Coord(0, -1),
    "sw" -> Coord(-1, 0),
    "nw" -> Coord(-1, 1),
  )

  def parse(input: String) = input.csv.map(moves)

  def fewestSteps(end: Coord): Long =
    val points = Seq(-end.y, end.x, 0)
    points.max - points.min

  def part1(input: String) =
    fewestSteps(parse(input).reduce(_ + _))

  def part2(input: String) =
    parse(input).scanLeft(Coord.origin)(_ + _).map(fewestSteps).max
