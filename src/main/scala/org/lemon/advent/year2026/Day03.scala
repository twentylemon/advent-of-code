package org.lemon.advent.year2026

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

private object Day03:

  def parse = Coord.gridToMap

  def squares(trees: Set[Coord], rotated: Boolean) =
    trees.pairs.count((a, b) =>
      val (topLeft, bottomLeft) = if a.y <= b.y then (a, b) else (b, a)
      val dist = bottomLeft.y - topLeft.y
      val skew = topLeft.x - bottomLeft.x
      val side = Coord(dist, skew)
      dist > 0 && skew >= 0 && (rotated || skew == 0) && trees(topLeft + side) && trees(bottomLeft + side)
    )

  def part1(input: String) =
    squares(parse(input).filter(_._2 == '#').keySet, rotated = false)

  def part2(input: String) =
    squares(parse(input).filter(_._2 == '#').keySet, rotated = true)
