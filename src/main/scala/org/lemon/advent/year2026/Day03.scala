package org.lemon.advent.year2026

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

private object Day03:

  def parse = Coord.gridToMap

  def squares(trees: Set[Coord], rotated: Boolean) =
    trees.toSeq
      .sortBy(_.y)
      .pairs
      .count((root, bottomLeft) =>
        val dist = bottomLeft.y - root.y
        val skew = root.x - bottomLeft.x
        val side = Coord(dist, skew)
        dist > 0 && skew >= 0 && (rotated || skew == 0) && trees(root + side) && trees(bottomLeft + side)
      )

  def part1(input: String) =
    squares(parse(input).filter(_._2 == '#').keySet, rotated = false)

  def part2(input: String) =
    squares(parse(input).filter(_._2 == '#').keySet, rotated = true)
