package org.lemon.advent.year2017

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*
import org.lemon.advent.lib.graph.*

private object Day14:

  def hashes(key: String) = (0 until 128).map(row => knotHash(s"$key-$row"))

  def part1(input: String) =
    hashes(input.trim).map(_.bitCount).sum

  def usedSquares(key: String): Set[Coord] =
    hashes(key).zipWithIndex
      .flatMap((hash, row) => (0 until 128).filter(col => hash.testBit(127 - col)).map(col => Coord(col, row)))
      .toSet

  def part2(input: String) =
    val used = usedSquares(input.trim)
    val regions = used.foldLeft(DisjointSet(used)) { (regions, square) =>
      square.adjacent.filter(used).foldLeft(regions)(_.union(square, _))
    }
    regions.components.size
