package org.lemon.advent.year2022

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

private object Day08:

  extension (seq: Seq[Int])
    def maxOrNegative: Int = seq.maxOption.getOrElse(-1)

  def isVisible(heights: Seq[Seq[Int]], transposed: Seq[Seq[Int]], coord: Coord) =
    val height = heights(coord)
    heights(coord.y).take(coord.x).maxOrNegative < height ||
    heights(coord.y).drop(coord.x + 1).maxOrNegative < height ||
    transposed(coord.x).take(coord.y).maxOrNegative < height ||
    transposed(coord.x).drop(coord.y + 1).maxOrNegative < height

  def parse(input: String) = input.linesIterator.map(_.map(_.asDigit)).toSeq

  def part1(input: String): Int =
    val heights = parse(input)
    val transposed = heights.transpose
    Area(heights).count(isVisible(heights, transposed, _))

  def countFrom(trees: List[Int], height: Int): Int = trees match
    case Nil => 0
    case head :: _ if head >= height => 1
    case _ :: next => 1 + countFrom(next, height)

  def scenicScore(heights: Seq[Seq[Int]], transposed: Seq[Seq[Int]], coord: Coord) =
    val height = heights(coord)
    val left = heights(coord.y).take(coord.x).reverse.toList
    val right = heights(coord.y).drop(coord.x + 1).toList
    val up = transposed(coord.x).take(coord.y).reverse.toList
    val down = transposed(coord.x).drop(coord.y + 1).toList
    countFrom(left, height) * countFrom(right, height) * countFrom(up, height) * countFrom(down, height)

  def part2(input: String): Int =
    val heights = parse(input)
    val transposed = heights.transpose
    Area(heights).contract(1).map(scenicScore(heights, transposed, _)).max
