package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

import scala.annotation.targetName

/** A 2d rectangular area with integer bounds. Integrates with [[Coord]] and [[Interval]].
  */
type Area = Rect[Int]

object Area:
  def apply(grid: Map[Coord, ?]): Area = IntRect(grid)
  def apply(coords: Iterable[Coord]): Area = IntRect(coords)
  def apply(grid: Seq[Seq[?]]): Area = IntRect(yRange = grid.indices.toInterval, xRange = grid.head.indices.toInterval)
  @targetName("fromLines")
  def apply(lines: Seq[String]): Area =
    IntRect(yRange = lines.indices.toInterval, xRange = lines.head.indices.toInterval)
  def apply(xRange: Range, yRange: Range): Area = IntRect(xRange.toInterval, yRange.toInterval)
  def apply(xRange: Interval[Int], yRange: Interval[Int]): Area = IntRect(xRange, yRange)
  def apply(left: Int, right: Int, top: Int, bottom: Int): Area = IntRect(left, right, top, bottom)
  def apply(width: Int, height: Int): Area = IntRect(width, height)
  def unapply(area: Area): Area = area
