package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

import scala.annotation.targetName

/** A 2d rectangular area with integer bounds. Integrates with [[Coord]] and [[Interval]].
  */
type Area = Rect[Int]

object Area:
  def apply(grid: Map[Coord, ?]): Area = Rect(grid)
  def apply(coords: Iterable[Coord]): Area = Rect(coords)
  def apply(grid: Seq[Seq[?]]): Area = Rect(grid)
  @targetName("fromLines")
  def apply(lines: Seq[String]): Area = Rect(lines)
  def apply(xRange: Range, yRange: Range): Area = Rect(xRange.toInterval, yRange.toInterval)
  def apply(xRange: Interval[Int], yRange: Interval[Int]): Area = Rect(xRange, yRange)
  def apply(left: Int, right: Int, top: Int, bottom: Int): Area = Rect(left, right, top, bottom)
  def apply(width: Int, height: Int): Area = Rect(width, height)
  def unapply(area: Area): Area = area
