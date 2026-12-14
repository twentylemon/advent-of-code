package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

import scala.annotation.targetName

/** A 2d rectangular area with integer bounds. Integrates with [[Coord]] and [[Interval]].
  */
type Area = Rect

object Area:
  def apply(grid: Map[Coord, ?]): Area = Rect(grid)
  def apply(coords: Iterable[Coord]): Area = Rect(coords)
  def apply(grid: Seq[Seq[?]]): Area = Rect(grid)
  @targetName("fromLines")
  def apply(lines: Seq[String]): Area = Rect(lines)
  def apply(xRange: Range, yRange: Range): Area = Rect(Interval(xRange), Interval(yRange))
  def apply(xRange: Interval, yRange: Interval): Area = Rect(xRange, yRange)
  def apply(left: Long, right: Long, top: Long, bottom: Long): Area = Rect(left, right, top, bottom)
  def apply(width: Long, height: Long): Area = Rect(width, height)
