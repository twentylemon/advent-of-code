package org.lemon.advent.lib.geometry

import scala.annotation.targetName

/** A 2d coordinate (or vector), the grid name for [[Point]]. Integrates with [[Area]].
  * Extensions are also provided for [[Seq]] and [[Map]] which represent grids.
  */
type Coord = Point
object Coord:
  val origin: Coord = Point.origin
  val unitUp: Coord = Point.unitUp
  val unitDown: Coord = Point.unitDown
  val unitLeft: Coord = Point.unitLeft
  val unitRight: Coord = Point.unitRight

  def apply(x: Long, y: Long): Coord = Point(x, y)

  /** Convert the typical advent input 2d grid into a map of coordinates to characters.
    * @param input the entire input file with newlines
    * @return a map of coordinates to characters
    */
  def gridToMap(input: String): Map[Coord, Char] = input.linesIterator
    .zipWithIndex
    .flatMap((line, y) => line.zipWithIndex.map((c, x) => (Coord(x, y), c)))
    .toMap

extension (coord: Coord)
  def xRange(rhs: Coord): Range = coord.xInterval(rhs).toRange
  def yRange(rhs: Coord): Range = coord.yInterval(rhs).toRange

extension [T](seq: Seq[Seq[T]])
  def apply(row: Long): Seq[T] = seq(row.toInt)

  def apply(coord: Coord): T = seq(coord.row.toInt)(coord.col.toInt)

  def isDefinedAt(coord: Coord): Boolean =
    seq.isDefinedAt(coord.row.toInt) && seq(coord.row.toInt).isDefinedAt(coord.col.toInt)

  def updated(coord: Coord, value: T): Seq[Seq[T]] =
    seq.updated(coord.row.toInt, seq(coord.row.toInt).updated(coord.col.toInt, value))

extension (seq: Seq[String])
  @targetName("applyCoord")
  def apply(coord: Coord): Char = seq(coord.row.toInt)(coord.col.toInt)

  @targetName("isDefinedAtCoord")
  def isDefinedAt(coord: Coord): Boolean =
    seq.isDefinedAt(coord.row.toInt) && seq(coord.row.toInt).isDefinedAt(coord.col.toInt)
