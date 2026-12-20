package org.lemon.advent.lib.geometry

import scala.annotation.targetName

/** A 2d coordinate (or vector) with integer values. Integrates with [[Area]]
  * and contains some integer specific extensions over [[Point]]. Extensions are
  * also provided for [[Seq]] and [[Map]] which represent grids.
  */
type Coord = Point[Int]
object Coord:
  val origin: Coord = Point.origin[Int]
  val unitUp: Coord = Point.unitUp[Int]
  val unitDown: Coord = Point.unitDown[Int]
  val unitLeft: Coord = Point.unitLeft[Int]
  val unitRight: Coord = Point.unitRight[Int]

  def apply(x: Int, y: Int): Coord = Point(x, y)
  def unapply(coord: Coord): Coord = coord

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
  def apply(coord: Coord): T = seq(coord.row)(coord.col)

  def isDefinedAt(coord: Coord): Boolean = seq.isDefinedAt(coord.row) && seq(coord.row).isDefinedAt(coord.col)

  def updated(coord: Coord, value: T): Seq[Seq[T]] = seq.updated(coord.row, seq(coord.row).updated(coord.col, value))

extension (seq: Seq[String])
  @targetName("applyCoord")
  def apply(coord: Coord): Char = seq(coord.row)(coord.col)

  @targetName("isDefinedAtCoord")
  def isDefinedAt(coord: Coord): Boolean = seq.isDefinedAt(coord.row) && seq(coord.row).isDefinedAt(coord.col)
