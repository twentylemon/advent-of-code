package org.lemon.advent.lib.geometry

/** A 2d coordinate (or vector) with any integral values. More typical to use [[Coord]],
  * but sometimes you need a `Long`.
  */
type Point[N] = N match
  case Int => IntPoint
  case Long => LongPoint
  case _ => GenericPoint[N]

object Point:
  def apply(x: Int, y: Int): Point[Int] = IntPoint(x, y)
  def apply(x: Long, y: Long): Point[Long] = LongPoint(x, y)
  def apply[N: Integral](x: N, y: N): GenericPoint[N] = GenericPoint(x, y)

  def unapply(point: Point[Int]): Point[Int] = point
  def unapply(point: Point[Long]): Point[Long] = point
  def unapply[N](point: GenericPoint[N]): GenericPoint[N] = point
