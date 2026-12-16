package org.lemon.advent.lib.geometry

/** A 2d coordinate (or vector). `Int` and `Long` points are the generated [[IntPoint]] and [[LongPoint]],
  * with primitive fields. Any other integral type is a [[GenericPoint]].
  */
type Point[N] = N match
  case Int => IntPoint
  case Long => LongPoint
  case _ => GenericPoint[N]

object Point:
  def apply(x: Int, y: Int): IntPoint = IntPoint(x, y)
  def apply(x: Long, y: Long): LongPoint = LongPoint(x, y)
  def apply[N: Integral](x: N, y: N): GenericPoint[N] = GenericPoint(x, y)

  def unapply(point: IntPoint): IntPoint = point
  def unapply(point: LongPoint): LongPoint = point
  def unapply[N](point: GenericPoint[N]): GenericPoint[N] = point
