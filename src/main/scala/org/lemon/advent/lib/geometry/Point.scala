package org.lemon.advent.lib.geometry

import scala.compiletime.{erasedValue, summonInline}

/** A 2d coordinate (or vector) with any integral values. More typical to use [[Coord]],
  * but sometimes you need a `Long`.
  */
type Point[N] <: PointOps[N] = N match
  case Int => IntPoint & PointOps[N]
  case Long => LongPoint & PointOps[N]
  case _ => GenericPoint[N]

object Point:
  def apply(x: Int, y: Int): Point[Int] = IntPoint(x, y)
  def apply(x: Long, y: Long): Point[Long] = LongPoint(x, y)
  inline def apply[N](x: N, y: N): Point[N] = (inline erasedValue[N] match {
    case _: Int => apply(x.asInstanceOf[Int], y.asInstanceOf[Int])
    case _: Long => apply(x.asInstanceOf[Long], y.asInstanceOf[Long])
    case _ =>
      summonInline[GenericPoint[N] =:= Point[N]]
      GenericPoint(x, y)(using summonInline[Integral[N]])
  }).asInstanceOf[Point[N]]

  def unapply[N](point: PointOps[N]): PointOps[N] = point
