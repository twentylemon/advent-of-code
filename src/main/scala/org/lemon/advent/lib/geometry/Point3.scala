package org.lemon.advent.lib.geometry

import scala.compiletime.{erasedValue, summonInline}

/** A 3d coordinate (or vector) with any integral values. */
type Point3[N] <: Point3Ops[N] = N match
  case Int => IntPoint3 & Point3Ops[N]
  case Long => LongPoint3 & Point3Ops[N]
  case _ => GenericPoint3[N]

object Point3:
  def apply(x: Int, y: Int, z: Int): Point3[Int] = IntPoint3(x, y, z)
  def apply(x: Long, y: Long, z: Long): Point3[Long] = LongPoint3(x, y, z)
  inline def apply[N](x: N, y: N, z: N): Point3[N] = (inline erasedValue[N] match {
    case _: Int => apply(x.asInstanceOf[Int], y.asInstanceOf[Int], z.asInstanceOf[Int])
    case _: Long => apply(x.asInstanceOf[Long], y.asInstanceOf[Long], z.asInstanceOf[Long])
    case _ =>
      summonInline[GenericPoint3[N] =:= Point3[N]]
      GenericPoint3(x, y, z)(using summonInline[Integral[N]])
  }).asInstanceOf[Point3[N]]

  def unapply[N](point: Point3Ops[N]): Point3Ops[N] = point
