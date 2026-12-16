package org.lemon.advent.lib.geometry

/** A 3d coordinate (or vector) with any integral values. */
type Point3[N] = N match
  case Int => IntPoint3
  case Long => LongPoint3
  case _ => GenericPoint3[N]

object Point3:
  def apply(x: Int, y: Int, z: Int): Point3[Int] = IntPoint3(x, y, z)
  def apply(x: Long, y: Long, z: Long): Point3[Long] = LongPoint3(x, y, z)
  def apply[N: Integral](x: N, y: N, z: N): GenericPoint3[N] = GenericPoint3(x, y, z)

  def unapply(point: Point3[Int]): Point3[Int] = point
  def unapply(point: Point3[Long]): Point3[Long] = point
  def unapply[N](point: GenericPoint3[N]): GenericPoint3[N] = point
