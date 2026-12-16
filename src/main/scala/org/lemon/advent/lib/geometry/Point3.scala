package org.lemon.advent.lib.geometry

/** A 3d coordinate (or vector). `Int` and `Long` points are the generated [[IntPoint3]] and [[LongPoint3]],
  * with primitive fields. Any other integral type is a [[GenericPoint3]].
  */
type Point3[N] = N match
  case Int => IntPoint3
  case Long => LongPoint3
  case _ => GenericPoint3[N]

object Point3:
  def apply(x: Int, y: Int, z: Int): IntPoint3 = IntPoint3(x, y, z)
  def apply(x: Long, y: Long, z: Long): LongPoint3 = LongPoint3(x, y, z)
  def apply[N: Integral](x: N, y: N, z: N): GenericPoint3[N] = GenericPoint3(x, y, z)

  def unapply(point: IntPoint3): IntPoint3 = point
  def unapply(point: LongPoint3): LongPoint3 = point
  def unapply[N](point: GenericPoint3[N]): GenericPoint3[N] = point
