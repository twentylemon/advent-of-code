package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

import scala.annotation.targetName

/** A 3d cuboid. `Int` and `Long` cuboids are the generated [[IntCuboid]] and [[LongCuboid]].
  * Any other integral type is a [[GenericCuboid]].
  */
type Cuboid[N] = N match
  case Int => IntCuboid
  case Long => LongCuboid
  case _ => GenericCuboid[N]

object Cuboid:
  def apply(xRange: IntInterval, yRange: IntInterval, zRange: IntInterval): IntCuboid =
    IntCuboid(xRange, yRange, zRange)
  def apply(xRange: LongInterval, yRange: LongInterval, zRange: LongInterval): LongCuboid =
    LongCuboid(xRange, yRange, zRange)
  def apply[N: Integral](xRange: GenericInterval[N], yRange: GenericInterval[N], zRange: GenericInterval[N])
      : GenericCuboid[N] = GenericCuboid(xRange, yRange, zRange)

  @targetName("enclosingInts")
  def apply(points: Iterable[IntPoint3]): IntCuboid = IntCuboid(points)
  @targetName("enclosingLongs")
  def apply(points: Iterable[LongPoint3]): LongCuboid = LongCuboid(points)
  def apply[N: Integral](points: Iterable[GenericPoint3[N]]): GenericCuboid[N] = GenericCuboid(points)

  def apply(xRange: Range, yRange: Range, zRange: Range): IntCuboid = IntCuboid(xRange, yRange, zRange)

  def apply(width: Int, height: Int, depth: Int): IntCuboid = IntCuboid(width, height, depth)
  def apply(width: Long, height: Long, depth: Long): LongCuboid = LongCuboid(width, height, depth)
  def apply[N: Integral](width: N, height: N, depth: N): GenericCuboid[N] = GenericCuboid(width, height, depth)

  def unapply(cuboid: IntCuboid): IntCuboid = cuboid
  def unapply(cuboid: LongCuboid): LongCuboid = cuboid
  def unapply[N](cuboid: GenericCuboid[N]): GenericCuboid[N] = cuboid
