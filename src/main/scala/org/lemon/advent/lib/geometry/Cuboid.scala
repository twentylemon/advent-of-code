package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

import scala.annotation.targetName

/** A 3d cuboid with generic integral bounds.
  * @tparam N the numeric type for coordinates
  */
type Cuboid[N] = N match
  case Int => IntCuboid
  case Long => LongCuboid
  case _ => GenericCuboid[N]

object Cuboid:
  def apply(xRange: Interval[Int], yRange: Interval[Int], zRange: Interval[Int]): Cuboid[Int] =
    IntCuboid(xRange, yRange, zRange)
  def apply(xRange: Interval[Long], yRange: Interval[Long], zRange: Interval[Long]): Cuboid[Long] =
    LongCuboid(xRange, yRange, zRange)
  def apply[N: Integral](xRange: GenericInterval[N], yRange: GenericInterval[N], zRange: GenericInterval[N])
      : GenericCuboid[N] = GenericCuboid(xRange, yRange, zRange)

  /** @return the smallest cuboid enclosing all the points */
  @targetName("enclosingInts")
  def apply(points: Iterable[Point3[Int]]): Cuboid[Int] = IntCuboid(points)

  /** @return the smallest cuboid enclosing all the points */
  @targetName("enclosingLongs")
  def apply(points: Iterable[Point3[Long]]): Cuboid[Long] = LongCuboid(points)

  /** @return the smallest cuboid enclosing all the points */
  def apply[N: Integral](points: Iterable[GenericPoint3[N]]): GenericCuboid[N] = GenericCuboid(points)

  def apply(xRange: Range, yRange: Range, zRange: Range): Cuboid[Int] = IntCuboid(xRange, yRange, zRange)

  /** @return a cuboid of the given size, starting at the origin */
  def apply(width: Int, height: Int, depth: Int): Cuboid[Int] = IntCuboid(width, height, depth)

  /** @return a cuboid of the given size, starting at the origin */
  def apply(width: Long, height: Long, depth: Long): Cuboid[Long] = LongCuboid(width, height, depth)

  /** @return a cuboid of the given size, starting at the origin */
  def apply[N: Integral](width: N, height: N, depth: N): GenericCuboid[N] = GenericCuboid(width, height, depth)

  def unapply(cuboid: Cuboid[Int]): Cuboid[Int] = cuboid
  def unapply(cuboid: Cuboid[Long]): Cuboid[Long] = cuboid
  def unapply[N](cuboid: GenericCuboid[N]): GenericCuboid[N] = cuboid
