package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

import scala.annotation.targetName
import scala.compiletime.{erasedValue, summonInline}

/** A 3d cuboid with generic integral bounds.
  * @tparam N the numeric type for coordinates
  */
type Cuboid[N] <: CuboidOps[N] = N match
  case Int => IntCuboid & CuboidOps[N]
  case Long => LongCuboid & CuboidOps[N]
  case _ => GenericCuboid[N]

object Cuboid:
  def apply(xRange: Interval[Int], yRange: Interval[Int], zRange: Interval[Int]): Cuboid[Int] =
    IntCuboid(xRange, yRange, zRange)
  def apply(xRange: Interval[Long], yRange: Interval[Long], zRange: Interval[Long]): Cuboid[Long] =
    LongCuboid(xRange, yRange, zRange)
  inline def apply[N](xRange: IntervalOps[N], yRange: IntervalOps[N], zRange: IntervalOps[N]): Cuboid[N] =
    (inline erasedValue[N] match {
      case _: Int =>
        apply(
          xRange.asInstanceOf[Interval[Int]],
          yRange.asInstanceOf[Interval[Int]],
          zRange.asInstanceOf[Interval[Int]]
        )
      case _: Long =>
        apply(
          xRange.asInstanceOf[Interval[Long]],
          yRange.asInstanceOf[Interval[Long]],
          zRange.asInstanceOf[Interval[Long]]
        )
      case _ =>
        summonInline[GenericCuboid[N] =:= Cuboid[N]]
        GenericCuboid(
          xRange.asInstanceOf[Interval[N]],
          yRange.asInstanceOf[Interval[N]],
          zRange.asInstanceOf[Interval[N]]
        )(
          using summonInline[Integral[N]]
        )
    }).asInstanceOf[Cuboid[N]]

  /** @return the smallest cuboid enclosing all the points */
  @targetName("enclosingInts")
  def apply(points: Iterable[Point3[Int]]): Cuboid[Int] = IntCuboid(points)

  /** @return the smallest cuboid enclosing all the points */
  @targetName("enclosingLongs")
  def apply(points: Iterable[Point3[Long]]): Cuboid[Long] = LongCuboid(points)

  /** @return the smallest cuboid enclosing all the points */
  @targetName("enclosing")
  inline def apply[N](points: Iterable[Point3Ops[N]]): Cuboid[N] = (inline erasedValue[N] match {
    case _: Int => apply(points.asInstanceOf[Iterable[Point3[Int]]])
    case _: Long => apply(points.asInstanceOf[Iterable[Point3[Long]]])
    case _ =>
      summonInline[GenericCuboid[N] =:= Cuboid[N]]
      GenericCuboid(points.asInstanceOf[Iterable[Point3[N]]])(using summonInline[Integral[N]])
  }).asInstanceOf[Cuboid[N]]

  def apply(xRange: Range, yRange: Range, zRange: Range): Cuboid[Int] = IntCuboid(xRange, yRange, zRange)

  /** @return a cuboid of the given size, starting at the origin */
  def apply(width: Int, height: Int, depth: Int): Cuboid[Int] = IntCuboid(width, height, depth)

  /** @return a cuboid of the given size, starting at the origin */
  def apply(width: Long, height: Long, depth: Long): Cuboid[Long] = LongCuboid(width, height, depth)

  /** @return a cuboid of the given size, starting at the origin */
  inline def apply[N](width: N, height: N, depth: N): Cuboid[N] = (inline erasedValue[N] match {
    case _: Int => apply(width.asInstanceOf[Int], height.asInstanceOf[Int], depth.asInstanceOf[Int])
    case _: Long => apply(width.asInstanceOf[Long], height.asInstanceOf[Long], depth.asInstanceOf[Long])
    case _ =>
      summonInline[GenericCuboid[N] =:= Cuboid[N]]
      GenericCuboid(width, height, depth)(using summonInline[Integral[N]])
  }).asInstanceOf[Cuboid[N]]

  def unapply[N](cuboid: CuboidOps[N]): CuboidOps[N] = cuboid
