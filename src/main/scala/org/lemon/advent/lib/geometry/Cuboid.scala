package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

object Cuboid:
  /** @return the smallest cuboid enclosing all the points */
  def apply(points: Iterable[Point3]): Cuboid =
    val (xs, ys, zs) = (points.map(_.x), points.map(_.y), points.map(_.z))
    Cuboid(Interval(xs.min, xs.max), Interval(ys.min, ys.max), Interval(zs.min, zs.max))

  def apply(xRange: Range, yRange: Range, zRange: Range): Cuboid =
    Cuboid(Interval[Long](xRange), Interval[Long](yRange), Interval[Long](zRange))

  /** @return a cuboid of the given size, starting at the origin */
  def apply(width: Long, height: Long, depth: Long): Cuboid =
    Cuboid(Interval(0L, width - 1), Interval(0L, height - 1), Interval(0L, depth - 1))

  given Conversion[Cuboid, Iterator[Point3]] = _.iterator

/** A 3d cuboid.
  * @param xRange the x bounds of the cuboid
  * @param yRange the y bounds of the cuboid
  * @param zRange the z bounds of the cuboid
  */
case class Cuboid(xRange: Interval[Long], yRange: Interval[Long], zRange: Interval[Long]):
  def left: Long = xRange.min
  def right: Long = xRange.max
  def top: Long = yRange.min
  def bottom: Long = yRange.max
  def front: Long = zRange.min
  def back: Long = zRange.max

  def topLeftFront: Point3 = Point3(left, top, front)
  def topRightFront: Point3 = Point3(right, top, front)
  def bottomLeftFront: Point3 = Point3(left, bottom, front)
  def bottomRightFront: Point3 = Point3(right, bottom, front)
  def topLeftBack: Point3 = Point3(left, top, back)
  def topRightBack: Point3 = Point3(right, top, back)
  def bottomLeftBack: Point3 = Point3(left, bottom, back)
  def bottomRightBack: Point3 = Point3(right, bottom, back)

  def corners: Seq[Point3] = Seq(
    topLeftFront,
    topRightFront,
    bottomRightFront,
    bottomLeftFront,
    topLeftBack,
    topRightBack,
    bottomRightBack,
    bottomLeftBack,
  )

  def width: Long = xRange.length
  def height: Long = yRange.length
  def depth: Long = zRange.length

  def size: Long = width * height * depth

  /** @return the total area of the cuboid's faces */
  def surfaceArea: Long =
    if isEmpty then 0 else 2 * (width * height + height * depth + width * depth)

  def isEmpty: Boolean = xRange.isEmpty || yRange.isEmpty || zRange.isEmpty
  def nonEmpty: Boolean = !isEmpty

  def contains(point: Point3): Boolean =
    xRange.contains(point.x) && yRange.contains(point.y) && zRange.contains(point.z)
  def apply(point: Point3): Boolean = contains(point)

  /** @return all the points in the cuboid, by z, then y, then x */
  def iterator: Iterator[Point3] =
    for z <- zRange.iterator; y <- yRange.iterator; x <- xRange.iterator yield Point3(x, y, z)

  def leftFace: Cuboid = copy(xRange = Interval(left, left))
  def rightFace: Cuboid = copy(xRange = Interval(right, right))
  def topFace: Cuboid = copy(yRange = Interval(top, top))
  def bottomFace: Cuboid = copy(yRange = Interval(bottom, bottom))
  def frontFace: Cuboid = copy(zRange = Interval(front, front))
  def backFace: Cuboid = copy(zRange = Interval(back, back))

  /** @return the 6 faces, each a cuboid one wide along its axis */
  def faces: Seq[Cuboid] = Seq(leftFace, rightFace, topFace, bottomFace, frontFace, backFace)

  /** Returns the octants of this cuboid. If the cuboid has an odd length along an axis,
    * the middle slice is in the left, top, or front octants.
    * @return the non-empty octants of this cuboid
    */
  def octants: Seq[Cuboid] = for x <- xRange.halves; y <- yRange.halves; z <- zRange.halves yield Cuboid(x, y, z)

  def expand(n: Long): Cuboid = Cuboid(xRange.expand(n), yRange.expand(n), zRange.expand(n))
  def contract(n: Long): Cuboid = Cuboid(xRange.contract(n), yRange.contract(n), zRange.contract(n))

  def translate(offset: Point3): Cuboid =
    Cuboid(xRange.shift(offset.x), yRange.shift(offset.y), zRange.shift(offset.z))

  def encloses(rhs: Cuboid): Boolean =
    rhs.isEmpty ||
      xRange.containsSlice(rhs.xRange) && yRange.containsSlice(rhs.yRange) && zRange.containsSlice(rhs.zRange)

  def overlaps(rhs: Cuboid): Boolean =
    xRange.intersects(rhs.xRange) && yRange.intersects(rhs.yRange) && zRange.intersects(rhs.zRange)
  def intersects(rhs: Cuboid): Boolean = overlaps(rhs)

  def intersect(rhs: Cuboid): Cuboid = Cuboid(xRange & rhs.xRange, yRange & rhs.yRange, zRange & rhs.zRange)
  def &(rhs: Cuboid): Cuboid = intersect(rhs)

  /** Returns the points in this cuboid that are not in `rhs`, as disjoint cuboids.
    * @param rhs the cuboid to remove
    * @return the disjoint cuboids
    */
  def diff(rhs: Cuboid): Seq[Cuboid] =
    val common = intersect(rhs)
    if isEmpty then Seq.empty
    else if common.isEmpty then Seq(this)
    else
      (Diet(xRange) - common.xRange).iterator.map(x => Cuboid(x, yRange, zRange)).toSeq ++
        (Diet(yRange) - common.yRange).iterator.map(y => Cuboid(common.xRange, y, zRange)) ++
        (Diet(zRange) - common.zRange).iterator.map(z => Cuboid(common.xRange, common.yRange, z))

  def --(rhs: Cuboid): Seq[Cuboid] = diff(rhs)

  def clamp(point: Point3): Point3 = Point3(xRange.clamp(point.x), yRange.clamp(point.y), zRange.clamp(point.z))

  def wrap(point: Point3): Point3 = Point3(xRange.wrap(point.x), yRange.wrap(point.y), zRange.wrap(point.z))

  def xy: Rect = Rect(xRange, yRange)
  def xz: Rect = Rect(xRange, zRange)
  def yz: Rect = Rect(yRange, zRange)

  override def hashCode: Int =
    (xRange.## * (0x9e3779b9 * 0x9e3779b9) + yRange.##) * (0x9e3779b9 * 0x9e3779b9) + zRange.##
