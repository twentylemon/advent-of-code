package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

import scala.math.Integral.Implicits.*

private object GenericCuboid:
  given [N]: Conversion[GenericCuboid[N], Cuboid[N]] = _.asInstanceOf[Cuboid[N]] // specialize: template
  def apply[N: Integral](xRange: Interval[N], yRange: Interval[N], zRange: Interval[N]): Cuboid[N] =
    new GenericCuboid(xRange, yRange, zRange)

  /** @return the smallest cuboid enclosing all the points */
  def apply[N: Integral](points: Iterable[Point3[N]]): Cuboid[N] =
    val (xs, ys, zs) = (points.map(_.x), points.map(_.y), points.map(_.z))
    GenericCuboid(
      GenericInterval(xs.min, xs.max),
      GenericInterval(ys.min, ys.max),
      GenericInterval(zs.min, zs.max),
    )

  def apply[N: Integral](xRange: Range, yRange: Range, zRange: Range): Cuboid[N] =
    GenericCuboid(GenericInterval[N](xRange), GenericInterval[N](yRange), GenericInterval[N](zRange))

  /** @return a cuboid of the given size, starting at the origin */
  def apply[N: Integral](width: N, height: N, depth: N): Cuboid[N] =
    GenericCuboid(
      GenericInterval(`0`, width - `1`),
      GenericInterval(`0`, height - `1`),
      GenericInterval(`0`, depth - `1`),
    )

  given [N]: Conversion[Cuboid[N], Iterator[Point3[N]]] = _.iterator

/** A 3d cuboid with generic integral bounds.
  * @param xRange the x bounds of the cuboid
  * @param yRange the y bounds of the cuboid
  * @param zRange the z bounds of the cuboid
  * @tparam N the numeric type for coordinates
  */
private case class GenericCuboid[@specialize(Int, Long) N: Integral](
    xRange: Interval[N],
    yRange: Interval[N],
    zRange: Interval[N]
) extends CuboidOps[N]:
  def left: N = xRange.min
  def right: N = xRange.max
  def top: N = yRange.min
  def bottom: N = yRange.max
  def front: N = zRange.min
  def back: N = zRange.max

  def topLeftFront: Point3[N] = GenericPoint3(left, top, front)
  def topRightFront: Point3[N] = GenericPoint3(right, top, front)
  def bottomLeftFront: Point3[N] = GenericPoint3(left, bottom, front)
  def bottomRightFront: Point3[N] = GenericPoint3(right, bottom, front)
  def topLeftBack: Point3[N] = GenericPoint3(left, top, back)
  def topRightBack: Point3[N] = GenericPoint3(right, top, back)
  def bottomLeftBack: Point3[N] = GenericPoint3(left, bottom, back)
  def bottomRightBack: Point3[N] = GenericPoint3(right, bottom, back)

  def corners: Seq[Point3[N]] = Seq(
    topLeftFront,
    topRightFront,
    bottomRightFront,
    bottomLeftFront,
    topLeftBack,
    topRightBack,
    bottomRightBack,
    bottomLeftBack,
  )

  def width: N = xRange.length
  def height: N = yRange.length
  def depth: N = zRange.length

  def size: N = width * height * depth

  /** @return the total area of the cuboid's faces */
  def surfaceArea: N =
    if isEmpty then `0` else fromInt[N](2) * (width * height + height * depth + width * depth)

  def isEmpty: Boolean = xRange.isEmpty || yRange.isEmpty || zRange.isEmpty
  def nonEmpty: Boolean = !isEmpty

  def contains(point: Point3[N]): Boolean =
    xRange.contains(point.x) && yRange.contains(point.y) && zRange.contains(point.z)
  def apply(point: Point3[N]): Boolean = contains(point)

  /** @return all the points in the cuboid, by z, then y, then x */
  def iterator: Iterator[Point3[N]] =
    for z <- zRange.iterator; y <- yRange.iterator; x <- xRange.iterator yield GenericPoint3(x, y, z)

  def leftFace: Cuboid[N] = copy(xRange = GenericInterval(left, left))
  def rightFace: Cuboid[N] = copy(xRange = GenericInterval(right, right))
  def topFace: Cuboid[N] = copy(yRange = GenericInterval(top, top))
  def bottomFace: Cuboid[N] = copy(yRange = GenericInterval(bottom, bottom))
  def frontFace: Cuboid[N] = copy(zRange = GenericInterval(front, front))
  def backFace: Cuboid[N] = copy(zRange = GenericInterval(back, back))

  /** @return the 6 faces, each a cuboid one wide along its axis */
  def faces: Seq[Cuboid[N]] = Seq(leftFace, rightFace, topFace, bottomFace, frontFace, backFace)

  /** Returns the octants of this cuboid. If the cuboid has an odd length along an axis,
    * the middle slice is in the left, top, or front octants.
    * @return the non-empty octants of this cuboid
    */
  def octants: Seq[Cuboid[N]] =
    for x <- xRange.halves; y <- yRange.halves; z <- zRange.halves yield GenericCuboid(x, y, z)

  def expand(n: N): Cuboid[N] = GenericCuboid(xRange.expand(n), yRange.expand(n), zRange.expand(n))
  def contract(n: N): Cuboid[N] = GenericCuboid(xRange.contract(n), yRange.contract(n), zRange.contract(n))

  def translate(offset: Point3[N]): Cuboid[N] =
    GenericCuboid(xRange.shift(offset.x), yRange.shift(offset.y), zRange.shift(offset.z))

  def encloses(rhs: Cuboid[N]): Boolean =
    rhs.isEmpty ||
      xRange.containsSlice(rhs.xRange) && yRange.containsSlice(rhs.yRange) && zRange.containsSlice(rhs.zRange)

  def overlaps(rhs: Cuboid[N]): Boolean =
    xRange.intersects(rhs.xRange) && yRange.intersects(rhs.yRange) && zRange.intersects(rhs.zRange)
  def intersects(rhs: Cuboid[N]): Boolean = overlaps(rhs)

  def intersect(rhs: Cuboid[N]): Cuboid[N] =
    GenericCuboid(xRange & rhs.xRange, yRange & rhs.yRange, zRange & rhs.zRange)
  def &(rhs: Cuboid[N]): Cuboid[N] = intersect(rhs)

  /** Returns the points in this cuboid that are not in `rhs`, as disjoint cuboids.
    * @param rhs the cuboid to remove
    * @return the disjoint cuboids
    */
  def diff(rhs: Cuboid[N]): Seq[Cuboid[N]] =
    val common = intersect(rhs)
    if isEmpty then Seq.empty
    else if common.isEmpty then Seq(this)
    else
      (GenericDiet(xRange) - common.xRange).iterator.map(x => GenericCuboid(x, yRange, zRange)).toSeq ++
        (GenericDiet(yRange) - common.yRange).iterator.map(y => GenericCuboid(common.xRange, y, zRange)) ++
        (GenericDiet(zRange) - common.zRange).iterator.map(z =>
          GenericCuboid(common.xRange, common.yRange, z)
        )

  def --(rhs: Cuboid[N]): Seq[Cuboid[N]] = diff(rhs)

  def clamp(point: Point3[N]): Point3[N] =
    GenericPoint3(xRange.clamp(point.x), yRange.clamp(point.y), zRange.clamp(point.z))

  def wrap(point: Point3[N]): Point3[N] =
    GenericPoint3(xRange.wrap(point.x), yRange.wrap(point.y), zRange.wrap(point.z))

  def xy: Rect[N] = GenericRect(xRange, yRange)
  def xz: Rect[N] = GenericRect(xRange, zRange)
  def yz: Rect[N] = GenericRect(yRange, zRange)

  override def hashCode: Int =
    (xRange.## * (0x9e3779b9 * 0x9e3779b9) + yRange.##) * (0x9e3779b9 * 0x9e3779b9) + zRange.##
