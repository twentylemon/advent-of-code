package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

import scala.math.Integral.Implicits.*

object GenericCuboid:
  /** @return the smallest cuboid enclosing all the points */
  def apply[N: Integral](points: Iterable[GenericPoint3[N]]): GenericCuboid[N] =
    val (xs, ys, zs) = (points.map(_.x), points.map(_.y), points.map(_.z))
    GenericCuboid(GenericInterval(xs.min, xs.max), GenericInterval(ys.min, ys.max), GenericInterval(zs.min, zs.max))

  def apply[N: Integral](xRange: Range, yRange: Range, zRange: Range): GenericCuboid[N] =
    GenericCuboid(GenericInterval[N](xRange), GenericInterval[N](yRange), GenericInterval[N](zRange))

  /** @return a cuboid of the given size, starting at the origin */
  def apply[N: Integral](width: N, height: N, depth: N): GenericCuboid[N] =
    GenericCuboid(
      GenericInterval(`0`, width - `1`),
      GenericInterval(`0`, height - `1`),
      GenericInterval(`0`, depth - `1`)
    )

  given [N]: Conversion[GenericCuboid[N], Iterator[GenericPoint3[N]]] = _.iterator

/** A 3d cuboid with generic integral bounds.
  * @param xRange the x bounds of the cuboid
  * @param yRange the y bounds of the cuboid
  * @param zRange the z bounds of the cuboid
  * @tparam N the numeric type for coordinates
  */
case class GenericCuboid[N: Integral](
    xRange: GenericInterval[N],
    yRange: GenericInterval[N],
    zRange: GenericInterval[N]
):
  def left: N = xRange.min
  def right: N = xRange.max
  def top: N = yRange.min
  def bottom: N = yRange.max
  def front: N = zRange.min
  def back: N = zRange.max

  def topLeftFront: GenericPoint3[N] = GenericPoint3(left, top, front)
  def topRightFront: GenericPoint3[N] = GenericPoint3(right, top, front)
  def bottomLeftFront: GenericPoint3[N] = GenericPoint3(left, bottom, front)
  def bottomRightFront: GenericPoint3[N] = GenericPoint3(right, bottom, front)
  def topLeftBack: GenericPoint3[N] = GenericPoint3(left, top, back)
  def topRightBack: GenericPoint3[N] = GenericPoint3(right, top, back)
  def bottomLeftBack: GenericPoint3[N] = GenericPoint3(left, bottom, back)
  def bottomRightBack: GenericPoint3[N] = GenericPoint3(right, bottom, back)

  def corners: Seq[GenericPoint3[N]] = Seq(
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

  def contains(point: GenericPoint3[N]): Boolean =
    xRange.contains(point.x) && yRange.contains(point.y) && zRange.contains(point.z)
  def apply(point: GenericPoint3[N]): Boolean = contains(point)

  /** @return all the points in the cuboid, by z, then y, then x */
  def iterator: Iterator[GenericPoint3[N]] =
    for z <- zRange.iterator; y <- yRange.iterator; x <- xRange.iterator yield GenericPoint3(x, y, z)

  def leftFace: GenericCuboid[N] = copy(xRange = GenericInterval(left, left))
  def rightFace: GenericCuboid[N] = copy(xRange = GenericInterval(right, right))
  def topFace: GenericCuboid[N] = copy(yRange = GenericInterval(top, top))
  def bottomFace: GenericCuboid[N] = copy(yRange = GenericInterval(bottom, bottom))
  def frontFace: GenericCuboid[N] = copy(zRange = GenericInterval(front, front))
  def backFace: GenericCuboid[N] = copy(zRange = GenericInterval(back, back))

  /** @return the 6 faces, each a cuboid one wide along its axis */
  def faces: Seq[GenericCuboid[N]] = Seq(leftFace, rightFace, topFace, bottomFace, frontFace, backFace)

  /** Returns the octants of this cuboid. If the cuboid has an odd length along an axis,
    * the middle slice is in the left, top, or front octants.
    * @return the non-empty octants of this cuboid
    */
  def octants: Seq[GenericCuboid[N]] =
    for x <- xRange.halves; y <- yRange.halves; z <- zRange.halves yield GenericCuboid(x, y, z)

  def expand(n: N): GenericCuboid[N] = GenericCuboid(xRange.expand(n), yRange.expand(n), zRange.expand(n))
  def contract(n: N): GenericCuboid[N] = GenericCuboid(xRange.contract(n), yRange.contract(n), zRange.contract(n))

  def translate(offset: GenericPoint3[N]): GenericCuboid[N] =
    GenericCuboid(xRange.shift(offset.x), yRange.shift(offset.y), zRange.shift(offset.z))

  def encloses(rhs: GenericCuboid[N]): Boolean =
    rhs.isEmpty ||
      xRange.containsSlice(rhs.xRange) && yRange.containsSlice(rhs.yRange) && zRange.containsSlice(rhs.zRange)

  def overlaps(rhs: GenericCuboid[N]): Boolean =
    xRange.intersects(rhs.xRange) && yRange.intersects(rhs.yRange) && zRange.intersects(rhs.zRange)
  def intersects(rhs: GenericCuboid[N]): Boolean = overlaps(rhs)

  def intersect(rhs: GenericCuboid[N]): GenericCuboid[N] =
    GenericCuboid(xRange & rhs.xRange, yRange & rhs.yRange, zRange & rhs.zRange)
  def &(rhs: GenericCuboid[N]): GenericCuboid[N] = intersect(rhs)

  /** Returns the points in this cuboid that are not in `rhs`, as disjoint cuboids.
    * @param rhs the cuboid to remove
    * @return the disjoint cuboids
    */
  def diff(rhs: GenericCuboid[N]): Seq[GenericCuboid[N]] =
    val common = intersect(rhs)
    if isEmpty then Seq.empty
    else if common.isEmpty then Seq(this)
    else
      (GenericDiet(xRange) - common.xRange).iterator.map(x => GenericCuboid(x, yRange, zRange)).toSeq ++
        (GenericDiet(yRange) - common.yRange).iterator.map(y => GenericCuboid(common.xRange, y, zRange)) ++
        (GenericDiet(zRange) - common.zRange).iterator.map(z => GenericCuboid(common.xRange, common.yRange, z))

  def --(rhs: GenericCuboid[N]): Seq[GenericCuboid[N]] = diff(rhs)

  def clamp(point: GenericPoint3[N]): GenericPoint3[N] =
    GenericPoint3(xRange.clamp(point.x), yRange.clamp(point.y), zRange.clamp(point.z))

  def wrap(point: GenericPoint3[N]): GenericPoint3[N] =
    GenericPoint3(xRange.wrap(point.x), yRange.wrap(point.y), zRange.wrap(point.z))

  def xy: GenericRect[N] = GenericRect(xRange, yRange)
  def xz: GenericRect[N] = GenericRect(xRange, zRange)
  def yz: GenericRect[N] = GenericRect(yRange, zRange)

  override def hashCode: Int =
    (xRange.## * (0x9e3779b9 * 0x9e3779b9) + yRange.##) * (0x9e3779b9 * 0x9e3779b9) + zRange.##
