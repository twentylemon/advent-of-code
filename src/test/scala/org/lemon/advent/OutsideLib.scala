package org.lemon.advent

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

import scala.collection.immutable.NumericRange

/** Compiles only if code outside `lib`, which can't see the `@specialize` templates, can use their types for any `N`. */
object OutsideLib:
  def ofRange(range: Range): (Interval[Int], Interval[Long], Interval[BigInt]) =
    (Interval(range), Interval[Long](range), Interval[BigInt](range))
  def ofRangeAny[N: Integral](range: Range): (Interval[N], Diet[N], Cuboid[N]) =
    (Interval[N](range), Diet[N](range), Cuboid[N](range, range, range))

  def construct(n: BigInt) = (
    Point(n, n),
    Point3(n, n, n),
    Interval(n, n),
    Rect(n, n),
    Cuboid(n, n, n),
    Diet(Interval(n, n)),
    Point.origin[BigInt],
    Interval.empty[BigInt],
    Diet.empty[BigInt],
    (n, n).toInterval,
  )
  def constructAny[N: Integral](n: N) = (
    Point(n, n),
    Point3(n, n, n),
    Interval(n, n),
    Rect(n, n),
    Cuboid(n, n, n),
    Diet(Interval(n, n)),
    Point.origin[N],
    Interval.empty[N],
    Diet.empty[N],
    (n, n).toInterval,
  )

  def extract(point: Point[BigInt], rect: Rect[BigInt]): (BigInt, Interval[BigInt]) =
    val Point(x, _) = point
    val Rect(xRange, _) = rect
    (x, xRange)
  def extractAny[N](point: Point[N], rect: Rect[N]): (N, Interval[N]) =
    val Point(x, _) = point
    val Rect(xRange, _) = rect
    (x, xRange)

  class Givens[N](using
      Ordering[Point[N]],
      Ordering[Point3[N]],
      Ordering[Interval[N]],
      Conversion[(N, N), Point[N]],
      Conversion[(N, N, N), Point3[N]],
      Conversion[(N, N), Interval[N]],
      Conversion[NumericRange[N], Interval[N]],
      Conversion[Rect[N], Iterator[Point[N]]],
      Conversion[Cuboid[N], Iterator[Point3[N]]],
  )
  def givens = (Givens[Int], Givens[Long], Givens[BigInt])
  def givensAny[N: Integral] = Givens[N]

  def toInterval(range: Range): Interval[Int] = range
  def toBigPoint(x: BigInt, y: BigInt): Point[BigInt] = (x, y)
  def toPoint[N: Integral](x: N, y: N): Point[N] = (x, y)
  def toPoints[N: Integral](x: N, y: N): Seq[Point[N]] = Seq((x, y), (x, y))

  def points(rect: Rect[BigInt]): Seq[Point[BigInt]] = rect.map(_.up).toSeq.sorted
  def pointsAny[N: Integral](rect: Rect[N]): Seq[Point[N]] = rect.map(_.up).toSeq.sorted
  def points3(cuboid: Cuboid[BigInt]): Seq[Point3[BigInt]] = cuboid.map(_.up).toSeq.sorted
  def points3Any[N: Integral](cuboid: Cuboid[N]): Seq[Point3[N]] = cuboid.map(_.up).toSeq.sorted

  def area(vertices: Seq[Point[BigInt]]): BigInt = vertices.shoelaceArea
  def areaAny[N: Integral](vertices: Seq[Point[N]]): N = vertices.shoelaceArea
