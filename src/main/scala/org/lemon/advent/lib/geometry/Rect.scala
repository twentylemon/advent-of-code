package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

import scala.annotation.targetName

object Rect:
  def apply(grid: Map[Point, ?]): Rect = apply(grid.keySet)

  def apply(points: Iterable[Point]): Rect =
    val (xs, ys) = (points.map(_.x), points.map(_.y))
    Rect(xRange = Interval(xs.min, xs.max), yRange = Interval(ys.min, ys.max))

  def apply(grid: Seq[Seq[?]]): Rect =
    Rect(yRange = Interval[Long](grid.indices), xRange = Interval[Long](grid.head.indices))

  @targetName("fromLines")
  def apply(lines: Seq[String]): Rect =
    Rect(yRange = Interval[Long](lines.indices), xRange = Interval[Long](lines.head.indices))

  def apply(left: Long, right: Long, top: Long, bottom: Long): Rect =
    Rect(Interval(left, right), Interval(top, bottom))

  def apply(width: Long, height: Long): Rect =
    apply(0, width - 1, 0, height - 1)

  given Conversion[Rect, Iterator[Point]] = _.iterator

/** A 2d rectangle.
  * @param xRange the x bounds of the rectangle
  * @param yRange the y bounds of the rectangle
  */
case class Rect(xRange: Interval[Long], yRange: Interval[Long]):
  def left: Long = xRange.min
  def right: Long = xRange.max
  def top: Long = yRange.min
  def bottom: Long = yRange.max

  def topLeft: Point = Point(left, top)
  def bottomRight: Point = Point(right, bottom)
  def topRight: Point = Point(right, top)
  def bottomLeft: Point = Point(left, bottom)
  def corners: Seq[Point] = Seq(topLeft, topRight, bottomRight, bottomLeft)

  def width: Long = xRange.length
  def height: Long = yRange.length

  def size: Long = width * height

  /** @return the total length of the rectangle's edges */
  def perimeter: Long = if isEmpty then 0 else 2 * (width + height)

  def isEmpty: Boolean = xRange.isEmpty || yRange.isEmpty
  def nonEmpty: Boolean = !isEmpty

  def contains(point: Point): Boolean = xRange.contains(point.x) && yRange.contains(point.y)
  def apply(point: Point): Boolean = contains(point)

  /** @return all the points in the rectangle, row by row from the top left */
  def iterator: Iterator[Point] = for y <- yRange.iterator; x <- xRange.iterator yield Point(x, y)

  def col(x: Long): Rect =
    require(xRange.contains(x), s"$this does not contain column $x")
    copy(xRange = Interval(x, x))

  def reverseCol(x: Long): Iterator[Point] =
    require(xRange.contains(x), s"$this does not contain column $x")
    for y <- yRange.reverseIterator yield Point(x, y)

  def leftCol: Rect = col(left)
  def rightCol: Rect = col(right)

  def row(y: Long): Rect =
    require(yRange.contains(y), s"$this does not contain row $y")
    copy(yRange = Interval(y, y))

  def reverseRow(y: Long): Iterator[Point] =
    require(yRange.contains(y), s"$this does not contain row $y")
    for x <- xRange.reverseIterator yield Point(x, y)

  def topRow: Rect = row(top)
  def bottomRow: Rect = row(bottom)

  def boundary: Iterator[Point] =
    if isEmpty then Iterator.empty
    else if width == 1 then leftCol.iterator
    else if height == 1 then topRow.iterator
    else
      topRow.iterator ++ rightCol.iterator.drop(1) ++ reverseRow(bottom).drop(1) ++
        reverseCol(left).drop(1).take(height.toInt - 2)

  def upDiagonal(startAt: Point): Iterator[Point] =
    require(contains(startAt), s"$this does not contain startAt $startAt")
    Iterator.iterate(startAt)(_.up.right).takeWhile(contains)

  def downDiagonal(startAt: Point): Iterator[Point] =
    require(contains(startAt), s"$this does not contain startAt $startAt")
    Iterator.iterate(startAt)(_.down.right).takeWhile(contains)

  def rows: Iterator[Rect] = yRange.iterator.map(row)
  def cols: Iterator[Rect] = xRange.iterator.map(col)
  def upDiagonals: Iterator[Iterator[Point]] =
    xRange.iterator.map(x => upDiagonal(Point(x, bottom))) ++
      yRange.reverseIterator.drop(1).map(y => upDiagonal(Point(left, y)))
  def downDiagonals: Iterator[Iterator[Point]] =
    xRange.iterator.map(x => downDiagonal(Point(x, top))) ++
      yRange.iterator.drop(1).map(y => downDiagonal(Point(left, y)))
  def diagonals: Iterator[Iterator[Point]] = upDiagonals ++ downDiagonals

  /** Iterates over _all_ (width x height) areas within this area.
    * Areas returned will overlap each other, it's _every_ sub-area.
    * @param width the sub-area width
    * @param height the sub-area height
    * @return iterator of all sub-areas of the given size in this area
    */
  def rectangles(width: Long, height: Long): Iterator[Rect] =
    for
      startX <- xRange.take(this.width - width + 1).iterator
      startY <- yRange.take(this.height - height + 1).iterator
    yield Rect(Interval(startX, startX + width - 1), Interval(startY, startY + height - 1))

  /** Returns the quadrants of this rectangle. If the rectangle has an odd width or height,
    * the middle column or row is in the left or top quadrants.
    * @return the non-empty quadrants of this rectangle
    */
  def quadrants: Seq[Rect] = for y <- yRange.halves; x <- xRange.halves yield Rect(x, y)

  def growLeft(n: Long): Rect = copy(xRange = xRange.growStart(n))
  def growRight(n: Long): Rect = copy(xRange = xRange.growEnd(n))
  def growTop(n: Long): Rect = copy(yRange = yRange.growStart(n))
  def growBottom(n: Long): Rect = copy(yRange = yRange.growEnd(n))
  def expand(n: Long): Rect = Rect(xRange.expand(n), yRange.expand(n))

  def dropLeft(n: Long): Rect = growLeft(-n)
  def dropRight(n: Long): Rect = growRight(-n)
  def dropTop(n: Long): Rect = growTop(-n)
  def dropBottom(n: Long): Rect = growBottom(-n)
  def contract(n: Long): Rect = Rect(xRange.contract(n), yRange.contract(n))

  def translate(offset: Point): Rect = Rect(xRange.shift(offset.x), yRange.shift(offset.y))

  def encloses(rhs: Rect): Boolean =
    rhs.isEmpty || xRange.containsSlice(rhs.xRange) && yRange.containsSlice(rhs.yRange)

  def overlaps(rhs: Rect): Boolean = xRange.intersects(rhs.xRange) && yRange.intersects(rhs.yRange)
  def intersects(rhs: Rect): Boolean = overlaps(rhs)

  def intersect(rhs: Rect): Rect = Rect(xRange & rhs.xRange, yRange & rhs.yRange)

  def &(rhs: Rect): Rect = intersect(rhs)

  /** Returns the points in this rectangle that are not in `rhs`, as disjoint rectangles.
    * @param rhs the rectangle to remove
    * @return the disjoint rectangles
    */
  def diff(rhs: Rect): Seq[Rect] =
    val common = intersect(rhs)
    if isEmpty then Seq.empty
    else if common.isEmpty then Seq(this)
    else
      (Diet(xRange) - common.xRange).iterator.map(x => Rect(x, yRange)).toSeq ++
        (Diet(yRange) - common.yRange).iterator.map(y => Rect(common.xRange, y))

  def --(rhs: Rect): Seq[Rect] = diff(rhs)

  def clamp(point: Point): Point = Point(xRange.clamp(point.x), yRange.clamp(point.y))

  def wrap(point: Point): Point = Point(xRange.wrap(point.x), yRange.wrap(point.y))

  def show(point2Char: Point => Char): String = rows.map(_.map(point2Char).mkString + "\n").mkString

  override def hashCode: Int = xRange.## * (0x9e3779b9 * 0x9e3779b9) + yRange.##
