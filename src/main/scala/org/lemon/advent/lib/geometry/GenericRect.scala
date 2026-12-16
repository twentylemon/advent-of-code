package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

import scala.math.Integral.Implicits.*

object GenericRect:
  def apply[N: Integral](grid: Map[GenericPoint[N], ?]): GenericRect[N] = apply(grid.keySet)

  def apply[N: Integral](points: Iterable[GenericPoint[N]]): GenericRect[N] =
    val (xs, ys) = (points.map(_.x), points.map(_.y))
    GenericRect(xRange = GenericInterval(xs.min, xs.max), yRange = GenericInterval(ys.min, ys.max))

  def apply[N: Integral](left: N, right: N, top: N, bottom: N): GenericRect[N] =
    GenericRect(GenericInterval(left, right), GenericInterval(top, bottom))

  def apply[N: Integral](width: N, height: N): GenericRect[N] =
    apply(`0`, width - `1`, `0`, height - `1`)

  given [N]: Conversion[GenericRect[N], Iterator[GenericPoint[N]]] = _.iterator

/** A 2d rectangle with generic integral bounds.
  * @param xRange the x bounds of the rectangle
  * @param yRange the y bounds of the rectangle
  * @tparam N the numeric type for coordinates
  */
case class GenericRect[N: Integral](xRange: GenericInterval[N], yRange: GenericInterval[N]):
  def left: N = xRange.min
  def right: N = xRange.max
  def top: N = yRange.min
  def bottom: N = yRange.max

  def topLeft: GenericPoint[N] = GenericPoint(left, top)
  def bottomRight: GenericPoint[N] = GenericPoint(right, bottom)
  def topRight: GenericPoint[N] = GenericPoint(right, top)
  def bottomLeft: GenericPoint[N] = GenericPoint(left, bottom)
  def corners: Seq[GenericPoint[N]] = Seq(topLeft, topRight, bottomRight, bottomLeft)

  def width: N = xRange.length
  def height: N = yRange.length

  def size: N = width * height

  /** @return the total length of the rectangle's edges */
  def perimeter: N = if isEmpty then `0` else fromInt[N](2) * (width + height)

  def isEmpty: Boolean = xRange.isEmpty || yRange.isEmpty
  def nonEmpty: Boolean = !isEmpty

  def contains(point: GenericPoint[N]): Boolean = xRange.contains(point.x) && yRange.contains(point.y)
  def apply(point: GenericPoint[N]): Boolean = contains(point)

  /** @return all the points in the rectangle, row by row from the top left */
  def iterator: Iterator[GenericPoint[N]] = for y <- yRange.iterator; x <- xRange.iterator yield GenericPoint(x, y)

  def col(x: N): GenericRect[N] =
    require(xRange.contains(x), s"$this does not contain column $x")
    copy(xRange = GenericInterval(x, x))

  def reverseCol(x: N): Iterator[GenericPoint[N]] =
    require(xRange.contains(x), s"$this does not contain column $x")
    for y <- yRange.reverseIterator yield GenericPoint(x, y)

  def leftCol: GenericRect[N] = col(left)
  def rightCol: GenericRect[N] = col(right)

  def row(y: N): GenericRect[N] =
    require(yRange.contains(y), s"$this does not contain row $y")
    copy(yRange = GenericInterval(y, y))

  def reverseRow(y: N): Iterator[GenericPoint[N]] =
    require(yRange.contains(y), s"$this does not contain row $y")
    for x <- xRange.reverseIterator yield GenericPoint(x, y)

  def topRow: GenericRect[N] = row(top)
  def bottomRow: GenericRect[N] = row(bottom)

  def boundary: Iterator[GenericPoint[N]] =
    if isEmpty then Iterator.empty
    else if width == `1` then leftCol.iterator
    else if height == `1` then topRow.iterator
    else
      topRow.iterator ++ rightCol.iterator.drop(1) ++ reverseRow(bottom).drop(1) ++
        reverseCol(left).drop(1).take(height.toInt - 2)

  def upDiagonal(startAt: GenericPoint[N]): Iterator[GenericPoint[N]] =
    require(contains(startAt), s"$this does not contain startAt $startAt")
    Iterator.iterate(startAt)(_.up.right).takeWhile(contains)

  def downDiagonal(startAt: GenericPoint[N]): Iterator[GenericPoint[N]] =
    require(contains(startAt), s"$this does not contain startAt $startAt")
    Iterator.iterate(startAt)(_.down.right).takeWhile(contains)

  def rows: Iterator[GenericRect[N]] = yRange.iterator.map(row)
  def cols: Iterator[GenericRect[N]] = xRange.iterator.map(col)
  def upDiagonals: Iterator[Iterator[GenericPoint[N]]] =
    xRange.iterator.map(x => upDiagonal(GenericPoint(x, bottom))) ++
      yRange.reverseIterator.drop(1).map(y => upDiagonal(GenericPoint(left, y)))
  def downDiagonals: Iterator[Iterator[GenericPoint[N]]] =
    xRange.iterator.map(x => downDiagonal(GenericPoint(x, top))) ++
      yRange.iterator.drop(1).map(y => downDiagonal(GenericPoint(left, y)))
  def diagonals: Iterator[Iterator[GenericPoint[N]]] = upDiagonals ++ downDiagonals

  /** Iterates over _all_ (width x height) areas within this area.
    * Areas returned will overlap each other, it's _every_ sub-area.
    * @param width the sub-area width
    * @param height the sub-area height
    * @return iterator of all sub-areas of the given size in this area
    */
  def rectangles(width: N, height: N): Iterator[GenericRect[N]] =
    for
      startX <- xRange.take(this.width - width + `1`).iterator
      startY <- yRange.take(this.height - height + `1`).iterator
    yield GenericRect(GenericInterval(startX, startX + width - `1`), GenericInterval(startY, startY + height - `1`))

  /** Returns the quadrants of this rectangle. If the rectangle has an odd width or height,
    * the middle column or row is in the left or top quadrants.
    * @return the non-empty quadrants of this rectangle
    */
  def quadrants: Seq[GenericRect[N]] = for y <- yRange.halves; x <- xRange.halves yield GenericRect(x, y)

  def growLeft(n: N): GenericRect[N] = copy(xRange = xRange.growStart(n))
  def growRight(n: N): GenericRect[N] = copy(xRange = xRange.growEnd(n))
  def growTop(n: N): GenericRect[N] = copy(yRange = yRange.growStart(n))
  def growBottom(n: N): GenericRect[N] = copy(yRange = yRange.growEnd(n))
  def expand(n: N): GenericRect[N] = GenericRect(xRange.expand(n), yRange.expand(n))

  def dropLeft(n: N): GenericRect[N] = growLeft(-n)
  def dropRight(n: N): GenericRect[N] = growRight(-n)
  def dropTop(n: N): GenericRect[N] = growTop(-n)
  def dropBottom(n: N): GenericRect[N] = growBottom(-n)
  def contract(n: N): GenericRect[N] = GenericRect(xRange.contract(n), yRange.contract(n))

  def translate(offset: GenericPoint[N]): GenericRect[N] = GenericRect(xRange.shift(offset.x), yRange.shift(offset.y))

  def encloses(rhs: GenericRect[N]): Boolean =
    rhs.isEmpty || xRange.containsSlice(rhs.xRange) && yRange.containsSlice(rhs.yRange)

  def overlaps(rhs: GenericRect[N]): Boolean = xRange.intersects(rhs.xRange) && yRange.intersects(rhs.yRange)
  def intersects(rhs: GenericRect[N]): Boolean = overlaps(rhs)

  def intersect(rhs: GenericRect[N]): GenericRect[N] = GenericRect(xRange & rhs.xRange, yRange & rhs.yRange)

  def &(rhs: GenericRect[N]): GenericRect[N] = intersect(rhs)

  /** Returns the points in this rectangle that are not in `rhs`, as disjoint rectangles.
    * @param rhs the rectangle to remove
    * @return the disjoint rectangles
    */
  def diff(rhs: GenericRect[N]): Seq[GenericRect[N]] =
    val common = intersect(rhs)
    if isEmpty then Seq.empty
    else if common.isEmpty then Seq(this)
    else
      (GenericDiet(xRange) - common.xRange).iterator.map(x => GenericRect(x, yRange)).toSeq ++
        (GenericDiet(yRange) - common.yRange).iterator.map(y => GenericRect(common.xRange, y))

  def --(rhs: GenericRect[N]): Seq[GenericRect[N]] = diff(rhs)

  def clamp(point: GenericPoint[N]): GenericPoint[N] = GenericPoint(xRange.clamp(point.x), yRange.clamp(point.y))

  def wrap(point: GenericPoint[N]): GenericPoint[N] = GenericPoint(xRange.wrap(point.x), yRange.wrap(point.y))

  def show(point2Char: GenericPoint[N] => Char): String = rows.map(_.map(point2Char).mkString + "\n").mkString

  override def hashCode: Int = xRange.## * (0x9e3779b9 * 0x9e3779b9) + yRange.##
