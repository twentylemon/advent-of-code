package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

private object GenericPoint:
  given [N]: Conversion[GenericPoint[N], Point[N]] = _.asInstanceOf[Point[N]] // specialize: template

  given [N: Integral]: Conversion[(N, N), Point[N]] = (coord: (N, N)) => GenericPoint(x = coord._1, y = coord._2)

  given [N: Integral]: Ordering[Point[N]] = Ordering.by[Point[N], N](_.x).orElseBy(_.y)

  def origin[N: Integral]: Point[N] = GenericPoint(`0`, `0`)
  def unitUp[N: Integral]: Point[N] = origin[N].up
  def unitDown[N: Integral]: Point[N] = origin[N].down
  def unitLeft[N: Integral]: Point[N] = origin[N].left
  def unitRight[N: Integral]: Point[N] = origin[N].right

  extension [N: Integral](vertices: Seq[Point[N]])
    /** Computes the area of a polygon using the shoelace formula.
      * @return the area of the polygon
      */
    def shoelaceArea: N = (vertices.iterator ++ vertices.headOption).sliding2.map(_ `cross` _).sum.abs / fromInt[N](2)

/** A 2d coordinate (or vector) with any integral values. More typical to use [[Coord]],
  * but sometimes you need a `Long`.
  * @param x the x coordinate
  * @param y the y coordinate
  */
private case class GenericPoint[@specialize(Int, Long) N: Integral](x: N, y: N) extends PointOps[N]:
  def row: N = y
  def col: N = x

  def up: Point[N] = shiftUp(`1`)
  def down: Point[N] = shiftDown(`1`)
  def left: Point[N] = shiftLeft(`1`)
  def right: Point[N] = shiftRight(`1`)
  def move(direction: Direction): Point[N] = shift(direction, `1`)

  def shiftUp(n: N): Point[N] = copy(y = y - n)
  def shiftDown(n: N): Point[N] = copy(y = y + n)
  def shiftLeft(n: N): Point[N] = copy(x = x - n)
  def shiftRight(n: N): Point[N] = copy(x = x + n)
  def shift(direction: Direction, n: N): Point[N] = direction match
    case Direction.Up => shiftUp(n)
    case Direction.Down => shiftDown(n)
    case Direction.Left => shiftLeft(n)
    case Direction.Right => shiftRight(n)

  def walk(step: Point[N]): Iterator[Point[N]] = Iterator.iterate[Point[N]](this)(_ + step)
  def walk(direction: Direction): Iterator[Point[N]] = Iterator.iterate[Point[N]](this)(_.move(direction))

  def adjacent: Seq[Point[N]] = Seq(up, down, left, right)
  def surrounding: Seq[Point[N]] = Seq(up, down, left, right, up.left, up.right, down.left, down.right)

  def manhattan(rhs: Point[N]): N = (x - rhs.x).abs + (y - rhs.y).abs
  def chessboard(rhs: Point[N]): N = (x - rhs.x).abs max (y - rhs.y).abs
  def euclidean(rhs: Point[N]): N =
    val (dx, dy) = (x - rhs.x, y - rhs.y)
    dx * dx + dy * dy

  /** Returns an iterator of all points within `distance` of this point using the given metric.
    * This checks all points in a square around the point, assuming that for each row, the metric
    * is symmetric in `dx` and grows with `|dx|` (eg manhattan, chessboard, squared euclidean).
    * @param distance the maximum distance, inclusive
    * @param metric the distance function to use
    * @return iterator of all points within `distance` of this point, including the point itself
    */
  def within(distance: N, metric: (Point[N], Point[N]) => N): Iterator[Point[N]] =
    for
      dy <- Interval(-distance, distance).iterator
      max = Interval(`0`, distance).reverseIterator
        .find(dx => metric(this, Point(x + dx, y + dy)) <= distance)
        .getOrElse(`-1`)
      dx <- Interval(-max, max).iterator
    yield Point(x + dx, y + dy)

  def xInterval(rhs: Point[N]): Interval[N] = Interval(x min rhs.x, x max rhs.x)
  def yInterval(rhs: Point[N]): Interval[N] = Interval(y min rhs.y, y max rhs.y)
  def bounding(rhs: Point[N]): Rect[N] = Rect(xRange = xInterval(rhs), yRange = yInterval(rhs))

  def flip: Point[N] = Point(x = y, y = x)

  def rotateRight: Point[N] = Point(x = -y, y = x)
  def rotateRight(about: Point[N]): Point[N] = (this - about).rotateRight + about
  def rotateLeft: Point[N] = Point(x = y, y = -x)
  def rotateLeft(about: Point[N]): Point[N] = (this - about).rotateLeft + about

  def +(rhs: Point[N]): Point[N] = Point(x + rhs.x, y + rhs.y)
  def +(direction: Direction): Point[N] = move(direction)
  def -(rhs: Point[N]): Point[N] = Point(x - rhs.x, y - rhs.y)
  def -(direction: Direction): Point[N] = move(direction.turnAround)
  def *(n: N): Point[N] = Point(x * n, y * n)
  def unary_- : Point[N] = Point(-x, -y)

  /** Returns the 2d cross product. It is positive when `rhs` turns clockwise from this vector, negative when it
    * turns counterclockwise, and `0` when the two are collinear.
    * @param rhs the other vector
    * @return the 2d cross product
    */
  def cross(rhs: Point[N]): N = x * rhs.y - y * rhs.x

  /** Reduces this vector to the smallest integer vector in the same direction.
    * @return the reduced vector
    */
  def reduce: Point[N] =
    if x == `0` then Point(`0`, y.sign)
    else if y == `0` then Point(x.sign, `0`)
    else
      val gcd = x.gcd(y)
      val reduced = Point(x / gcd, y / gcd)
      if gcd < `0` then -reduced else reduced

  def directionTo(rhs: Point[N]): Option[Direction] =
    val Point(dx, dy) = rhs - this
    if dx == `0` && dy < `0` then Some(Direction.Up)
    else if dx == `0` && dy > `0` then Some(Direction.Down)
    else if dx < `0` && dy == `0` then Some(Direction.Left)
    else if dx > `0` && dy == `0` then Some(Direction.Right)
    else None

  override def equals(that: Any): Boolean = that match
    // specialize: [Int]
    // case that: IntPoint => x == that.x && y == that.y
    // specialize: [Long]
    // case that: LongPoint => x == that.x && y == that.y
    // specialize: end
    case that: PointOps[?] => x == that.x && y == that.y
    case _ => false

  override def hashCode: Int =
    // specialize: [Int]
    // x * 0x9e3779b9 + y
    // specialize: [Long]
    // scala.runtime.Statics.longHash(x) * 0x9e3779b9 + scala.runtime.Statics.longHash(y)
    // specialize: end
    x.## * 0x9e3779b9 + y.## // specialize: template
