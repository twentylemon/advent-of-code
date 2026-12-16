package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

object GenericPoint:
  given [N: Integral]: Conversion[(N, N), GenericPoint[N]] = (coord: (N, N)) => GenericPoint(x = coord._1, y = coord._2)

  given [N: Integral]: Ordering[GenericPoint[N]] = Ordering.by[GenericPoint[N], N](_.x).orElseBy(_.y)

  def origin[N: Integral]: GenericPoint[N] = GenericPoint(`0`, `0`)
  def unitUp[N: Integral]: GenericPoint[N] = origin[N].up
  def unitDown[N: Integral]: GenericPoint[N] = origin[N].down
  def unitLeft[N: Integral]: GenericPoint[N] = origin[N].left
  def unitRight[N: Integral]: GenericPoint[N] = origin[N].right

  extension [N: Integral](vertices: Seq[GenericPoint[N]])
    /** Computes the area of a polygon using the shoelace formula.
      * @return the area of the polygon
      */
    def shoelaceArea: N = (vertices.iterator ++ vertices.headOption).sliding2.map(_ `cross` _).sum.abs / fromInt[N](2)

/** A 2d coordinate (or vector) with any integral values. More typical to use [[Coord]],
  * but sometimes you need a `Long`.
  * @param x the x coordinate
  * @param y the y coordinate
  */
case class GenericPoint[N: Integral](x: N, y: N):
  def row: N = y
  def col: N = x

  def up: GenericPoint[N] = shiftUp(`1`)
  def down: GenericPoint[N] = shiftDown(`1`)
  def left: GenericPoint[N] = shiftLeft(`1`)
  def right: GenericPoint[N] = shiftRight(`1`)
  def move(direction: Direction): GenericPoint[N] = shift(direction, `1`)

  def shiftUp(n: N): GenericPoint[N] = copy(y = y - n)
  def shiftDown(n: N): GenericPoint[N] = copy(y = y + n)
  def shiftLeft(n: N): GenericPoint[N] = copy(x = x - n)
  def shiftRight(n: N): GenericPoint[N] = copy(x = x + n)
  def shift(direction: Direction, n: N): GenericPoint[N] = direction match
    case Direction.Up => shiftUp(n)
    case Direction.Down => shiftDown(n)
    case Direction.Left => shiftLeft(n)
    case Direction.Right => shiftRight(n)

  def walk(step: GenericPoint[N]): Iterator[GenericPoint[N]] = Iterator.iterate(this)(_ + step)
  def walk(direction: Direction): Iterator[GenericPoint[N]] = Iterator.iterate(this)(_.move(direction))

  def adjacent: Seq[GenericPoint[N]] = Seq(up, down, left, right)
  def surrounding: Seq[GenericPoint[N]] = Seq(up, down, left, right, up.left, up.right, down.left, down.right)

  def manhattan(rhs: GenericPoint[N]): N = (x - rhs.x).abs + (y - rhs.y).abs
  def chessboard(rhs: GenericPoint[N]): N = (x - rhs.x).abs max (y - rhs.y).abs
  def euclidean(rhs: GenericPoint[N]): N =
    val (dx, dy) = (x - rhs.x, y - rhs.y)
    dx * dx + dy * dy

  /** Returns an iterator of all points within `distance` of this point using the given metric.
    * This checks all points in a square around the point, assuming that for each row, the metric
    * is symmetric in `dx` and grows with `|dx|` (eg manhattan, chessboard, squared euclidean).
    * @param distance the maximum distance, inclusive
    * @param metric the distance function to use
    * @return iterator of all points within `distance` of this point, including the point itself
    */
  def within(distance: N, metric: (GenericPoint[N], GenericPoint[N]) => N): Iterator[GenericPoint[N]] =
    for
      dy <- GenericInterval(-distance, distance).iterator
      max = GenericInterval(`0`, distance).reverseIterator
        .find(dx => metric(this, GenericPoint(x + dx, y + dy)) <= distance)
        .getOrElse(`-1`)
      dx <- GenericInterval(-max, max).iterator
    yield GenericPoint(x + dx, y + dy)

  def xInterval(rhs: GenericPoint[N]): GenericInterval[N] = GenericInterval(x min rhs.x, x max rhs.x)
  def yInterval(rhs: GenericPoint[N]): GenericInterval[N] = GenericInterval(y min rhs.y, y max rhs.y)
  def bounding(rhs: GenericPoint[N]): GenericRect[N] = GenericRect(xRange = xInterval(rhs), yRange = yInterval(rhs))

  def flip: GenericPoint[N] = GenericPoint(x = y, y = x)

  def rotateRight: GenericPoint[N] = GenericPoint(x = -y, y = x)
  def rotateRight(about: GenericPoint[N]): GenericPoint[N] = (this - about).rotateRight + about
  def rotateLeft: GenericPoint[N] = GenericPoint(x = y, y = -x)
  def rotateLeft(about: GenericPoint[N]): GenericPoint[N] = (this - about).rotateLeft + about

  def +(rhs: GenericPoint[N]): GenericPoint[N] = GenericPoint(x + rhs.x, y + rhs.y)
  def +(direction: Direction): GenericPoint[N] = move(direction)
  def -(rhs: GenericPoint[N]): GenericPoint[N] = GenericPoint(x - rhs.x, y - rhs.y)
  def -(direction: Direction): GenericPoint[N] = move(direction.turnAround)
  def *(n: N): GenericPoint[N] = GenericPoint(x * n, y * n)
  def unary_- : GenericPoint[N] = GenericPoint(-x, -y)

  /** Returns the 2d cross product. It is positive when `rhs` turns clockwise from this vector, negative when it
    * turns counterclockwise, and `0` when the two are collinear.
    * @param rhs the other vector
    * @return the 2d cross product
    */
  def cross(rhs: GenericPoint[N]): N = x * rhs.y - y * rhs.x

  /** Reduces this vector to the smallest integer vector in the same direction.
    * @return the reduced vector
    */
  def reduce: GenericPoint[N] =
    if x == `0` then GenericPoint(`0`, y.sign)
    else if y == `0` then GenericPoint(x.sign, `0`)
    else
      val gcd = x.gcd(y)
      val reduced = GenericPoint(x / gcd, y / gcd)
      if gcd < `0` then -reduced else reduced

  def directionTo(rhs: GenericPoint[N]): Option[Direction] =
    val GenericPoint(dx, dy) = rhs - this
    if dx == `0` && dy < `0` then Some(Direction.Up)
    else if dx == `0` && dy > `0` then Some(Direction.Down)
    else if dx < `0` && dy == `0` then Some(Direction.Left)
    else if dx > `0` && dy == `0` then Some(Direction.Right)
    else None

  override def hashCode: Int = x.## * 0x9e3779b9 + y.##
