package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

object Point:
  given Conversion[(Int, Int), Point] = (coord: (Int, Int)) => Point(x = coord._1, y = coord._2)
  given Conversion[(Long, Long), Point] = (coord: (Long, Long)) => Point(x = coord._1, y = coord._2)

  given Ordering[Point] = Ordering.by[Point, Long](_.x).orElseBy(_.y)

  val origin: Point = Point(0, 0)
  val unitUp: Point = origin.up
  val unitDown: Point = origin.down
  val unitLeft: Point = origin.left
  val unitRight: Point = origin.right

/** A 2d coordinate (or vector).
  * @param x the x coordinate
  * @param y the y coordinate
  */
case class Point(x: Long, y: Long):
  def row: Long = y
  def col: Long = x

  def up: Point = shiftUp(1)
  def down: Point = shiftDown(1)
  def left: Point = shiftLeft(1)
  def right: Point = shiftRight(1)
  def move(direction: Direction): Point = shift(direction, 1)

  def shiftUp(n: Long): Point = copy(y = y - n)
  def shiftDown(n: Long): Point = copy(y = y + n)
  def shiftLeft(n: Long): Point = copy(x = x - n)
  def shiftRight(n: Long): Point = copy(x = x + n)
  def shift(direction: Direction, n: Long): Point = direction match
    case Direction.Up => shiftUp(n)
    case Direction.Down => shiftDown(n)
    case Direction.Left => shiftLeft(n)
    case Direction.Right => shiftRight(n)

  def walk(step: Point): Iterator[Point] = Iterator.iterate(this)(_ + step)
  def walk(direction: Direction): Iterator[Point] = Iterator.iterate(this)(_.move(direction))

  def adjacent: Seq[Point] = Seq(up, down, left, right)
  def surrounding: Seq[Point] = Seq(up, down, left, right, up.left, up.right, down.left, down.right)

  def manhattan(rhs: Point): Long = (x - rhs.x).abs + (y - rhs.y).abs
  def chessboard(rhs: Point): Long = (x - rhs.x).abs max (y - rhs.y).abs
  def euclidean(rhs: Point): Long =
    val (dx, dy) = (x - rhs.x, y - rhs.y)
    dx * dx + dy * dy

  /** Returns an iterator of all points within `distance` of this point using the given metric.
    * This checks all points in a square around the point, assuming that for each row, the metric
    * is symmetric in `dx` and grows with `|dx|` (eg manhattan, chessboard, squared euclidean).
    * @param distance the maximum distance, inclusive
    * @param metric the distance function to use
    * @return iterator of all points within `distance` of this point, including the point itself
    */
  def within(distance: Long, metric: (Point, Point) => Long): Iterator[Point] =
    for
      dy <- Interval(-distance, distance).iterator
      max = Interval(0L, distance).reverseIterator
        .find(dx => metric(this, Point(x + dx, y + dy)) <= distance)
        .getOrElse(-1L)
      dx <- Interval(-max, max).iterator
    yield Point(x + dx, y + dy)

  def xInterval(rhs: Point): Interval[Long] = Interval(x min rhs.x, x max rhs.x)
  def yInterval(rhs: Point): Interval[Long] = Interval(y min rhs.y, y max rhs.y)
  def bounding(rhs: Point): Rect = Rect(xRange = xInterval(rhs), yRange = yInterval(rhs))

  def flip: Point = Point(x = y, y = x)

  def rotateRight: Point = Point(x = -y, y = x)
  def rotateRight(about: Point): Point = (this - about).rotateRight + about
  def rotateLeft: Point = Point(x = y, y = -x)
  def rotateLeft(about: Point): Point = (this - about).rotateLeft + about

  def +(rhs: Point): Point = Point(x + rhs.x, y + rhs.y)
  def +(direction: Direction): Point = move(direction)
  def -(rhs: Point): Point = Point(x - rhs.x, y - rhs.y)
  def -(direction: Direction): Point = move(direction.turnAround)
  def *(n: Long): Point = Point(x * n, y * n)
  def unary_- : Point = Point(-x, -y)

  /** Returns the 2d cross product. It is positive when `rhs` turns clockwise from this vector, negative when it
    * turns counterclockwise, and `0` when the two are collinear.
    * @param rhs the other vector
    * @return the 2d cross product
    */
  def cross(rhs: Point): Long = x * rhs.y - y * rhs.x

  /** Reduces this vector to the smallest integer vector in the same direction.
    * @return the reduced vector
    */
  def reduce: Point =
    if x == 0 then Point(0, y.sign)
    else if y == 0 then Point(x.sign, 0)
    else
      val gcd = x.gcd(y)
      val reduced = Point(x / gcd, y / gcd)
      if gcd < 0 then -reduced else reduced

  def directionTo(rhs: Point): Option[Direction] =
    val Point(dx, dy) = rhs - this
    if dx == 0 && dy < 0 then Some(Direction.Up)
    else if dx == 0 && dy > 0 then Some(Direction.Down)
    else if dx < 0 && dy == 0 then Some(Direction.Left)
    else if dx > 0 && dy == 0 then Some(Direction.Right)
    else None

  override def hashCode: Int = x.## * 0x9e3779b9 + y.##

extension (vertices: Seq[Point])
  /** Computes the area of a polygon using the shoelace formula.
    * @return the area of the polygon
    */
  def shoelaceArea: Long = (vertices.iterator ++ vertices.headOption).sliding2.map(_ `cross` _).sum.abs / 2
