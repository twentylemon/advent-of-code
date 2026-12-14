package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

object Point3:
  given Conversion[(Int, Int, Int), Point3] =
    (coord: (Int, Int, Int)) => Point3(x = coord._1, y = coord._2, z = coord._3)
  given Conversion[(Long, Long, Long), Point3] =
    (coord: (Long, Long, Long)) => Point3(x = coord._1, y = coord._2, z = coord._3)

  given Ordering[Point3] = Ordering.by[Point3, Long](_.x).orElseBy(_.y).orElseBy(_.z)

  val origin: Point3 = Point3(0, 0, 0)
  val unitUp: Point3 = origin.up
  val unitDown: Point3 = origin.down
  val unitLeft: Point3 = origin.left
  val unitRight: Point3 = origin.right
  val unitIn: Point3 = origin.in
  val unitOut: Point3 = origin.out

/** A 3d coordinate (or vector).
  * @param x the x coordinate
  * @param y the y coordinate
  * @param z the z coordinate
  */
case class Point3(x: Long, y: Long, z: Long):
  def up: Point3 = shiftUp(1)
  def down: Point3 = shiftDown(1)
  def left: Point3 = shiftLeft(1)
  def right: Point3 = shiftRight(1)
  def in: Point3 = shiftIn(1)
  def out: Point3 = shiftOut(1)
  def move(orientation: Orientation): Point3 = shift(orientation, 1)

  def shiftUp(n: Long): Point3 = copy(y = y - n)
  def shiftDown(n: Long): Point3 = copy(y = y + n)
  def shiftLeft(n: Long): Point3 = copy(x = x - n)
  def shiftRight(n: Long): Point3 = copy(x = x + n)
  def shiftIn(n: Long): Point3 = copy(z = z + n)
  def shiftOut(n: Long): Point3 = copy(z = z - n)
  def shift(orientation: Orientation, n: Long): Point3 = orientation.facing.runtimeChecked match
    case Point3(0, -1, 0) => shiftUp(n)
    case Point3(0, 1, 0) => shiftDown(n)
    case Point3(-1, 0, 0) => shiftLeft(n)
    case Point3(1, 0, 0) => shiftRight(n)
    case Point3(0, 0, 1) => shiftIn(n)
    case Point3(0, 0, -1) => shiftOut(n)

  def adjacent: Seq[Point3] = Seq(up, down, left, right, in, out)
  def surrounding: Seq[Point3] =
    for
      vertical <- Seq(this, up, down)
      horizontal <- Seq(vertical, vertical.left, vertical.right)
      point <- Seq(horizontal, horizontal.in, horizontal.out)
      if point != this
    yield point

  def manhattan(rhs: Point3): Long = (x - rhs.x).abs + (y - rhs.y).abs + (z - rhs.z).abs
  def chessboard(rhs: Point3): Long = (x - rhs.x).abs max (y - rhs.y).abs max (z - rhs.z).abs
  def euclidean(rhs: Point3): Long =
    val (dx, dy, dz) = (x - rhs.x, y - rhs.y, z - rhs.z)
    dx * dx + dy * dy + dz * dz

  def xInterval(rhs: Point3): Interval[Long] = Interval(x min rhs.x, x max rhs.x)
  def yInterval(rhs: Point3): Interval[Long] = Interval(y min rhs.y, y max rhs.y)
  def zInterval(rhs: Point3): Interval[Long] = Interval(z min rhs.z, z max rhs.z)
  def bounding(rhs: Point3): Cuboid =
    Cuboid(xRange = xInterval(rhs), yRange = yInterval(rhs), zRange = zInterval(rhs))

  def +(rhs: Point3): Point3 = Point3(x + rhs.x, y + rhs.y, z + rhs.z)
  def +(orientation: Orientation): Point3 = move(orientation)
  def -(rhs: Point3): Point3 = Point3(x - rhs.x, y - rhs.y, z - rhs.z)
  def -(orientation: Orientation): Point3 = move(orientation.turnAround)
  def *(n: Long): Point3 = Point3(x * n, y * n, z * n)
  def unary_- : Point3 = Point3(-x, -y, -z)

  def dot(rhs: Point3): Long = x * rhs.x + y * rhs.y + z * rhs.z
  def cross(rhs: Point3): Point3 = Point3(y * rhs.z - z * rhs.y, z * rhs.x - x * rhs.z, x * rhs.y - y * rhs.x)

  /** Reduces this vector to the smallest integer vector in the same direction.
    * @return the reduced vector
    */
  def reduce: Point3 =
    val gcd = x.gcd(y).gcd(z)
    if gcd == 0 then this
    else
      val reduced = Point3(x / gcd, y / gcd, z / gcd)
      if gcd < 0 then -reduced else reduced

  def xy: Point = Point(x, y)
  def xz: Point = Point(x, z)
  def yz: Point = Point(y, z)

  override def hashCode: Int = (x.## * 0x9e3779b9 + y.##) * 0x9e3779b9 + z.##
