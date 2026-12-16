package org.lemon.advent.lib.geometry

import org.lemon.advent.lib.*

import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

object GenericPoint3:
  given [N: Integral]: Conversion[(N, N, N), GenericPoint3[N]] =
    (coord: (N, N, N)) => GenericPoint3(x = coord._1, y = coord._2, z = coord._3)

  given [N: Integral]: Ordering[GenericPoint3[N]] = Ordering.by[GenericPoint3[N], N](_.x).orElseBy(_.y).orElseBy(_.z)

  def origin[N: Integral]: GenericPoint3[N] = GenericPoint3(`0`, `0`, `0`)
  def unitUp[N: Integral]: GenericPoint3[N] = origin[N].up
  def unitDown[N: Integral]: GenericPoint3[N] = origin[N].down
  def unitLeft[N: Integral]: GenericPoint3[N] = origin[N].left
  def unitRight[N: Integral]: GenericPoint3[N] = origin[N].right
  def unitIn[N: Integral]: GenericPoint3[N] = origin[N].in
  def unitOut[N: Integral]: GenericPoint3[N] = origin[N].out

/** A 3d coordinate (or vector) with any integral values.
  * @param x the x coordinate
  * @param y the y coordinate
  * @param z the z coordinate
  */
case class GenericPoint3[N: Integral](x: N, y: N, z: N):
  def up: GenericPoint3[N] = shiftUp(`1`)
  def down: GenericPoint3[N] = shiftDown(`1`)
  def left: GenericPoint3[N] = shiftLeft(`1`)
  def right: GenericPoint3[N] = shiftRight(`1`)
  def in: GenericPoint3[N] = shiftIn(`1`)
  def out: GenericPoint3[N] = shiftOut(`1`)
  def move(orientation: Orientation): GenericPoint3[N] = shift(orientation, `1`)

  def shiftUp(n: N): GenericPoint3[N] = copy(y = y - n)
  def shiftDown(n: N): GenericPoint3[N] = copy(y = y + n)
  def shiftLeft(n: N): GenericPoint3[N] = copy(x = x - n)
  def shiftRight(n: N): GenericPoint3[N] = copy(x = x + n)
  def shiftIn(n: N): GenericPoint3[N] = copy(z = z + n)
  def shiftOut(n: N): GenericPoint3[N] = copy(z = z - n)
  def shift(orientation: Orientation, n: N): GenericPoint3[N] = orientation.facing.runtimeChecked match
    case Point3(0, -1, 0) => shiftUp(n)
    case Point3(0, 1, 0) => shiftDown(n)
    case Point3(-1, 0, 0) => shiftLeft(n)
    case Point3(1, 0, 0) => shiftRight(n)
    case Point3(0, 0, 1) => shiftIn(n)
    case Point3(0, 0, -1) => shiftOut(n)

  def adjacent: Seq[GenericPoint3[N]] = Seq(up, down, left, right, in, out)
  def surrounding: Seq[GenericPoint3[N]] =
    for
      vertical <- Seq(this, up, down)
      horizontal <- Seq(vertical, vertical.left, vertical.right)
      point <- Seq(horizontal, horizontal.in, horizontal.out)
      if point != this
    yield point

  def manhattan(rhs: GenericPoint3[N]): N = (x - rhs.x).abs + (y - rhs.y).abs + (z - rhs.z).abs
  def chessboard(rhs: GenericPoint3[N]): N = (x - rhs.x).abs max (y - rhs.y).abs max (z - rhs.z).abs
  def euclidean(rhs: GenericPoint3[N]): N =
    val (dx, dy, dz) = (x - rhs.x, y - rhs.y, z - rhs.z)
    dx * dx + dy * dy + dz * dz

  def xInterval(rhs: GenericPoint3[N]): GenericInterval[N] = GenericInterval(x min rhs.x, x max rhs.x)
  def yInterval(rhs: GenericPoint3[N]): GenericInterval[N] = GenericInterval(y min rhs.y, y max rhs.y)
  def zInterval(rhs: GenericPoint3[N]): GenericInterval[N] = GenericInterval(z min rhs.z, z max rhs.z)
  def bounding(rhs: GenericPoint3[N]): GenericCuboid[N] =
    GenericCuboid(xRange = xInterval(rhs), yRange = yInterval(rhs), zRange = zInterval(rhs))

  def +(rhs: GenericPoint3[N]): GenericPoint3[N] = GenericPoint3(x + rhs.x, y + rhs.y, z + rhs.z)
  def +(orientation: Orientation): GenericPoint3[N] = move(orientation)
  def -(rhs: GenericPoint3[N]): GenericPoint3[N] = GenericPoint3(x - rhs.x, y - rhs.y, z - rhs.z)
  def -(orientation: Orientation): GenericPoint3[N] = move(orientation.turnAround)
  def *(n: N): GenericPoint3[N] = GenericPoint3(x * n, y * n, z * n)
  def unary_- : GenericPoint3[N] = GenericPoint3(-x, -y, -z)

  def dot(rhs: GenericPoint3[N]): N = x * rhs.x + y * rhs.y + z * rhs.z
  def cross(rhs: GenericPoint3[N]): GenericPoint3[N] =
    GenericPoint3(y * rhs.z - z * rhs.y, z * rhs.x - x * rhs.z, x * rhs.y - y * rhs.x)

  /** Reduces this vector to the smallest integer vector in the same direction.
    * @return the reduced vector
    */
  def reduce: GenericPoint3[N] =
    val gcd = x.gcd(y).gcd(z)
    if gcd == `0` then this
    else
      val reduced = GenericPoint3(x / gcd, y / gcd, z / gcd)
      if gcd < `0` then -reduced else reduced

  def xy: GenericPoint[N] = GenericPoint(x, y)
  def xz: GenericPoint[N] = GenericPoint(x, z)
  def yz: GenericPoint[N] = GenericPoint(y, z)

  override def hashCode: Int = (x.## * 0x9e3779b9 + y.##) * 0x9e3779b9 + z.##
