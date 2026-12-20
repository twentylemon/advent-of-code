package org.lemon.advent.lib.geometry

import org.lemon.advent.*
import org.lemon.advent.lib.*

import org.scalacheck.*
import org.scalacheck.Prop.*

import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

abstract class Point3Test[N](using num: Num[N]) extends UnitTest:
  import num.given

  test("apply builds the copy for the type") {
    check((x: N, y: N, z: N) => Point3(x, y, z).getClass.getSimpleName == s"${num.copy}Point3")
  }

  test("origin builds the copy for the type") {
    Point3.origin[N].getClass.getSimpleName shouldBe s"${num.copy}Point3"
  }

  test("a tuple converts to the copy for the type") {
    check((x: N, y: N, z: N) =>
      val point: Point3[N] = (x, y, z)
      point == Point3(x, y, z) && point.getClass.getSimpleName == s"${num.copy}Point3"
    )
  }

  test("to builds the copy for the type") {
    check((x: Int, y: Int, z: Int) => Point3(x, y, z).to[N].getClass.getSimpleName == s"${num.copy}Point3")
  }

  test("ordering matches tuple ordering") {
    check((points: List[Point3[N]]) =>
      points.sorted.map(p => (p.x, p.y, p.z)) == points.map(p => (p.x, p.y, p.z)).sorted
    )
  }

  test("+ and - are opposites") {
    check((a: Point3[N], b: Point3[N]) => a + b - b == a)
  }

  test("unary - is * -1") {
    check((a: Point3[N]) => -a == a * `-1`)
  }

  test("left and right are opposites") {
    check((a: Point3[N]) => a.left.right == a)
  }

  test("shiftLeft(n) and shiftRight(n) are opposites") {
    check((a: Point3[N], n: N) => a.shiftLeft(n).shiftRight(n) == a)
  }

  test("up and down are opposites") {
    check((a: Point3[N]) => a.up.down == a)
  }

  test("shiftUp(n) and shiftDown(n) are opposites") {
    check((a: Point3[N], n: N) => a.shiftUp(n).shiftDown(n) == a)
  }

  test("in and out are opposites") {
    check((a: Point3[N]) => a.in.out == a)
  }

  test("shiftIn(n) and shiftOut(n) are opposites") {
    check((a: Point3[N], n: N) => a.shiftIn(n).shiftOut(n) == a)
  }

  test("+ unitUp is up") {
    check((a: Point3[N]) => a + Point3.unitUp == a.up)
  }

  test("+ unitDown is down") {
    check((a: Point3[N]) => a + Point3.unitDown == a.down)
  }

  test("+ unitLeft is left") {
    check((a: Point3[N]) => a + Point3.unitLeft == a.left)
  }

  test("+ unitRight is right") {
    check((a: Point3[N]) => a + Point3.unitRight == a.right)
  }

  test("+ unitIn is in") {
    check((a: Point3[N]) => a + Point3.unitIn == a.in)
  }

  test("+ unitOut is out") {
    check((a: Point3[N]) => a + Point3.unitOut == a.out)
  }

  test("- unitUp is down") {
    check((a: Point3[N]) => a - Point3.unitUp == a.down)
  }

  test("- unitDown is up") {
    check((a: Point3[N]) => a - Point3.unitDown == a.up)
  }

  test("- unitLeft is right") {
    check((a: Point3[N]) => a - Point3.unitLeft == a.right)
  }

  test("- unitRight is left") {
    check((a: Point3[N]) => a - Point3.unitRight == a.left)
  }

  test("- unitIn is out") {
    check((a: Point3[N]) => a - Point3.unitIn == a.out)
  }

  test("- unitOut is in") {
    check((a: Point3[N]) => a - Point3.unitOut == a.in)
  }

  test("move(orientation) is + facing") {
    check((a: Point3[N], o: Orientation) => a.move(o) == a + o.facing.to[N])
  }

  test("shift(orientation, n) is + facing * n") {
    check((a: Point3[N], o: Orientation, n: N) => a.shift(o, n) == a + o.facing.to[N] * n)
  }

  test("+ orientation is move(orientation)") {
    check((a: Point3[N], o: Orientation) => a + o == a.move(o))
  }

  test("- orientation is move(orientation.turnAround)") {
    check((a: Point3[N], o: Orientation) => a - o == a.move(o.turnAround))
  }

  test("adjacent has 6 distinct points") {
    check((a: Point3[N]) => a.adjacent.distinct.size == 6)
  }

  test("adjacent points are at manhattan distance 1") {
    check((a: Point3[N]) => a.adjacent.forall(_.manhattan(a) == `1`))
  }

  test("surrounding has 26 distinct points") {
    check((a: Point3[N]) => a.surrounding.distinct.size == 26)
  }

  test("surrounding points are at chessboard distance 1") {
    check((a: Point3[N]) => a.surrounding.forall(_.chessboard(a) == `1`))
  }

  test("surrounding contains adjacent") {
    check((a: Point3[N]) => a.adjacent.forall(a.surrounding.contains))
  }

  test("manhattan is symmetric") {
    check((a: Point3[N], b: Point3[N]) => a.manhattan(b) == b.manhattan(a))
  }

  test("manhattan obeys the triangle inequality") {
    check((a: Point3[N], b: Point3[N], c: Point3[N]) =>
      val (p, q, r) = (a.to[BigInt], b.to[BigInt], c.to[BigInt])
      p.manhattan(r) <= p.manhattan(q) + q.manhattan(r)
    )
  }

  test("chessboard is at most manhattan") {
    check((a: Point3[N], b: Point3[N]) =>
      val (p, q) = (a.to[BigInt], b.to[BigInt])
      p.chessboard(q) <= p.manhattan(q)
    )
  }

  test("euclidean is the dot product of the difference") {
    check((a: Point3[N], b: Point3[N]) => a.euclidean(b) == (a - b).dot(a - b))
  }

  test("bounding box defines opposing corners") {
    check((a: Point3[N], b: Point3[N]) =>
      val cuboid = a.bounding(b)
      Seq(
        Set(cuboid.topLeftFront, cuboid.bottomRightBack),
        Set(cuboid.topRightFront, cuboid.bottomLeftBack),
        Set(cuboid.bottomLeftFront, cuboid.topRightBack),
        Set(cuboid.bottomRightFront, cuboid.topLeftBack),
      ).contains(Set(a, b))
    )
  }

  test("dot is symmetric") {
    check((a: Point3[N], b: Point3[N]) => a.dot(b) == b.dot(a))
  }

  test("cross is orthogonal to both vectors") {
    check((a: Point3[N], b: Point3[N]) =>
      val cross = a.cross(b)
      cross.dot(a) == `0` && cross.dot(b) == `0`
    )
  }

  test("cross is antisymmetric") {
    check((a: Point3[N], b: Point3[N]) => a.cross(b) == -b.cross(a))
  }

  test("cross follows the right hand rule") {
    Point3.unitRight[N].cross(Point3.unitDown) shouldBe Point3.unitIn[N]
    Point3.unitDown[N].cross(Point3.unitIn) shouldBe Point3.unitRight[N]
    Point3.unitIn[N].cross(Point3.unitRight) shouldBe Point3.unitDown[N]
  }

  test("reduce is idempotent") {
    check((a: Point3[N]) => a.reduce.reduce == a.reduce)
  }

  test("reduce keeps the direction") {
    check((a: Point3[N]) =>
      val reduced = a.reduce
      reduced.cross(a) == Point3.origin &&
      reduced.x.sign == a.x.sign && reduced.y.sign == a.y.sign && reduced.z.sign == a.z.sign
    )
  }

  test("reduce leaves coprime components") {
    check((a: Point3[N]) => a != Point3.origin ==> (a.reduce.x.gcd(a.reduce.y).gcd(a.reduce.z) == `1`))
  }

  test("reduce of the origin is the origin") {
    Point3.origin[N].reduce shouldBe Point3.origin[N]
  }

  test("reduce of axis aligned vectors are unit vectors") {
    check((n: N) =>
      (n != `0` && n != num.min) ==>
        Seq(Point3.unitRight[N], Point3.unitDown[N], Point3.unitIn[N]).forall(unit =>
          (unit * n).reduce == unit * n.sign
        )
    )
  }

  test("projections send the dropped axis to the origin") {
    check((n: N) =>
      (Point3.unitIn[N] * n).xy == Point.origin &&
        (Point3.unitDown[N] * n).xz == Point.origin &&
        (Point3.unitRight[N] * n).yz == Point.origin
    )
  }

  test("projections are linear") {
    val projections = Gen.oneOf[Point3[N] => Point[N]](_.xy, _.xz, _.yz)
    check(forAll(Arbitrary.arbitrary[Point3[N]], Arbitrary.arbitrary[Point3[N]], projections) {
      (a, b, project) => project(a + b) == project(a) + project(b)
    })
  }

  test("the cross products of the projections are the components of the cross product") {
    check((a: Point3[N], b: Point3[N]) =>
      val cross = a.cross(b)
      a.yz.cross(b.yz) == cross.x && a.xz.cross(b.xz) == -cross.y && a.xy.cross(b.xy) == cross.z
    )
  }

  test("to the same type is identity") {
    check((a: Point3[N]) => a.to[N] == a)
  }

  test("to[BigInt] and back is identity") {
    check((a: Point3[N]) => a.to[BigInt].to[N] == a)
  }

  test("to[BigInt] preserves coordinates") {
    check((a: Point3[N]) => a.to[BigInt] == Point3(num.toBigInt(a.x), num.toBigInt(a.y), num.toBigInt(a.z)))
  }

  test("points equal across numeric types hash equally") {
    check((x: Int, y: Int, z: Int) =>
      val point = Point3(fromInt(x), fromInt(y), fromInt(z))
      val others = Seq(Point3(x, y, z), Point3(x.toLong, y.toLong, z.toLong), Point3(BigInt(x), BigInt(y), BigInt(z)))
      others.forall(other => point == other && point.## == other.##)
    )
  }

class IntPoint3Test extends Point3Test[Int]
class LongPoint3Test extends Point3Test[Long]
class BigIntPoint3Test extends Point3Test[BigInt]
