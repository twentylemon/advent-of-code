package org.lemon.advent.lib.geometry

import org.lemon.advent.*
import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

import org.scalacheck.*
import org.scalacheck.Prop.*

import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

abstract class PointTest[N](using num: Num[N]) extends UnitTest:
  import num.given

  test("apply builds the copy for the type") {
    check((x: N, y: N) => Point(x, y).getClass.getSimpleName == s"${num.copy}Point")
  }

  test("origin builds the copy for the type") {
    Point.origin[N].getClass.getSimpleName shouldBe s"${num.copy}Point"
  }

  test("a tuple converts to the copy for the type") {
    check((x: N, y: N) =>
      val point: Point[N] = (x, y)
      point == Point(x, y) && point.getClass.getSimpleName == s"${num.copy}Point"
    )
  }

  test("to builds the copy for the type") {
    check((x: Int, y: Int) => Point(x, y).to[N].getClass.getSimpleName == s"${num.copy}Point")
  }

  test("ordering matches tuple ordering") {
    check((points: List[Point[N]]) => points.sorted.map(p => (p.x, p.y)) == points.map(p => (p.x, p.y)).sorted)
  }

  test("left and right are opposites") {
    check((point: Point[N]) => point == point.left.right)
  }

  test("shiftLeft(n) and shiftRight(n) are opposites") {
    check((point: Point[N], n: N) => point == point.shiftLeft(n).shiftRight(n))
  }

  test("up and down are opposites") {
    check((point: Point[N]) => point == point.up.down)
  }

  test("shiftUp(n) and shiftDown(n) are opposites") {
    check((point: Point[N], n: N) => point == point.shiftUp(n).shiftDown(n))
  }

  test("unary - is * -1") {
    check((point: Point[N]) => -point == point * `-1`)
  }

  test("+ unitUp is up") {
    check((point: Point[N]) => point + Point.unitUp == point.up)
  }

  test("+ unitDown is down") {
    check((point: Point[N]) => point + Point.unitDown == point.down)
  }

  test("+ unitLeft is left") {
    check((point: Point[N]) => point + Point.unitLeft == point.left)
  }

  test("+ unitRight is right") {
    check((point: Point[N]) => point + Point.unitRight == point.right)
  }

  test("- unitUp is down") {
    check((point: Point[N]) => point - Point.unitUp == point.down)
  }

  test("- unitDown is up") {
    check((point: Point[N]) => point - Point.unitDown == point.up)
  }

  test("- unitLeft is right") {
    check((point: Point[N]) => point - Point.unitLeft == point.right)
  }

  test("- unitRight is left") {
    check((point: Point[N]) => point - Point.unitRight == point.left)
  }

  test("move(Up) is up") {
    check((point: Point[N]) => point.move(Direction.Up) == point.up)
  }

  test("move(Down) is down") {
    check((point: Point[N]) => point.move(Direction.Down) == point.down)
  }

  test("move(Left) is left") {
    check((point: Point[N]) => point.move(Direction.Left) == point.left)
  }

  test("move(Right) is right") {
    check((point: Point[N]) => point.move(Direction.Right) == point.right)
  }

  test("shift(Up, n) is shiftUp(n)") {
    check((point: Point[N], n: N) => point.shift(Direction.Up, n) == point.shiftUp(n))
  }

  test("shift(Down, n) is shiftDown(n)") {
    check((point: Point[N], n: N) => point.shift(Direction.Down, n) == point.shiftDown(n))
  }

  test("shift(Left, n) is shiftLeft(n)") {
    check((point: Point[N], n: N) => point.shift(Direction.Left, n) == point.shiftLeft(n))
  }

  test("shift(Right, n) is shiftRight(n)") {
    check((point: Point[N], n: N) => point.shift(Direction.Right, n) == point.shiftRight(n))
  }

  test("+ direction is move(direction)") {
    check((point: Point[N], dir: Direction) => point + dir == point.move(dir))
  }

  test("- direction is move(direction.turnAround)") {
    check((point: Point[N], dir: Direction) => point - dir == point.move(dir.turnAround))
  }

  test("walk nth element is shift by n") {
    given Arbitrary[Int] = Arbitrary(Gen.chooseNum(0, 100))
    check((point: Point[N], dir: Direction, n: Int) => point.walk(dir).nth(n) == point.shift(dir, fromInt(n)))
  }

  test("walk(step) first element is self") {
    check((point: Point[N], step: Point[N]) => point.walk(step).next() == point)
  }

  test("walk(step) nth element is point + step * n") {
    given Arbitrary[Int] = Arbitrary(Gen.chooseNum(0, 100))
    check((point: Point[N], step: Point[N], n: Int) => point.walk(step).nth(n) == point + step * fromInt(n))
  }

  test("walk(step) with zero steps is always point") {
    given Arbitrary[Int] = Arbitrary(Gen.chooseNum(0, 100))
    check((point: Point[N], n: Int) => point.walk(Point.origin).nth(n) == point)
  }

  test("left is left direction") {
    check((point: Point[N]) => point.directionTo(point.left) == Some(Direction.Left))
  }

  test("right is right direction") {
    check((point: Point[N]) => point.directionTo(point.right) == Some(Direction.Right))
  }

  test("up is up direction") {
    check((point: Point[N]) => point.directionTo(point.up) == Some(Direction.Up))
  }

  test("down is down direction") {
    check((point: Point[N]) => point.directionTo(point.down) == Some(Direction.Down))
  }

  test("direction to self is None") {
    check((point: Point[N]) => point.directionTo(point) == None)
  }

  test("direction off line is None") {
    check((point: Point[N]) => point.directionTo(point.up.left) == None)
  }

  test("adjacent has 4 distinct points") {
    check((point: Point[N]) => point.adjacent.distinct.size == 4)
  }

  test("surrounding has 8 distinct points") {
    check((point: Point[N]) => point.surrounding.distinct.size == 8)
  }

  test("manhattan distance of adjacent is 1") {
    check((point: Point[N]) => point.adjacent.forall(_.manhattan(point) == `1`))
  }

  test("manhattan distance of diagonal is 2") {
    check((point: Point[N]) =>
      Seq(point.up.left, point.up.right, point.down.left, point.down.right).forall(_.manhattan(point) == fromInt(2))
    )
  }

  test("manhattan is symmetric") {
    check((p1: Point[N], p2: Point[N]) => p1.manhattan(p2) == p2.manhattan(p1))
  }

  test("manhattan obeys the triangle inequality") {
    check((a: Point[N], b: Point[N], c: Point[N]) =>
      val (p, q, r) = (a.to[BigInt], b.to[BigInt], c.to[BigInt])
      p.manhattan(r) <= p.manhattan(q) + q.manhattan(r)
    )
  }

  test("chessboard is at most manhattan") {
    check((a: Point[N], b: Point[N]) =>
      val (p, q) = (a.to[BigInt], b.to[BigInt])
      p.chessboard(q) <= p.manhattan(q)
    )
  }

  test("chessboard distance to self is 0") {
    check((point: Point[N]) => point.chessboard(point) == `0`)
  }

  test("chessboard distance of surrounding is 1") {
    check((point: Point[N]) => point.surrounding.forall(_.chessboard(point) == `1`))
  }

  test("chessboard is symmetric") {
    check((p1: Point[N], p2: Point[N]) => p1.chessboard(p2) == p2.chessboard(p1))
  }

  test("euclidean distance to self is 0") {
    check((point: Point[N]) => point.euclidean(point) == `0`)
  }

  test("euclidean distance of adjacent is 1") {
    check((point: Point[N]) => point.adjacent.forall(_.euclidean(point) == `1`))
  }

  test("euclidean distance of diagonal is 2") {
    check((point: Point[N]) =>
      Seq(point.up.left, point.up.right, point.down.left, point.down.right).forall(_.euclidean(point) == fromInt(2))
    )
  }

  test("euclidean is symmetric") {
    check((p1: Point[N], p2: Point[N]) => p1.euclidean(p2) == p2.euclidean(p1))
  }

  test("surrounding contains all adjacent") {
    check((point: Point[N]) => point.adjacent.toSet.subsetOf(point.surrounding.toSet))
  }

  test("bounding box defines opposing corners") {
    check((p1: Point[N], p2: Point[N]) =>
      val rect = p1.bounding(p2)
      val points = Set(p1, p2)
      points == Set(rect.topLeft, rect.bottomRight) || points == Set(rect.topRight, rect.bottomLeft)
    )
  }

  test("within distance 0 is just the point") {
    given Arbitrary[(Point[N], Point[N]) => N] = Arbitrary(Gen.oneOf(
      Gen.const((a: Point[N], b: Point[N]) => a.manhattan(b)),
      Gen.const((a: Point[N], b: Point[N]) => a.chessboard(b))
    ))
    check((point: Point[N], metric: (Point[N], Point[N]) => N) => point.within(`0`, metric).toSeq == Seq(point))
  }

  test("within contains the point") {
    given Arbitrary[Int] = Arbitrary(Gen.chooseNum(0, 10))
    given Arbitrary[(Point[N], Point[N]) => N] = Arbitrary(Gen.oneOf(
      Gen.const((a: Point[N], b: Point[N]) => a.manhattan(b)),
      Gen.const((a: Point[N], b: Point[N]) => a.chessboard(b))
    ))
    check((point: Point[N], d: Int, metric: (Point[N], Point[N]) => N) =>
      point.within(fromInt(d), metric).contains(point)
    )
  }

  test("within distance d has correct bounds") {
    given Arbitrary[Int] = Arbitrary(Gen.chooseNum(1, 10))
    given Arbitrary[(Point[N], Point[N]) => N] = Arbitrary(Gen.oneOf(
      Gen.const((a: Point[N], b: Point[N]) => a.manhattan(b)),
      Gen.const((a: Point[N], b: Point[N]) => a.chessboard(b))
    ))
    check((point: Point[N], d: Int, metric: (Point[N], Point[N]) => N) =>
      point.within(fromInt(d), metric).forall(p => metric(point, p) <= fromInt(d))
    )
  }

  test("within is every point in the surrounding square that is within distance") {
    val metrics = Map[String, (Point[N], Point[N]) => N](
      "manhattan" -> (_ `manhattan` _),
      "chessboard" -> (_ `chessboard` _),
      "euclidean" -> (_ `euclidean` _),
    )
    val gen =
      for
        point <- Gen.resultOf((x: Byte, y: Byte) => Point(fromInt(x), fromInt(y)))
        d <- Gen.chooseNum(0, 10)
        metric <- Gen.oneOf(metrics.keys)
      yield (point, fromInt(d), metric)

    check(forAll(gen) { (point: Point[N], d: N, name: String) =>
      val metric = metrics(name)
      val square = Rect(Interval(point.x - d, point.x + d), Interval(point.y - d, point.y + d))
      val within = point.within(d, metric).toSeq
      within.distinct == within && within.toSet == square.filter(metric(point, _) <= d).toSet
    })
  }

  test("flip twice is identity") {
    check((point: Point[N]) => point.flip.flip == point)
  }

  for
    (src, dest) <- Seq((Direction.Up, Direction.Left), (Direction.Down, Direction.Right))
  do
    test(s"flip mirrors $src and $dest") {
      src.unitVector.to[N].flip shouldBe dest.unitVector.to[N]
      dest.unitVector.to[N].flip shouldBe src.unitVector.to[N]
    }

  test("rotateRight four times is identity") {
    check((point: Point[N]) => point.rotateRight.rotateRight.rotateRight.rotateRight == point)
  }

  test("rotateLeft four times is identity") {
    check((point: Point[N]) => point.rotateLeft.rotateLeft.rotateLeft.rotateLeft == point)
  }

  test("rotateRight three times is rotateLeft") {
    check((point: Point[N]) => point.rotateRight.rotateRight.rotateRight == point.rotateLeft)
  }

  test("rotateLeft three times is rotateRight") {
    check((point: Point[N]) => point.rotateLeft.rotateLeft.rotateLeft == point.rotateRight)
  }

  test("rotateRight and rotateLeft are inverses") {
    check((point: Point[N]) => point.rotateRight.rotateLeft == point)
  }

  test("rotateRight turns right") {
    check((dir: Direction) => dir.unitVector.to[N].rotateRight == dir.turnRight.unitVector.to[N])
  }

  test("rotateLeft turns left") {
    check((dir: Direction) => dir.unitVector.to[N].rotateLeft == dir.turnLeft.unitVector.to[N])
  }

  test("rotateRight around center four times is identity") {
    check((point: Point[N], about: Point[N]) =>
      point.rotateRight(about).rotateRight(about).rotateRight(about).rotateRight(about) == point
    )
  }

  test("rotateRight around origin is same as rotateRight") {
    check((point: Point[N]) => point.rotateRight(Point.origin) == point.rotateRight)
  }

  test("rotateLeft around center four times is identity") {
    check((point: Point[N], about: Point[N]) =>
      point.rotateLeft(about).rotateLeft(about).rotateLeft(about).rotateLeft(about) == point
    )
  }

  test("rotateLeft around origin is same as rotateLeft") {
    check((point: Point[N]) => point.rotateLeft(Point.origin) == point.rotateLeft)
  }

  test("rotateRight around center three times is rotateLeft around center") {
    check((point: Point[N], about: Point[N]) =>
      point.rotateRight(about).rotateRight(about).rotateRight(about) == point.rotateLeft(about)
    )
  }

  test("rotateLeft around center three times is rotateRight around center") {
    check((point: Point[N], about: Point[N]) =>
      point.rotateLeft(about).rotateLeft(about).rotateLeft(about) == point.rotateRight(about)
    )
  }

  test("cross is antisymmetric") {
    check((lhs: Point[N], rhs: Point[N]) => lhs.cross(rhs) == -rhs.cross(lhs))
  }

  test("cross with itself is zero") {
    check((point: Point[N]) => point.cross(point) == `0`)
  }

  test("cross with a scaled copy is zero") {
    check((point: Point[N], n: N) => point.cross(point * n) == `0`)
  }

  test("cross with the rotateRight is positive") {
    check((point: Point[N]) =>
      val p = point.to[BigInt]
      point != Point.origin ==> (p.cross(p.rotateRight) > 0)
    )
  }

  test("cross with the rotateLeft is negative") {
    check((point: Point[N]) =>
      val p = point.to[BigInt]
      point != Point.origin ==> (p.cross(p.rotateLeft) < 0)
    )
  }

  test("cross with the turnRight is 1") {
    check((dir: Direction) => dir.unitVector.to[N].cross(dir.turnRight.unitVector.to[N]) == `1`)
  }

  test("cross with the turnLeft is -1") {
    check((dir: Direction) => dir.unitVector.to[N].cross(dir.turnLeft.unitVector.to[N]) == `-1`)
  }

  test("reduce is idempotent") {
    check((point: Point[N]) => point.reduce.reduce == point.reduce)
  }

  test("reduce keeps the direction") {
    check((point: Point[N]) =>
      val reduced = point.reduce
      reduced.cross(point) == `0` && reduced.x.sign == point.x.sign && reduced.y.sign == point.y.sign
    )
  }

  test("reduce leaves coprime components") {
    check((point: Point[N]) => point != Point.origin ==> (point.reduce.x.gcd(point.reduce.y) == `1`))
  }

  test("reduce scales back to the original") {
    check((point: Point[N]) => point != Point.origin ==> (point.reduce * point.x.gcd(point.y) == point))
  }

  test("reduce of the origin is the origin") {
    Point.origin[N].reduce shouldBe Point.origin[N]
  }

  test("reduce of axis aligned vectors are unit vectors") {
    check((dir: Direction, n: N) =>
      (n != `0` && n != num.min) ==> ((dir.unitVector.to[N] * n).reduce == dir.unitVector.to[N] * n.sign)
    )
  }

  test("to the same type is identity") {
    check((point: Point[N]) => point.to[N] == point)
  }

  test("to[BigInt] and back is identity") {
    check((point: Point[N]) => point.to[BigInt].to[N] == point)
  }

  test("to[BigInt] preserves coordinates") {
    check((point: Point[N]) => point.to[BigInt] == Point(num.toBigInt(point.x), num.toBigInt(point.y)))
  }

  test("points equal across numeric types hash equally") {
    check((x: Int, y: Int) =>
      val point = Point(fromInt(x), fromInt(y))
      val others = Seq(Point(x, y), Point(x.toLong, y.toLong), Point(BigInt(x), BigInt(y)))
      others.forall(other => point == other && point.## == other.##)
    )
  }

class IntPointTest extends PointTest[Int]
class LongPointTest extends PointTest[Long]
class BigIntPointTest extends PointTest[BigInt]
