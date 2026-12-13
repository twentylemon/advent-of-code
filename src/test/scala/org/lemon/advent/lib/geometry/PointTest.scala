package org.lemon.advent.lib.geometry

import org.lemon.advent.*
import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*
import org.lemon.advent.lib.geometry.Coord.*

import org.scalacheck.*
import org.scalacheck.Prop.*

import scala.util.Try

class PointTest extends UnitTest:

  test("ordering matches tuple ordering") {
    check((points: List[Coord]) => points.sorted.map(p => (p.x, p.y)) == points.map(p => (p.x, p.y)).sorted)
  }

  test("left and right are opposites") {
    check((coord: Coord) => coord == coord.left.right)
  }

  test("shiftLeft(n) and shiftRight(n) are opposites") {
    check((coord: Coord, n: Int) => coord == coord.shiftLeft(n).shiftRight(n))
  }

  test("up and down are opposites") {
    check((coord: Coord) => coord == coord.up.down)
  }

  test("shiftUp(n) and shiftDown(n) are opposites") {
    check((coord: Coord, n: Int) => coord == coord.shiftUp(n).shiftDown(n))
  }

  test("unary - is * -1") {
    check((coord: Coord) => -coord == coord * -1)
  }

  test("+ unitUp is up") {
    check((coord: Coord) => coord + unitUp == coord.up)
  }

  test("+ unitDown is down") {
    check((coord: Coord) => coord + unitDown == coord.down)
  }

  test("+ unitLeft is left") {
    check((coord: Coord) => coord + unitLeft == coord.left)
  }

  test("+ unitRight is right") {
    check((coord: Coord) => coord + unitRight == coord.right)
  }

  test("- unitUp is down") {
    check((coord: Coord) => coord - unitUp == coord.down)
  }

  test("- unitDown is up") {
    check((coord: Coord) => coord - unitDown == coord.up)
  }

  test("- unitLeft is right") {
    check((coord: Coord) => coord - unitLeft == coord.right)
  }

  test("- unitRight is left") {
    check((coord: Coord) => coord - unitRight == coord.left)
  }

  test("move(Up) is up") {
    check((coord: Coord) => coord.move(Direction.Up) == coord.up)
  }

  test("move(Down) is down") {
    check((coord: Coord) => coord.move(Direction.Down) == coord.down)
  }

  test("move(Left) is left") {
    check((coord: Coord) => coord.move(Direction.Left) == coord.left)
  }

  test("move(Right) is right") {
    check((coord: Coord) => coord.move(Direction.Right) == coord.right)
  }

  test("shift(Up, n) is shiftUp(n)") {
    check((coord: Coord, n: Int) => coord.shift(Direction.Up, n) == coord.shiftUp(n))
  }

  test("shift(Down, n) is shiftDown(n)") {
    check((coord: Coord, n: Int) => coord.shift(Direction.Down, n) == coord.shiftDown(n))
  }

  test("shift(Left, n) is shiftLeft(n)") {
    check((coord: Coord, n: Int) => coord.shift(Direction.Left, n) == coord.shiftLeft(n))
  }

  test("shift(Right, n) is shiftRight(n)") {
    check((coord: Coord, n: Int) => coord.shift(Direction.Right, n) == coord.shiftRight(n))
  }

  test("+ direction is move(direction)") {
    check((coord: Coord, dir: Direction) => coord + dir == coord.move(dir))
  }

  test("- direction is move(direction.turnAround)") {
    check((coord: Coord, dir: Direction) => coord - dir == coord.move(dir.turnAround))
  }

  test("walk nth element is shift by n") {
    given Arbitrary[Int] = Arbitrary(Gen.chooseNum(0, 100))
    check((coord: Coord, dir: Direction, n: Int) => coord.walk(dir).nth(n) == coord.shift(dir, n))
  }

  test("walk(step) first element is self") {
    check((coord: Coord, step: Coord) => coord.walk(step).next() == coord)
  }

  test("walk(step) nth element is coord + step * n") {
    given Arbitrary[Int] = Arbitrary(Gen.chooseNum(0, 100))
    check((coord: Coord, step: Coord, n: Int) => coord.walk(step).nth(n) == coord + step * n)
  }

  test("walk(step) with zero steps is always coord") {
    given Arbitrary[Int] = Arbitrary(Gen.chooseNum(0, 100))
    check((coord: Coord, n: Int) => coord.walk(Coord.origin).nth(n) == coord)
  }

  test("left is left direction") {
    check((coord: Coord) => coord.directionTo(coord.left) == Some(Direction.Left))
  }

  test("right is right direction") {
    check((coord: Coord) => coord.directionTo(coord.right) == Some(Direction.Right))
  }

  test("up is up direction") {
    check((coord: Coord) => coord.directionTo(coord.up) == Some(Direction.Up))
  }

  test("down is down direction") {
    check((coord: Coord) => coord.directionTo(coord.down) == Some(Direction.Down))
  }

  test("direction to self is None") {
    check((coord: Coord) => coord.directionTo(coord) == None)
  }

  test("direction off line is None") {
    check((coord: Coord) => coord.directionTo(coord.up.left) == None)
  }

  test("adjacent has 4 distinct coords") {
    check((coord: Coord) => coord.adjacent.distinct.size == 4)
  }

  test("surrounding has 8 distinct coords") {
    check((coord: Coord) => coord.surrounding.distinct.size == 8)
  }

  test("manhattan distance of adjacent is 1") {
    check((coord: Coord) => coord.adjacent.forall(_.manhattan(coord) == 1))
  }

  test("manhattan distance of diagonal is 2") {
    check((coord: Coord) =>
      Seq(coord.up.left, coord.up.right, coord.down.left, coord.down.right).forall(_.manhattan(coord) == 2)
    )
  }

  test("manhattan is symmetric") {
    check((c1: Coord, c2: Coord) => c1.manhattan(c2) == c2.manhattan(c1))
  }

  test("manhattan obeys the triangle inequality") {
    check((a: Coord, b: Coord, c: Coord) =>
      val (p, q, r) = (a.to[BigInt], b.to[BigInt], c.to[BigInt])
      p.manhattan(r) <= p.manhattan(q) + q.manhattan(r)
    )
  }

  test("chessboard is at most manhattan") {
    check((a: Coord, b: Coord) =>
      val (p, q) = (a.to[BigInt], b.to[BigInt])
      p.chessboard(q) <= p.manhattan(q)
    )
  }

  test("chessboard distance to self is 0") {
    check((coord: Coord) => coord.chessboard(coord) == 0)
  }

  test("chessboard distance of surrounding is 1") {
    check((coord: Coord) => coord.surrounding.forall(_.chessboard(coord) == 1))
  }

  test("chessboard is symmetric") {
    check((c1: Coord, c2: Coord) => c1.chessboard(c2) == c2.chessboard(c1))
  }

  test("euclidean distance to self is 0") {
    check((coord: Coord) => coord.euclidean(coord) == 0)
  }

  test("euclidean distance of adjacent is 1") {
    check((coord: Coord) => coord.adjacent.forall(_.euclidean(coord) == 1))
  }

  test("euclidean distance of diagonal is 2") {
    check((coord: Coord) =>
      Seq(coord.up.left, coord.up.right, coord.down.left, coord.down.right).forall(_.euclidean(coord) == 2)
    )
  }

  test("euclidean is symmetric") {
    check((c1: Coord, c2: Coord) => c1.euclidean(c2) == c2.euclidean(c1))
  }

  test("surrounding contains all adjacent") {
    check((coord: Coord) => coord.adjacent.toSet.subsetOf(coord.surrounding.toSet))
  }

  test("bounding box defines opposing corners") {
    check((c1: Coord, c2: Coord) =>
      val area = c1.bounding(c2)
      val coords = Set(c1, c2)
      coords == Set(area.topLeft, area.bottomRight) || coords == Set(area.topRight, area.bottomLeft)
    )
  }

  test("within distance 0 is just the coord") {
    given Arbitrary[(Coord, Coord) => Int] = Arbitrary(Gen.oneOf(
      Gen.const((a: Coord, b: Coord) => a.manhattan(b)),
      Gen.const((a: Coord, b: Coord) => a.chessboard(b))
    ))
    check((coord: Coord, metric: (Coord, Coord) => Int) => coord.within(0, metric).toSeq == Seq(coord))
  }

  test("within contains the coord") {
    given Arbitrary[Int] = Arbitrary(Gen.chooseNum(0, 10))
    given Arbitrary[(Coord, Coord) => Int] = Arbitrary(Gen.oneOf(
      Gen.const((a: Coord, b: Coord) => a.manhattan(b)),
      Gen.const((a: Coord, b: Coord) => a.chessboard(b))
    ))
    check((coord: Coord, d: Int, metric: (Coord, Coord) => Int) => coord.within(d, metric).contains(coord))
  }

  test("within distance d has correct bounds") {
    given Arbitrary[Int] = Arbitrary(Gen.chooseNum(1, 10))
    given Arbitrary[(Coord, Coord) => Int] = Arbitrary(Gen.oneOf(
      Gen.const((a: Coord, b: Coord) => a.manhattan(b)),
      Gen.const((a: Coord, b: Coord) => a.chessboard(b))
    ))
    check((coord: Coord, d: Int, metric: (Coord, Coord) => Int) =>
      coord.within(d, metric).forall(c => metric(coord, c) <= d)
    )
  }

  test("within is every point in the surrounding square that is within distance") {
    val metrics = Map[String, (Coord, Coord) => Int](
      "manhattan" -> (_ `manhattan` _),
      "chessboard" -> (_ `chessboard` _),
      "euclidean" -> (_ `euclidean` _),
    )
    val gen =
      for
        coord <- Gen.resultOf((x: Byte, y: Byte) => Coord(x, y))
        d <- Gen.chooseNum(0, 10)
        metric <- Gen.oneOf(metrics.keys)
      yield (coord, d, metric)

    check(forAll(gen) { (coord: Coord, d: Int, name: String) =>
      val metric = metrics(name)
      val square = Area(coord.x - d to coord.x + d, coord.y - d to coord.y + d)
      val within = coord.within(d, metric).toSeq
      within.distinct == within && within.toSet == square.filter(metric(coord, _) <= d).toSet
    })
  }

  test("flip twice is identity") {
    check((coord: Coord) => coord.flip.flip == coord)
  }

  for
    (src, dest) <- Seq((Direction.Up, Direction.Left), (Direction.Down, Direction.Right))
  do
    test(s"flip mirrors $src and $dest") {
      src.unitVector.flip shouldBe dest.unitVector
      dest.unitVector.flip shouldBe src.unitVector
    }

  test("rotateRight four times is identity") {
    check((coord: Coord) => coord.rotateRight.rotateRight.rotateRight.rotateRight == coord)
  }

  test("rotateLeft four times is identity") {
    check((coord: Coord) =>
      coord.rotateLeft.rotateLeft.rotateLeft.rotateLeft == coord
    )
  }

  test("rotateRight three times is rotateLeft") {
    check((coord: Coord) => coord.rotateRight.rotateRight.rotateRight == coord.rotateLeft)
  }

  test("rotateLeft three times is rotateRight") {
    check((coord: Coord) => coord.rotateLeft.rotateLeft.rotateLeft == coord.rotateRight)
  }

  test("rotateRight and rotateLeft are inverses") {
    check((coord: Coord) => coord.rotateRight.rotateLeft == coord)
  }

  test("rotateRight turns right") {
    check((dir: Direction) => dir.unitVector.rotateRight == dir.turnRight.unitVector)
  }

  test("rotateLeft turns left") {
    check((dir: Direction) => dir.unitVector.rotateLeft == dir.turnLeft.unitVector)
  }

  test("rotateRight around center four times is identity") {
    check((coord: Coord, about: Coord) =>
      coord.rotateRight(about).rotateRight(about).rotateRight(about).rotateRight(about) == coord
    )
  }

  test("rotateRight around origin is same as rotateRight") {
    check((coord: Coord) => coord.rotateRight(Coord.origin) == coord.rotateRight)
  }

  test("rotateLeft around center four times is identity") {
    check((coord: Coord, about: Coord) =>
      coord.rotateLeft(about).rotateLeft(about).rotateLeft(about).rotateLeft(about) == coord
    )
  }

  test("rotateLeft around origin is same as rotateLeft") {
    check((coord: Coord) => coord.rotateLeft(Coord.origin) == coord.rotateLeft)
  }

  test("rotateRight around center three times is rotateLeft around center") {
    check((coord: Coord, about: Coord) =>
      coord.rotateRight(about).rotateRight(about).rotateRight(about) == coord.rotateLeft(about)
    )
  }

  test("rotateLeft around center three times is rotateRight around center") {
    check((coord: Coord, about: Coord) =>
      coord.rotateLeft(about).rotateLeft(about).rotateLeft(about) == coord.rotateRight(about)
    )
  }

  test("cross is antisymmetric") {
    check((lhs: Coord, rhs: Coord) => lhs.cross(rhs) == -rhs.cross(lhs))
  }

  test("cross with itself is zero") {
    check((coord: Coord) => coord.cross(coord) == 0)
  }

  test("cross with a scaled copy is zero") {
    check((coord: Coord, n: Int) => coord.cross(coord * n) == 0)
  }

  test("cross with the rotateRight is positive") {
    check((coord: Coord) =>
      val big = coord.to[BigInt]
      coord != Coord.origin ==> (big.cross(big.rotateRight) > 0)
    )
  }

  test("cross with the rotateLeft is negative") {
    check((coord: Coord) =>
      val big = coord.to[BigInt]
      coord != Coord.origin ==> (big.cross(big.rotateLeft) < 0)
    )
  }

  test("cross with the turnRight is 1") {
    check((dir: Direction) => dir.unitVector.cross(dir.turnRight.unitVector) == 1)
  }

  test("cross with the turnLeft is -1") {
    check((dir: Direction) => dir.unitVector.cross(dir.turnLeft.unitVector) == -1)
  }

  test("reduce is idempotent") {
    check((coord: Coord) => coord.reduce.reduce == coord.reduce)
  }

  test("reduce keeps the direction") {
    check((coord: Coord) =>
      val reduced = coord.reduce
      reduced.cross(coord) == 0 && reduced.x.sign == coord.x.sign && reduced.y.sign == coord.y.sign
    )
  }

  test("reduce leaves coprime components") {
    check((coord: Coord) => coord != Coord.origin ==> (coord.reduce.x.gcd(coord.reduce.y) == 1))
  }

  test("reduce scales back to the original") {
    check((coord: Coord) => coord != Coord.origin ==> (coord.reduce * coord.x.gcd(coord.y) == coord))
  }

  test("reduce of the origin is the origin") {
    Coord.origin.reduce shouldBe Coord.origin
  }

  test("reduce of axis aligned vectors are unit vectors") {
    check((dir: Direction, n: Int) =>
      (n != 0 && n != Int.MinValue) ==> ((dir.unitVector * n).reduce == dir.unitVector * n.sign)
    )
  }

  test("reduce at the min value keeps the direction") {
    Coord(Int.MinValue, Int.MinValue).reduce shouldBe Coord(-1, -1)
    Coord(Int.MinValue, 0).reduce shouldBe Coord(-1, 0)
    Coord(Int.MinValue, 6).reduce shouldBe Coord(Int.MinValue / 2, 3)
  }

  test("to[Int] is identity") {
    check((coord: Coord) => coord.to[Int] == coord)
  }

  test("to[Long] and back is identity") {
    check((coord: Coord) => coord.to[Long].to[Int] == coord)
  }

  test("to[Long] preserves coordinates") {
    check((coord: Coord) => coord.to[Long] == Point[Long](coord.x.toLong, coord.y.toLong))
  }

  test("isDefinedAt is true exactly when the grid has a value at coord") {
    check(forAll(Gen.listOf(Gen.listOf(Gen.const(0))), Gen.choose(-1, 10), Gen.choose(-1, 10)) { (grid, x, y) =>
      grid.isDefinedAt(Coord(x, y)) == Try(grid(Coord(x, y))).isSuccess
    })
  }

  test("isDefinedAt is true exactly when the lines have a char at coord") {
    check(forAll(Gen.listOf(Gen.alphaStr), Gen.choose(-1, 10), Gen.choose(-1, 10)) { (lines, x, y) =>
      lines.isDefinedAt(Coord(x, y)) == Try(lines(Coord(x, y))).isSuccess
    })
  }

  val gridAndCoord =
    for
      grid <- Gen.nonEmptyListOf(Gen.nonEmptyListOf(Arbitrary.arbitrary[Int]))
      y <- Gen.choose(0, grid.size - 1)
      x <- Gen.choose(0, grid(y).size - 1)
    yield (grid, Coord(x, y))

  test("updated grid has the value at coord") {
    check(forAll(gridAndCoord, Arbitrary.arbitrary[Int]) { case ((grid, coord), value) =>
      grid.updated(coord, value)(coord) == value
    })
  }

  test("updated leaves the shape and every other cell unchanged") {
    check(forAll(gridAndCoord, Arbitrary.arbitrary[Int]) { case ((grid, coord), value) =>
      val updated = grid.updated(coord, value)
      val others = grid.indices.flatMap(y => grid(y).indices.map(Coord(_, y))).filter(_ != coord)
      updated.map(_.size) == grid.map(_.size) && others.forall(c => updated(c) == grid(c))
    })
  }

  test("gridToMap maps each coord to its char in the lines") {
    check(forAll(Gen.listOf(Gen.alphaStr)) { lines =>
      val grid = Coord.gridToMap(lines.mkString("\n"))
      grid.forall((coord, c) => lines(coord) == c) && grid.size == lines.map(_.length).sum
    })
  }

  test("points equal across numeric types hash equally") {
    check((x: Int, y: Int) =>
      val (int, long) = (Point(x, y), Point(x.toLong, y.toLong))
      int == long && int.## == long.##
    )
  }
