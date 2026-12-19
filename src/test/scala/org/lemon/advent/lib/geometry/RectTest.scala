package org.lemon.advent.lib.geometry

import org.lemon.advent.*
import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*

import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

abstract class RectTest[N](using num: Num[N], toIterator: Conversion[Rect[N], Iterator[Point[N]]]) extends UnitTest:
  import num.given

  val emptyRect: Gen[Rect[N]] =
    def emptied(range: Interval[N]) = Gen.oneOf(range, Interval(range.start, range.start - `1`))
    for
      rect <- arbitrary[Rect[N]]
      x <- emptied(rect.xRange)
      y <- emptied(rect.yRange)
      if x.isEmpty || y.isEmpty
    yield Rect(x, y)

  val growableRect: Gen[(Rect[N], N)] =
    for
      rect <- arbitrary[Rect[N]]
      n <- Gen.chooseNum(`0`, num.max - Seq(rect.left, rect.right, rect.top, rect.bottom).map(_.abs).max)
    yield (rect, n)

  test("apply builds the copy for the type") {
    check((rect: Rect[N]) =>
      val Rect(x, y) = rect
      Seq(
        Rect(x, y),
        Rect(x.start, x.end, y.start, y.end),
        Rect(x.length, y.length),
        Rect(rect.corners),
        Rect(rect.corners.map(_ -> 1).toMap),
      ).forall(_.getClass.getSimpleName == s"${num.copy}Rect")
    )
  }

  test("rect contains all enclosed points") {
    check((rect: Rect[N]) => rect.forall(rect.contains))
  }

  test("number of enclosed points is equal to size") {
    check((rect: Rect[N]) => rect.size == fromInt(rect.iterator.size))
  }

  test("iterator goes row by row from the top left") {
    check((rect: Rect[N]) => rect.toSeq == rect.toSeq.sortBy(p => (p.y, p.x)))
  }

  test("perimeter is the number of exposed unit edges") {
    check((rect: Rect[N]) => rect.perimeter == fromInt(rect.map(_.adjacent.count(!rect.contains(_))).sum))
  }

  test("perimeter of an empty rect is 0") {
    check(forAll(emptyRect)(_.perimeter == `0`))
  }

  test("corners are the boundary points the boundary doesn't pass straight through") {
    check((rect: Rect[N]) =>
      val boundary = rect.boundary.toSet
      rect.corners.toSet == boundary.filterNot(p => Direction.values.exists(d => boundary(p + d) && boundary(p - d)))
    )
  }

  test("each corner is the rect's closest point to that corner of the plane") {
    val corner = Gen.oneOf(
      Seq[(Rect[N] => Point[N], Point[N])](
        (_.topLeft, Point(num.min, num.min)),
        (_.topRight, Point(num.max, num.min)),
        (_.bottomLeft, Point(num.min, num.max)),
        (_.bottomRight, Point(num.max, num.max)),
      )
    )
    check(forAll(arbitrary[Rect[N]], corner) { case (rect, (at, far)) => at(rect) == rect.clamp(far) })
  }

  test("topRow contains width points") {
    check((rect: Rect[N]) => rect.topRow.size == rect.width)
  }

  test("topRow contains enclosed points") {
    check((rect: Rect[N]) => rect.topRow.forall(rect.contains))
  }

  test("bottomRow contains width points") {
    check((rect: Rect[N]) => rect.bottomRow.size == rect.width)
  }

  test("bottomRow contains enclosed points") {
    check((rect: Rect[N]) => rect.bottomRow.forall(rect.contains))
  }

  test("leftCol contains height points") {
    check((rect: Rect[N]) => rect.leftCol.size == rect.height)
  }

  test("leftCol contains enclosed points") {
    check((rect: Rect[N]) => rect.leftCol.forall(rect.contains))
  }

  test("rightCol contains height points") {
    check((rect: Rect[N]) => rect.rightCol.size == rect.height)
  }

  test("rightCol contains enclosed points") {
    check((rect: Rect[N]) => rect.rightCol.forall(rect.contains))
  }

  test("row contains the points in that row") {
    val gen = for rect <- arbitrary[Rect[N]]; y <- Gen.oneOf(rect.yRange) yield (rect, y)
    check(forAll(gen) { (rect, y) => rect.row(y).toSeq == rect.filter(_.y == y).toSeq })
  }

  test("row throws IllegalArgumentException outside the rect") {
    check((rect: Rect[N], y: N) =>
      !rect.yRange.contains(y) ==> Prop.throws(classOf[IllegalArgumentException])(rect.row(y))
    )
  }

  test("reverseRow is row in reverse") {
    val gen = for rect <- arbitrary[Rect[N]]; y <- Gen.oneOf(rect.yRange) yield (rect, y)
    check(forAll(gen) { (rect, y) => rect.reverseRow(y).toSeq == rect.row(y).toSeq.reverse })
  }

  test("reverseRow throws IllegalArgumentException outside the rect") {
    check((rect: Rect[N], y: N) =>
      !rect.yRange.contains(y) ==> Prop.throws(classOf[IllegalArgumentException])(rect.reverseRow(y))
    )
  }

  test("col contains the points in that column") {
    val gen = for rect <- arbitrary[Rect[N]]; x <- Gen.oneOf(rect.xRange) yield (rect, x)
    check(forAll(gen) { (rect, x) => rect.col(x).toSeq == rect.filter(_.x == x).toSeq })
  }

  test("col throws IllegalArgumentException outside the rect") {
    check((rect: Rect[N], x: N) =>
      !rect.xRange.contains(x) ==> Prop.throws(classOf[IllegalArgumentException])(rect.col(x))
    )
  }

  test("reverseCol is col in reverse") {
    val gen = for rect <- arbitrary[Rect[N]]; x <- Gen.oneOf(rect.xRange) yield (rect, x)
    check(forAll(gen) { (rect, x) => rect.reverseCol(x).toSeq == rect.col(x).toSeq.reverse })
  }

  test("reverseCol throws IllegalArgumentException outside the rect") {
    check((rect: Rect[N], x: N) =>
      !rect.xRange.contains(x) ==> Prop.throws(classOf[IllegalArgumentException])(rect.reverseCol(x))
    )
  }

  test("boundary of an empty rect is empty") {
    check(forAll(emptyRect)(_.boundary.isEmpty))
  }

  test("boundary contains only points in rect") {
    check((rect: Rect[N]) => rect.boundary.forall(rect.contains))
  }

  test("boundary has no duplicates") {
    check((rect: Rect[N]) =>
      val b = rect.boundary.toSeq
      b.distinct == b
    )
  }

  test("boundary points are on the edge") {
    check((rect: Rect[N]) => rect.boundary.forall(p => p.adjacent.exists(!rect.contains(_))))
  }

  test("boundary size is the number of edge points") {
    check((rect: Rect[N]) => rect.boundary.size == rect.count(_.adjacent.exists(!rect.contains(_))))
  }

  test("upDiagonal throws IllegalArgumentException outside the rect") {
    check((rect: Rect[N], point: Point[N]) =>
      !rect.contains(point) ==> Prop.throws(classOf[IllegalArgumentException])(rect.upDiagonal(point))
    )
  }

  test("downDiagonal throws IllegalArgumentException outside the rect") {
    check((rect: Rect[N], point: Point[N]) =>
      !rect.contains(point) ==> Prop.throws(classOf[IllegalArgumentException])(rect.downDiagonal(point))
    )
  }

  test("Rect of a map covers every key") {
    check((rect: Rect[N]) => Rect(rect.map(_ -> 1).toMap) == rect)
  }

  test("Rect(width, height) starts at the origin") {
    check(forAll(Gen.chooseNum(`1`, num.max), Gen.chooseNum(`1`, num.max)) { (width, height) =>
      val rect = Rect(width, height)
      rect.topLeft == Point.origin && rect.width == width && rect.height == height
    })
  }

  test("rows includes all points in same iteration order as overall rect") {
    check((rect: Rect[N]) => rect.rows.flatMap(_.toSeq).sameElements(rect))
  }

  test("cols includes all points in same iteration order as transposed rect") {
    check((rect: Rect[N]) =>
      val transposed = Rect(xRange = rect.yRange, yRange = rect.xRange)
      transposed.cols.flatMap(_.toSeq).sameElements(rect.map(_.flip))
    )
  }

  test("upDiagonals contains all points once") {
    check((rect: Rect[N]) => rect.upDiagonals.flatten.toSeq.sorted == rect.toSeq.sorted)
  }

  test("upDiagonals step up and right") {
    check((rect: Rect[N]) => rect.upDiagonals.forall(_.sliding2.forall((a, b) => b == a.up.right)))
  }

  test("downDiagonals contains all points once") {
    check((rect: Rect[N]) => rect.downDiagonals.flatten.toSeq.sorted == rect.toSeq.sorted)
  }

  test("downDiagonals step down and right") {
    check((rect: Rect[N]) => rect.downDiagonals.forall(_.sliding2.forall((a, b) => b == a.down.right)))
  }

  test("rectangles are all correct dimension") {
    check((rect: Rect[N]) =>
      (rect.width > fromInt(4) && rect.height > fromInt(4)) ==> {
        val (x, y) = (rect.width - fromInt(3), rect.height - fromInt(3))
        rect.rectangles(x, y).forall(r => r.width == x && r.height == y)
      }
    )
  }

  test("rectangles are all enclosed by rect") {
    check((rect: Rect[N]) =>
      (rect.width > fromInt(4) && rect.height > fromInt(4)) ==> {
        val (x, y) = (rect.width - fromInt(3), rect.height - fromInt(3))
        rect.rectangles(x, y).forall(rect.encloses)
      }
    )
  }

  test("no duplicate rectangles") {
    check((rect: Rect[N]) =>
      (rect.width > fromInt(4) && rect.height > fromInt(4)) ==> {
        val (x, y) = (rect.width - fromInt(3), rect.height - fromInt(3))
        val rectangles = rect.rectangles(x, y).toSeq
        rectangles.distinct == rectangles
      }
    )
  }

  test("an empty rect has no rectangles") {
    val sizes = Gen.choose(-5, 5).map(fromInt[N])
    check(forAll(emptyRect, sizes, sizes) { (rect, width, height) => rect.rectangles(width, height).isEmpty })
  }

  test("quadrants cover the rect") {
    check((rect: Rect[N]) => rect.quadrants.flatMap(_.toSeq).toSet == rect.toSet)
  }

  test("quadrants split the rect in half, with any odd middle in the top or left quadrants") {
    check((rect: Rect[N]) =>
      rect.quadrants.forall(q =>
        q.width == (if q.left == rect.left then (rect.width + `1`) / fromInt(2) else rect.width / fromInt(2)) &&
          q.height == (if q.top == rect.top then (rect.height + `1`) / fromInt(2) else rect.height / fromInt(2))
      )
    )
  }

  test("quadrants are non-empty") {
    check((rect: Rect[N]) => rect.quadrants.forall(_.nonEmpty))
  }

  test("an empty rect has no quadrants") {
    check(forAll(emptyRect)(_.quadrants.isEmpty))
  }

  test("rect encloses itself") {
    check((rect: Rect[N]) => rect `encloses` rect)
  }

  test("rect enclosed by larger rect") {
    check((rect: Rect[N]) => rect.expand(`1`).encloses(rect))
  }

  test("rect not enclosed by smaller rect") {
    check((rect: Rect[N]) => !rect.contract(`1`).encloses(rect))
  }

  test("rect not enclosed by disjoint rect") {
    check((rect: Rect[N]) =>
      !rect.encloses(Rect(rect.right + `1`, rect.right + fromInt(2), rect.top - fromInt(2), rect.top - `1`))
    )
  }

  test("rect encloses another exactly when it contains all of its points") {
    check((r1: Rect[N], r2: Rect[N]) => r1.encloses(r2) == r2.forall(r1.contains))
  }

  test("rect overlaps itself") {
    check((rect: Rect[N]) => rect `overlaps` rect)
  }

  test("rect overlaps adjacent rect") {
    check((rect: Rect[N]) => rect `overlaps` rect.growLeft(`1`).growRight(`1`).growTop(`1`).growBottom(`1`))
  }

  test("rect does not overlap disjoint rect") {
    check((rect: Rect[N]) => !rect.overlaps(Rect(rect.right + `1`, rect.right + fromInt(2), rect.top, rect.bottom)))
  }

  test("empty rect overlaps nothing") {
    check(forAll(emptyRect, arbitrary[Rect[N]])((empty, rect) => !empty.overlaps(rect) && !rect.overlaps(empty)))
  }

  test("rect overlaps when the intersection is non-empty") {
    check((r1: Rect[N], r2: Rect[N]) => r1.overlaps(r2) == r1.intersect(r2).nonEmpty)
  }

  test("intersect with self is self") {
    check((rect: Rect[N]) => rect.intersect(rect) == rect)
  }

  test("intersect of disjoint rects is empty") {
    check((rect: Rect[N]) =>
      rect.intersect(Rect(rect.right + `1`, rect.right + fromInt(2), rect.top, rect.bottom)).isEmpty
    )
  }

  test("intersect is enclosed by both rects") {
    check((r1: Rect[N], r2: Rect[N]) =>
      val inter = r1.intersect(r2)
      r1.encloses(inter) && r2.encloses(inter)
    )
  }

  test("intersect contains only points in both rects") {
    check((r1: Rect[N], r2: Rect[N]) => r1.intersect(r2).forall(p => r1.contains(p) && r2.contains(p)))
  }

  test("diff with self is empty") {
    check((rect: Rect[N]) => rect.diff(rect).isEmpty)
  }

  test("diff of disjoint rect is the original rect") {
    val gen =
      for
        rect <- arbitrary[Rect[N]]
        other <- arbitrary[Rect[N]]
        disjoint <- Gen.oneOf(
          other.translate(Point(rect.right + `1` - other.left, `0`)),
          other.translate(Point(rect.left - `1` - other.right, `0`)),
          other.translate(Point(`0`, rect.bottom + `1` - other.top)),
          other.translate(Point(`0`, rect.top - `1` - other.bottom)),
        )
      yield (rect, disjoint)
    check(forAll(gen)((rect, disjoint) => rect.diff(disjoint) == Seq(rect)))
  }

  test("diff is enclosed by original rect") {
    check((r1: Rect[N], r2: Rect[N]) => r1.diff(r2).forall(r1.encloses))
  }

  test("diff does not overlap the removed rect") {
    check((r1: Rect[N], r2: Rect[N]) => r1.diff(r2).forall(!_.overlaps(r2)))
  }

  test("diff rects do not overlap each other") {
    check((r1: Rect[N], r2: Rect[N]) => r1.diff(r2).pairs.forall(!_.overlaps(_)))
  }

  test("diff contains the points not in the removed rect") {
    check((r1: Rect[N], r2: Rect[N]) => r1.diff(r2).flatMap(_.toSeq).toSet == r1.filterNot(r2.contains).toSet)
  }

  test("diff of an empty rect is empty") {
    check(forAll(emptyRect, arbitrary[Rect[N]])((empty, rect) => empty.diff(rect).isEmpty))
  }

  test("translate moves every point") {
    val axis = Gen.chooseNum(num.min / fromInt(2), num.max / fromInt(2))
    val offsets = Gen.zip(axis, axis).map((x, y) => Point(x, y))
    check(forAll(arbitrary[Rect[N]], offsets) { (rect, offset) =>
      rect.translate(offset).toSet == rect.map(_ + offset).toSet
    })
  }

  test("translate by the opposite offset is the original") {
    check((rect: Rect[N], offset: Point[N]) => rect.translate(offset).translate(-offset) == rect)
  }

  test("growLeft and dropLeft are inverse") {
    check((rect: Rect[N], n: N) => rect.growLeft(n).dropLeft(n) == rect)
  }

  test("growRight and dropRight are inverse") {
    check((rect: Rect[N], n: N) => rect.growRight(n).dropRight(n) == rect)
  }

  test("growTop and dropTop are inverse") {
    check((rect: Rect[N], n: N) => rect.growTop(n).dropTop(n) == rect)
  }

  test("growBottom and dropBottom are inverse") {
    check((rect: Rect[N], n: N) => rect.growBottom(n).dropBottom(n) == rect)
  }

  test("growLeft encloses original rect") {
    check(forAll(growableRect) { (rect, n) => rect.growLeft(n) `encloses` rect })
  }

  test("growRight encloses original rect") {
    check(forAll(growableRect) { (rect, n) => rect.growRight(n) `encloses` rect })
  }

  test("growTop encloses original rect") {
    check(forAll(growableRect) { (rect, n) => rect.growTop(n) `encloses` rect })
  }

  test("growBottom encloses original rect") {
    check(forAll(growableRect) { (rect, n) => rect.growBottom(n) `encloses` rect })
  }

  test("expand encloses original rect") {
    check(forAll(growableRect) { (rect, n) => rect.expand(n) `encloses` rect })
  }

  test("expand and contract are inverse") {
    check((rect: Rect[N], n: N) => rect.expand(n).contract(n) == rect)
  }

  test("contract is enclosed by original rect") {
    check((rect: Rect[N]) => rect `encloses` rect.contract(`1`))
  }

  test("clamp returns a point in the rect") {
    check((rect: Rect[N], point: Point[N]) => rect.contains(rect.clamp(point)))
  }

  test("clamp of point inside rect is identity") {
    check((rect: Rect[N]) => rect.forall(p => rect.clamp(p) == p))
  }

  test("wrap returns a point in the rect") {
    check((rect: Rect[N], point: Point[N]) => rect.contains(rect.wrap(point)))
  }

  test("wrap of point inside rect is identity") {
    check((rect: Rect[N]) => rect.forall(p => rect.wrap(p) == p))
  }

  test("wrap x coordinate wraps toroidally") {
    check((rect: Rect[N], point: Point[N]) =>
      ((rect.wrap(point).x - rect.left) +% rect.width) == ((point.x - rect.left) +% rect.width)
    )
  }

  test("wrap y coordinate wraps toroidally") {
    check((rect: Rect[N], point: Point[N]) =>
      ((rect.wrap(point).y - rect.top) +% rect.height) == ((point.y - rect.top) +% rect.height)
    )
  }

  test("rects equal across numeric types hash equally") {
    check((left: Int, right: Int, top: Int, bottom: Int) =>
      val rect = Rect(fromInt(left), fromInt(right), fromInt(top), fromInt(bottom))
      val others = Seq(
        Rect(left, right, top, bottom),
        Rect(left.toLong, right.toLong, top.toLong, bottom.toLong),
        Rect(BigInt(left), BigInt(right), BigInt(top), BigInt(bottom)),
      )
      others.forall(other => rect == other && rect.## == other.##)
    )
  }

class IntRectTest extends RectTest[Int]
class LongRectTest extends RectTest[Long]
class BigIntRectTest extends RectTest[BigInt]
