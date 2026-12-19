package org.lemon.advent.lib.geometry

import org.lemon.advent.*
import org.lemon.advent.lib.*

import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*

import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

abstract class CuboidTest[N](using num: Num[N]) extends UnitTest:
  import num.given

  val emptyCuboid: Gen[Cuboid[N]] =
    def emptied(range: Interval[N]) = Gen.oneOf(range, Interval(range.start, range.start - `1`))
    for
      cuboid <- arbitrary[Cuboid[N]]
      x <- emptied(cuboid.xRange)
      y <- emptied(cuboid.yRange)
      z <- emptied(cuboid.zRange)
      if x.isEmpty || y.isEmpty || z.isEmpty
    yield Cuboid(x, y, z)

  test("apply builds the copy for the type") {
    check((cuboid: Cuboid[N]) =>
      val Cuboid(x, y, z) = cuboid
      Seq(
        Cuboid(x, y, z),
        Cuboid[N](0 to 1, 0 to 1, 0 to 1),
        Cuboid(x.length, y.length, z.length),
        Cuboid(cuboid.corners),
      ).forall(_.getClass.getSimpleName == s"${num.copy}Cuboid")
    )
  }

  test("points cover cuboid") {
    check((cuboid: Cuboid[N]) =>
      val points = cuboid.toSet
      Cuboid(points).toSet == points
    )
  }

  test("cuboid contains all enclosed points") {
    check((cuboid: Cuboid[N]) => cuboid.forall(cuboid.contains))
  }

  test("corners are the surface points the surface doesn't pass straight through") {
    check((cuboid: Cuboid[N]) =>
      val surface = cuboid.faces.flatMap(_.toSeq).toSet
      cuboid.corners.toSet == surface.filterNot(p => Orientation.values.exists(o => surface(p + o) && surface(p - o)))
    )
  }

  test("each corner is the cuboid's closest point to that corner of space") {
    val (min, max) = (num.min, num.max)
    val corner = Gen.oneOf(
      Seq[(Cuboid[N] => Point3[N], Point3[N])](
        (_.topLeftFront, Point3(min, min, min)),
        (_.topRightFront, Point3(max, min, min)),
        (_.bottomLeftFront, Point3(min, max, min)),
        (_.bottomRightFront, Point3(max, max, min)),
        (_.topLeftBack, Point3(min, min, max)),
        (_.topRightBack, Point3(max, min, max)),
        (_.bottomLeftBack, Point3(min, max, max)),
        (_.bottomRightBack, Point3(max, max, max)),
      )
    )
    check(forAll(arbitrary[Cuboid[N]], corner) { case (cuboid, (at, far)) => at(cuboid) == cuboid.clamp(far) })
  }

  test("Cuboid(width, height, depth) starts at the origin") {
    val size = Gen.chooseNum(`1`, num.max)
    check(forAll(size, size, size) { (width, height, depth) =>
      val cuboid = Cuboid(width, height, depth)
      val sizes = (cuboid.width, cuboid.height, cuboid.depth)
      cuboid.topLeftFront == Point3.origin && sizes == (width, height, depth)
    })
  }

  test("number of enclosed points is equal to size") {
    check((cuboid: Cuboid[N]) => cuboid.size == fromInt(cuboid.iterator.size))
  }

  test("iterator goes by z, then y, then x") {
    check((cuboid: Cuboid[N]) => cuboid.toSeq == cuboid.toSeq.sortBy(p => (p.z, p.y, p.x)))
  }

  test("surface area is the number of exposed unit faces") {
    check((cuboid: Cuboid[N]) => cuboid.surfaceArea == fromInt(cuboid.map(_.adjacent.count(!cuboid.contains(_))).sum))
  }

  test("surface area of an empty cuboid is 0") {
    check(forAll(emptyCuboid)(_.surfaceArea == `0`))
  }

  test("leftFace contains height * depth points") {
    check((cuboid: Cuboid[N]) => cuboid.leftFace.size == cuboid.height * cuboid.depth)
  }

  test("leftFace contains enclosed points") {
    check((cuboid: Cuboid[N]) => cuboid.leftFace.forall(cuboid.contains))
  }

  test("rightFace contains height * depth points") {
    check((cuboid: Cuboid[N]) => cuboid.rightFace.size == cuboid.height * cuboid.depth)
  }

  test("rightFace contains enclosed points") {
    check((cuboid: Cuboid[N]) => cuboid.rightFace.forall(cuboid.contains))
  }

  test("topFace contains width * depth points") {
    check((cuboid: Cuboid[N]) => cuboid.topFace.size == cuboid.width * cuboid.depth)
  }

  test("topFace contains enclosed points") {
    check((cuboid: Cuboid[N]) => cuboid.topFace.forall(cuboid.contains))
  }

  test("bottomFace contains width * depth points") {
    check((cuboid: Cuboid[N]) => cuboid.bottomFace.size == cuboid.width * cuboid.depth)
  }

  test("bottomFace contains enclosed points") {
    check((cuboid: Cuboid[N]) => cuboid.bottomFace.forall(cuboid.contains))
  }

  test("frontFace contains width * height points") {
    check((cuboid: Cuboid[N]) => cuboid.frontFace.size == cuboid.width * cuboid.height)
  }

  test("frontFace contains enclosed points") {
    check((cuboid: Cuboid[N]) => cuboid.frontFace.forall(cuboid.contains))
  }

  test("backFace contains width * height points") {
    check((cuboid: Cuboid[N]) => cuboid.backFace.size == cuboid.width * cuboid.height)
  }

  test("backFace contains enclosed points") {
    check((cuboid: Cuboid[N]) => cuboid.backFace.forall(cuboid.contains))
  }

  test("faces contain only points in cuboid") {
    check((cuboid: Cuboid[N]) => cuboid.faces.forall(_.forall(cuboid.contains)))
  }

  test("face points are on the surface") {
    check((cuboid: Cuboid[N]) => cuboid.faces.forall(_.forall(p => p.adjacent.exists(!cuboid.contains(_)))))
  }

  test("faces cover the surface") {
    check((cuboid: Cuboid[N]) =>
      cuboid.filter(_.adjacent.exists(!cuboid.contains(_))).forall(p => cuboid.faces.exists(_.contains(p)))
    )
  }

  test("face sizes sum to the surface area") {
    check((cuboid: Cuboid[N]) => cuboid.faces.map(_.size).sum == cuboid.surfaceArea)
  }

  test("octants cover the cuboid") {
    check((cuboid: Cuboid[N]) => cuboid.octants.flatMap(_.toSeq).toSet == cuboid.toSet)
  }

  test("octants split the cuboid in half, with any odd middle in the left, top, or front octants") {
    val two = fromInt[N](2)
    check((cuboid: Cuboid[N]) =>
      cuboid.octants.forall(o =>
        o.width == (if o.left == cuboid.left then (cuboid.width + `1`) / two else cuboid.width / two) &&
          o.height == (if o.top == cuboid.top then (cuboid.height + `1`) / two else cuboid.height / two) &&
          o.depth == (if o.front == cuboid.front then (cuboid.depth + `1`) / two else cuboid.depth / two)
      )
    )
  }

  test("octants are non-empty") {
    check((cuboid: Cuboid[N]) => cuboid.octants.forall(_.nonEmpty))
  }

  test("an empty cuboid has no octants") {
    check(forAll(emptyCuboid)(_.octants.isEmpty))
  }

  test("expand encloses original cuboid") {
    val growableCuboid =
      for
        cuboid <- arbitrary[Cuboid[N]]
        n <- Gen.chooseNum(`0`, num.max - cuboid.corners.flatMap(p => Seq(p.x, p.y, p.z)).map(_.abs).max)
      yield (cuboid, n)
    check(forAll(growableCuboid) { (cuboid, n) => cuboid.expand(n) `encloses` cuboid })
  }

  test("expand and contract are inverse") {
    check((cuboid: Cuboid[N], n: N) => cuboid.expand(n).contract(n) == cuboid)
  }

  test("contract is enclosed by original cuboid") {
    check((cuboid: Cuboid[N]) => cuboid `encloses` cuboid.contract(`1`))
  }

  test("translate moves every point") {
    val axis = Gen.chooseNum(num.min / fromInt(2), num.max / fromInt(2))
    val offsets = Gen.zip(axis, axis, axis).map((x, y, z) => Point3(x, y, z))
    check(forAll(arbitrary[Cuboid[N]], offsets) { (cuboid, offset) =>
      cuboid.translate(offset).toSet == cuboid.map(_ + offset).toSet
    })
  }

  test("translate by the opposite offset is the original") {
    check((cuboid: Cuboid[N], offset: Point3[N]) => cuboid.translate(offset).translate(-offset) == cuboid)
  }

  test("cuboid encloses itself") {
    check((cuboid: Cuboid[N]) => cuboid `encloses` cuboid)
  }

  test("cuboid enclosed by larger cuboid") {
    check((cuboid: Cuboid[N]) => cuboid.expand(`1`).encloses(cuboid))
  }

  test("cuboid not enclosed by smaller cuboid") {
    check((cuboid: Cuboid[N]) => !cuboid.contract(`1`).encloses(cuboid))
  }

  test("cuboid not enclosed by disjoint cuboid") {
    check((cuboid: Cuboid[N]) =>
      val disjoint = Cuboid(
        Interval(cuboid.right + `1`, cuboid.right + fromInt(2)),
        Interval(cuboid.top - fromInt(2), cuboid.top - `1`),
        Interval(cuboid.front - fromInt(2), cuboid.front - `1`),
      )
      !cuboid.encloses(disjoint)
    )
  }

  test("cuboid encloses another exactly when it contains all of its points") {
    check((c1: Cuboid[N], c2: Cuboid[N]) => c1.encloses(c2) == c2.forall(c1.contains))
  }

  test("cuboid overlaps itself") {
    check((cuboid: Cuboid[N]) => cuboid `overlaps` cuboid)
  }

  test("cuboid overlaps adjacent cuboid") {
    check((cuboid: Cuboid[N]) => cuboid `overlaps` cuboid.expand(`1`))
  }

  test("cuboid does not overlap disjoint cuboid") {
    check((cuboid: Cuboid[N]) =>
      val disjoint = Cuboid(Interval(cuboid.right + `1`, cuboid.right + fromInt(2)), cuboid.yRange, cuboid.zRange)
      !cuboid.overlaps(disjoint)
    )
  }

  test("empty cuboid overlaps nothing") {
    check(forAll(emptyCuboid, arbitrary[Cuboid[N]])((empty, cuboid) =>
      !empty.overlaps(cuboid) && !cuboid.overlaps(empty)
    ))
  }

  test("cuboid overlaps when the intersection is non-empty") {
    check((c1: Cuboid[N], c2: Cuboid[N]) => c1.overlaps(c2) == c1.intersect(c2).nonEmpty)
  }

  test("intersect with self is self") {
    check((cuboid: Cuboid[N]) => cuboid.intersect(cuboid) == cuboid)
  }

  test("intersect of disjoint cuboids is empty") {
    check((cuboid: Cuboid[N]) =>
      val disjoint = Cuboid(Interval(cuboid.right + `1`, cuboid.right + fromInt(2)), cuboid.yRange, cuboid.zRange)
      cuboid.intersect(disjoint).isEmpty
    )
  }

  test("intersect is enclosed by both cuboids") {
    check((c1: Cuboid[N], c2: Cuboid[N]) =>
      val inter = c1.intersect(c2)
      c1.encloses(inter) && c2.encloses(inter)
    )
  }

  test("intersect contains only points in both cuboids") {
    check((c1: Cuboid[N], c2: Cuboid[N]) => c1.intersect(c2).forall(p => c1.contains(p) && c2.contains(p)))
  }

  test("diff with self is empty") {
    check((cuboid: Cuboid[N]) => cuboid.diff(cuboid).isEmpty)
  }

  test("diff of disjoint cuboid is the original cuboid") {
    val gen =
      for
        cuboid <- arbitrary[Cuboid[N]]
        other <- arbitrary[Cuboid[N]]
        disjoint <- Gen.oneOf(
          other.translate(Point3(cuboid.right + `1` - other.left, `0`, `0`)),
          other.translate(Point3(cuboid.left - `1` - other.right, `0`, `0`)),
          other.translate(Point3(`0`, cuboid.bottom + `1` - other.top, `0`)),
          other.translate(Point3(`0`, cuboid.top - `1` - other.bottom, `0`)),
          other.translate(Point3(`0`, `0`, cuboid.back + `1` - other.front)),
          other.translate(Point3(`0`, `0`, cuboid.front - `1` - other.back)),
        )
      yield (cuboid, disjoint)
    check(forAll(gen)((cuboid, disjoint) => cuboid.diff(disjoint) == Seq(cuboid)))
  }

  test("diff is enclosed by original cuboid") {
    check((c1: Cuboid[N], c2: Cuboid[N]) => c1.diff(c2).forall(c1.encloses))
  }

  test("diff does not overlap the removed cuboid") {
    check((c1: Cuboid[N], c2: Cuboid[N]) => c1.diff(c2).forall(!_.overlaps(c2)))
  }

  test("diff cuboids do not overlap each other") {
    check((c1: Cuboid[N], c2: Cuboid[N]) => c1.diff(c2).pairs.forall(!_.overlaps(_)))
  }

  test("diff contains the points not in the removed cuboid") {
    check((c1: Cuboid[N], c2: Cuboid[N]) => c1.diff(c2).flatMap(_.toSeq).toSet == c1.filterNot(c2.contains).toSet)
  }

  test("diff of an empty cuboid is empty") {
    check(forAll(emptyCuboid, arbitrary[Cuboid[N]])((empty, cuboid) => empty.diff(cuboid).isEmpty))
  }

  test("clamp returns a point in the cuboid") {
    check((cuboid: Cuboid[N], point: Point3[N]) => cuboid.contains(cuboid.clamp(point)))
  }

  test("clamp of point inside cuboid is identity") {
    check((cuboid: Cuboid[N]) => cuboid.forall(p => cuboid.clamp(p) == p))
  }

  test("wrap returns a point in the cuboid") {
    check((cuboid: Cuboid[N], point: Point3[N]) => cuboid.contains(cuboid.wrap(point)))
  }

  test("wrap of point inside cuboid is identity") {
    check((cuboid: Cuboid[N]) => cuboid.forall(p => cuboid.wrap(p) == p))
  }

  test("wrap x coordinate wraps toroidally") {
    check((cuboid: Cuboid[N], point: Point3[N]) =>
      ((cuboid.wrap(point).x - cuboid.left) +% cuboid.width) == ((point.x - cuboid.left) +% cuboid.width)
    )
  }

  test("wrap y coordinate wraps toroidally") {
    check((cuboid: Cuboid[N], point: Point3[N]) =>
      ((cuboid.wrap(point).y - cuboid.top) +% cuboid.height) == ((point.y - cuboid.top) +% cuboid.height)
    )
  }

  test("wrap z coordinate wraps toroidally") {
    check((cuboid: Cuboid[N], point: Point3[N]) =>
      ((cuboid.wrap(point).z - cuboid.front) +% cuboid.depth) == ((point.z - cuboid.front) +% cuboid.depth)
    )
  }

  test("xy projects every point") {
    check((cuboid: Cuboid[N]) => cuboid.xy.toSet == cuboid.map(_.xy).toSet)
  }

  test("xy size times depth is size") {
    check((cuboid: Cuboid[N]) => cuboid.xy.size * cuboid.depth == cuboid.size)
  }

  test("xz projects every point") {
    check((cuboid: Cuboid[N]) => cuboid.xz.toSet == cuboid.map(_.xz).toSet)
  }

  test("xz size times height is size") {
    check((cuboid: Cuboid[N]) => cuboid.xz.size * cuboid.height == cuboid.size)
  }

  test("yz projects every point") {
    check((cuboid: Cuboid[N]) => cuboid.yz.toSet == cuboid.map(_.yz).toSet)
  }

  test("yz size times width is size") {
    check((cuboid: Cuboid[N]) => cuboid.yz.size * cuboid.width == cuboid.size)
  }

  test("cuboids equal across numeric types hash equally") {
    check((x: (Int, Int), y: (Int, Int), z: (Int, Int)) =>
      def interval[M: Integral](bounds: (Int, Int)) = Interval(fromInt[M](bounds._1), fromInt[M](bounds._2))
      def cuboid[M: Integral] = Cuboid(interval[M](x), interval[M](y), interval[M](z))
      val others = Seq(cuboid[Int], cuboid[Long], cuboid[BigInt])
      others.forall(other => cuboid[N] == other && cuboid[N].## == other.##)
    )
  }

class IntCuboidTest extends CuboidTest[Int]
class LongCuboidTest extends CuboidTest[Long]
class BigIntCuboidTest extends CuboidTest[BigInt]
