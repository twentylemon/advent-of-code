package org.lemon.advent.lib.geometry

import org.lemon.advent.*
import org.lemon.advent.lib.*

import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*

class CuboidTest extends UnitTest:
  val emptyCuboid: Gen[Cuboid] =
    def emptied(range: Interval) = Gen.oneOf(range, Interval(range.start, range.start - 1))
    for
      cuboid <- arbitrary[Cuboid]
      x <- emptied(cuboid.xRange)
      y <- emptied(cuboid.yRange)
      z <- emptied(cuboid.zRange)
      if x.isEmpty || y.isEmpty || z.isEmpty
    yield Cuboid(x, y, z)

  test("points cover cuboid") {
    check((cuboid: Cuboid) =>
      val points = cuboid.toSet
      Cuboid(points).toSet == points
    )
  }

  test("cuboid contains all enclosed points") {
    check((cuboid: Cuboid) => cuboid.forall(cuboid.contains))
  }

  test("corners are the surface points the surface doesn't pass straight through") {
    check((cuboid: Cuboid) =>
      val surface = cuboid.faces.flatMap(_.toSeq).toSet
      cuboid.corners.toSet == surface.filterNot(p => Orientation.values.exists(o => surface(p + o) && surface(p - o)))
    )
  }

  test("each corner is the cuboid's closest point to that corner of space") {
    val (min, max) = (Int.MinValue, Int.MaxValue)
    val corner = Gen.oneOf(
      Seq[(Cuboid => Point3, Point3)](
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
    check(forAll(arbitrary[Cuboid], corner) { case (cuboid, (at, far)) => at(cuboid) == cuboid.clamp(far) })
  }

  test("Cuboid(width, height, depth) starts at the origin") {
    val size = Gen.chooseNum(1, Int.MaxValue)
    check(forAll(size, size, size) { (width, height, depth) =>
      val cuboid = Cuboid(width, height, depth)
      val sizes = (cuboid.width, cuboid.height, cuboid.depth)
      cuboid.topLeftFront == Point3.origin && sizes == (width, height, depth)
    })
  }

  test("number of enclosed points is equal to size") {
    check((cuboid: Cuboid) => cuboid.size == cuboid.iterator.size)
  }

  test("iterator goes by z, then y, then x") {
    check((cuboid: Cuboid) => cuboid.toSeq == cuboid.toSeq.sortBy(p => (p.z, p.y, p.x)))
  }

  test("surface area is the number of exposed unit faces") {
    check((cuboid: Cuboid) => cuboid.surfaceArea == cuboid.map(_.adjacent.count(!cuboid.contains(_))).sum)
  }

  test("surface area of an empty cuboid is 0") {
    check(forAll(emptyCuboid)(_.surfaceArea == 0))
  }

  test("leftFace contains height * depth points") {
    check((cuboid: Cuboid) => cuboid.leftFace.size == cuboid.height * cuboid.depth)
  }

  test("leftFace contains enclosed points") {
    check((cuboid: Cuboid) => cuboid.leftFace.forall(cuboid.contains))
  }

  test("rightFace contains height * depth points") {
    check((cuboid: Cuboid) => cuboid.rightFace.size == cuboid.height * cuboid.depth)
  }

  test("rightFace contains enclosed points") {
    check((cuboid: Cuboid) => cuboid.rightFace.forall(cuboid.contains))
  }

  test("topFace contains width * depth points") {
    check((cuboid: Cuboid) => cuboid.topFace.size == cuboid.width * cuboid.depth)
  }

  test("topFace contains enclosed points") {
    check((cuboid: Cuboid) => cuboid.topFace.forall(cuboid.contains))
  }

  test("bottomFace contains width * depth points") {
    check((cuboid: Cuboid) => cuboid.bottomFace.size == cuboid.width * cuboid.depth)
  }

  test("bottomFace contains enclosed points") {
    check((cuboid: Cuboid) => cuboid.bottomFace.forall(cuboid.contains))
  }

  test("frontFace contains width * height points") {
    check((cuboid: Cuboid) => cuboid.frontFace.size == cuboid.width * cuboid.height)
  }

  test("frontFace contains enclosed points") {
    check((cuboid: Cuboid) => cuboid.frontFace.forall(cuboid.contains))
  }

  test("backFace contains width * height points") {
    check((cuboid: Cuboid) => cuboid.backFace.size == cuboid.width * cuboid.height)
  }

  test("backFace contains enclosed points") {
    check((cuboid: Cuboid) => cuboid.backFace.forall(cuboid.contains))
  }

  test("faces contain only points in cuboid") {
    check((cuboid: Cuboid) => cuboid.faces.forall(_.forall(cuboid.contains)))
  }

  test("face points are on the surface") {
    check((cuboid: Cuboid) => cuboid.faces.forall(_.forall(p => p.adjacent.exists(!cuboid.contains(_)))))
  }

  test("faces cover the surface") {
    check((cuboid: Cuboid) =>
      cuboid.filter(_.adjacent.exists(!cuboid.contains(_))).forall(p => cuboid.faces.exists(_.contains(p)))
    )
  }

  test("face sizes sum to the surface area") {
    check((cuboid: Cuboid) => cuboid.faces.map(_.size).sum == cuboid.surfaceArea)
  }

  test("octants cover the cuboid") {
    check((cuboid: Cuboid) => cuboid.octants.flatMap(_.toSeq).toSet == cuboid.toSet)
  }

  test("octants split the cuboid in half, with any odd middle in the left, top, or front octants") {
    check((cuboid: Cuboid) =>
      cuboid.octants.forall(o =>
        o.width == (if o.left == cuboid.left then (cuboid.width + 1) / 2 else cuboid.width / 2) &&
          o.height == (if o.top == cuboid.top then (cuboid.height + 1) / 2 else cuboid.height / 2) &&
          o.depth == (if o.front == cuboid.front then (cuboid.depth + 1) / 2 else cuboid.depth / 2)
      )
    )
  }

  test("octants are non-empty") {
    check((cuboid: Cuboid) => cuboid.octants.forall(_.nonEmpty))
  }

  test("an empty cuboid has no octants") {
    check(forAll(emptyCuboid)(_.octants.isEmpty))
  }

  test("expand encloses original cuboid") {
    val growableCuboid =
      for
        cuboid <- arbitrary[Cuboid]
        n <- Gen.chooseNum(0L, Long.MaxValue - cuboid.corners.flatMap(p => Seq(p.x, p.y, p.z)).map(_.abs).max)
      yield (cuboid, n)
    check(forAll(growableCuboid) { (cuboid, n) => cuboid.expand(n) `encloses` cuboid })
  }

  test("expand and contract are inverse") {
    check((cuboid: Cuboid, n: Int) => cuboid.expand(n).contract(n) == cuboid)
  }

  test("contract is enclosed by original cuboid") {
    check((cuboid: Cuboid) => cuboid `encloses` cuboid.contract(1))
  }

  test("translate moves every point") {
    val axis = Gen.choose(-1000, 1000)
    val offsets = Gen.zip(axis, axis, axis).map((x, y, z) => Point3(x, y, z))
    check(forAll(arbitrary[Cuboid], offsets) { (cuboid, offset) =>
      cuboid.translate(offset).toSet == cuboid.map(_ + offset).toSet
    })
  }

  test("translate by the opposite offset is the original") {
    check((cuboid: Cuboid, offset: Point3) => cuboid.translate(offset).translate(-offset) == cuboid)
  }

  test("cuboid encloses itself") {
    check((cuboid: Cuboid) => cuboid `encloses` cuboid)
  }

  test("cuboid enclosed by larger cuboid") {
    check((cuboid: Cuboid) => cuboid.expand(1).encloses(cuboid))
  }

  test("cuboid not enclosed by smaller cuboid") {
    check((cuboid: Cuboid) => !cuboid.contract(1).encloses(cuboid))
  }

  test("cuboid not enclosed by disjoint cuboid") {
    check((cuboid: Cuboid) =>
      val disjoint = Cuboid(
        Interval(cuboid.right + 1, cuboid.right + 2),
        Interval(cuboid.top - 2, cuboid.top - 1),
        Interval(cuboid.front - 2, cuboid.front - 1),
      )
      !cuboid.encloses(disjoint)
    )
  }

  test("cuboid encloses another exactly when it contains all of its points") {
    check((c1: Cuboid, c2: Cuboid) => c1.encloses(c2) == c2.forall(c1.contains))
  }

  test("cuboid overlaps itself") {
    check((cuboid: Cuboid) => cuboid `overlaps` cuboid)
  }

  test("cuboid overlaps adjacent cuboid") {
    check((cuboid: Cuboid) => cuboid `overlaps` cuboid.expand(1))
  }

  test("cuboid does not overlap disjoint cuboid") {
    check((cuboid: Cuboid) =>
      val disjoint =
        Cuboid(
          Interval(cuboid.right + 1, cuboid.right + 2),
          Interval(cuboid.top, cuboid.bottom),
          Interval(cuboid.front, cuboid.back)
        )
      !cuboid.overlaps(disjoint)
    )
  }

  test("empty cuboid overlaps nothing") {
    check(forAll(emptyCuboid, arbitrary[Cuboid])((empty, cuboid) =>
      !empty.overlaps(cuboid) && !cuboid.overlaps(empty)
    ))
  }

  test("cuboid overlaps when the intersection is non-empty") {
    check((c1: Cuboid, c2: Cuboid) => c1.overlaps(c2) == c1.intersect(c2).nonEmpty)
  }

  test("intersect with self is self") {
    check((cuboid: Cuboid) => cuboid.intersect(cuboid) == cuboid)
  }

  test("intersect of disjoint cuboids is empty") {
    check((cuboid: Cuboid) =>
      val disjoint =
        Cuboid(
          Interval(cuboid.right + 1, cuboid.right + 2),
          Interval(cuboid.top, cuboid.bottom),
          Interval(cuboid.front, cuboid.back)
        )
      cuboid.intersect(disjoint).isEmpty
    )
  }

  test("intersect is enclosed by both cuboids") {
    check((c1: Cuboid, c2: Cuboid) =>
      val inter = c1.intersect(c2)
      c1.encloses(inter) && c2.encloses(inter)
    )
  }

  test("intersect contains only points in both cuboids") {
    check((c1: Cuboid, c2: Cuboid) => c1.intersect(c2).forall(p => c1.contains(p) && c2.contains(p)))
  }

  test("diff with self is empty") {
    check((cuboid: Cuboid) => cuboid.diff(cuboid).isEmpty)
  }

  test("diff of disjoint cuboid is the original cuboid") {
    val gen =
      for
        cuboid <- arbitrary[Cuboid]
        other <- arbitrary[Cuboid]
        disjoint <- Gen.oneOf(
          other.translate(Point3(cuboid.right + 1 - other.left, 0, 0)),
          other.translate(Point3(cuboid.left - 1 - other.right, 0, 0)),
          other.translate(Point3(0, cuboid.bottom + 1 - other.top, 0)),
          other.translate(Point3(0, cuboid.top - 1 - other.bottom, 0)),
          other.translate(Point3(0, 0, cuboid.back + 1 - other.front)),
          other.translate(Point3(0, 0, cuboid.front - 1 - other.back)),
        )
      yield (cuboid, disjoint)
    check(forAll(gen)((cuboid, disjoint) => cuboid.diff(disjoint) == Seq(cuboid)))
  }

  test("diff is enclosed by original cuboid") {
    check((c1: Cuboid, c2: Cuboid) => c1.diff(c2).forall(c1.encloses))
  }

  test("diff does not overlap the removed cuboid") {
    check((c1: Cuboid, c2: Cuboid) => c1.diff(c2).forall(!_.overlaps(c2)))
  }

  test("diff cuboids do not overlap each other") {
    check((c1: Cuboid, c2: Cuboid) => c1.diff(c2).pairs.forall(!_.overlaps(_)))
  }

  test("diff contains the points not in the removed cuboid") {
    check((c1: Cuboid, c2: Cuboid) => c1.diff(c2).flatMap(_.toSeq).toSet == c1.filterNot(c2.contains).toSet)
  }

  test("diff of an empty cuboid is empty") {
    check(forAll(emptyCuboid, arbitrary[Cuboid])((empty, cuboid) => empty.diff(cuboid).isEmpty))
  }

  test("clamp returns a point in the cuboid") {
    check((cuboid: Cuboid, point: Point3) => cuboid.contains(cuboid.clamp(point)))
  }

  test("clamp of point inside cuboid is identity") {
    check((cuboid: Cuboid) => cuboid.forall(p => cuboid.clamp(p) == p))
  }

  test("wrap returns a point in the cuboid") {
    check((cuboid: Cuboid, point: Point3) => cuboid.contains(cuboid.wrap(point)))
  }

  test("wrap of point inside cuboid is identity") {
    check((cuboid: Cuboid) => cuboid.forall(p => cuboid.wrap(p) == p))
  }

  test("wrap x coordinate wraps toroidally") {
    check((cuboid: Cuboid, point: Point3) =>
      ((cuboid.wrap(point).x - cuboid.left) +% cuboid.width) == ((point.x - cuboid.left) +% cuboid.width)
    )
  }

  test("wrap y coordinate wraps toroidally") {
    check((cuboid: Cuboid, point: Point3) =>
      ((cuboid.wrap(point).y - cuboid.top) +% cuboid.height) == ((point.y - cuboid.top) +% cuboid.height)
    )
  }

  test("wrap z coordinate wraps toroidally") {
    check((cuboid: Cuboid, point: Point3) =>
      ((cuboid.wrap(point).z - cuboid.front) +% cuboid.depth) == ((point.z - cuboid.front) +% cuboid.depth)
    )
  }

  test("xy projects every point") {
    check((cuboid: Cuboid) => cuboid.xy.toSet == cuboid.map(_.xy).toSet)
  }

  test("xy size times depth is size") {
    check((cuboid: Cuboid) => cuboid.xy.size * cuboid.depth == cuboid.size)
  }

  test("xz projects every point") {
    check((cuboid: Cuboid) => cuboid.xz.toSet == cuboid.map(_.xz).toSet)
  }

  test("xz size times height is size") {
    check((cuboid: Cuboid) => cuboid.xz.size * cuboid.height == cuboid.size)
  }

  test("yz projects every point") {
    check((cuboid: Cuboid) => cuboid.yz.toSet == cuboid.map(_.yz).toSet)
  }

  test("yz size times width is size") {
    check((cuboid: Cuboid) => cuboid.yz.size * cuboid.width == cuboid.size)
  }
