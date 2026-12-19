package org.lemon.advent.lib.geometry

import org.lemon.advent.*
import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

import org.scalacheck.{Arbitrary, Gen, Shrink}
import org.scalacheck.Shrink.*

import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

given [N](using num: Num[N]): Arbitrary[Point[N]] =
  import num.given
  Arbitrary(Gen.resultOf((x: N, y: N) => Point(x, y)))

given [N](using num: Num[N]): Shrink[Point[N]] =
  import num.given
  Shrink { case Point(x, y) => shrink((x, y)).map(Point(_, _)) }

given Arbitrary[Point3[Int]] = Arbitrary(Gen.resultOf((x: Int, y: Int, z: Int) => Point3(x, y, z)))
given Shrink[Point3[Int]] = Shrink { case Point3(x, y, z) => shrink((x, y, z)).map((x, y, z) => Point3(x, y, z)) }

given Arbitrary[Direction] = Arbitrary(Gen.oneOf(Direction.values.toSeq))

given Arbitrary[Orientation] = Arbitrary(Gen.oneOf(Orientation.values.toSeq))

given [N](using num: Num[N]): Arbitrary[Rect[N]] =
  import num.given
  val bound = Gen.choose(-25, 25).map(fromInt[N])
  val interval = for a <- bound; b <- bound yield Interval(a min b, a max b)
  Arbitrary(Gen.zip(interval, interval).map((x, y) => Rect(x, y)))

given [N](using num: Num[N]): Shrink[Rect[N]] =
  import num.given
  Shrink { case Rect(x, y) =>
    shrink((x.start, x.end, y.start, y.end))
      .filter((left, right, top, bottom) => left <= right && top <= bottom)
      .map((left, right, top, bottom) => Rect(left, right, top, bottom))
  }

given Arbitrary[Cuboid[Int]] =
  val bound = Gen.choose(-12, 12)
  val interval = for a <- bound; b <- bound yield Interval(a min b, a max b)
  Arbitrary(Gen.zip(interval, interval, interval).map((x, y, z) => Cuboid(x, y, z)))

given Shrink[Cuboid[Int]] = Shrink { case Cuboid(x, y, z) =>
  shrink((x.start, x.end, y.start, y.end, z.start, z.end))
    .filter((x1, x2, y1, y2, z1, z2) => x1 <= x2 && y1 <= y2 && z1 <= z2)
    .map((x1, x2, y1, y2, z1, z2) => Cuboid(Interval(x1, x2), Interval(y1, y2), Interval(z1, z2)))
}
