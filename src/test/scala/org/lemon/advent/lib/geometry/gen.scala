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

given [N](using num: Num[N]): Arbitrary[Point3[N]] =
  import num.given
  Arbitrary(Gen.resultOf((x: N, y: N, z: N) => Point3(x, y, z)))

given [N](using num: Num[N]): Shrink[Point3[N]] =
  import num.given
  Shrink { case Point3(x, y, z) => shrink((x, y, z)).map((x, y, z) => Point3(x, y, z)) }

given Arbitrary[Direction] = Arbitrary(Gen.oneOf(Direction.values.toSeq))

given Arbitrary[Orientation] = Arbitrary(Gen.oneOf(Orientation.values.toSeq))

def intervalGen[N](limit: Int)(using num: Num[N]): Gen[Interval[N]] =
  import num.given
  val bound = Gen.choose(-limit, limit).map(fromInt[N])
  for a <- bound; b <- bound yield Interval(a min b, a max b)

given [N](using num: Num[N]): Arbitrary[Interval[N]] = Arbitrary(intervalGen(25))

given [N](using num: Num[N]): Shrink[Interval[N]] =
  import num.given
  Shrink { case Interval(start, end) => shrink((start, end)).map((a, b) => Interval(a min b, a max b)) }

given [N](using num: Num[N]): Arbitrary[Rect[N]] =
  import num.given
  Arbitrary(Gen.resultOf((x: Interval[N], y: Interval[N]) => Rect(x, y)))

given [N](using num: Num[N]): Shrink[Rect[N]] =
  import num.given
  Shrink { case Rect(x, y) => shrink((x, y)).map((x, y) => Rect(x, y)) }

given [N](using num: Num[N]): Arbitrary[Cuboid[N]] =
  import num.given
  val interval = intervalGen[N](8)
  Arbitrary(Gen.zip(interval, interval, interval).map((x, y, z) => Cuboid(x, y, z)))

given [N](using num: Num[N]): Shrink[Cuboid[N]] =
  import num.given
  Shrink { case Cuboid(x, y, z) => shrink((x, y, z)).map((x, y, z) => Cuboid(x, y, z)) }
