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
  Arbitrary(Gen.resultOf(Point(_: N, _: N)))

given [N](using num: Num[N]): Shrink[Point[N]] =
  import num.given
  Shrink { case Point(x, y) => shrink((x, y)).map(Point(_, _)) }

given [N](using num: Num[N]): Arbitrary[Point3[N]] =
  import num.given
  Arbitrary(Gen.resultOf(Point3(_: N, _: N, _: N)))

given [N](using num: Num[N]): Shrink[Point3[N]] =
  import num.given
  Shrink { case Point3(x, y, z) => shrink((x, y, z)).map(Point3(_, _, _)) }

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
  Arbitrary(Gen.resultOf(Rect(_: Interval[N], _: Interval[N])))

given [N](using num: Num[N]): Shrink[Rect[N]] =
  import num.given
  Shrink { case Rect(x, y) => shrink((x, y)).map(Rect(_, _)) }

given [N](using num: Num[N]): Arbitrary[Cuboid[N]] =
  import num.given
  val interval = intervalGen[N](8)
  Arbitrary(Gen.zip(interval, interval, interval).map(Cuboid(_, _, _)))

given [N](using num: Num[N]): Shrink[Cuboid[N]] =
  import num.given
  Shrink { case Cuboid(x, y, z) => shrink((x, y, z)).map(Cuboid(_, _, _)) }
