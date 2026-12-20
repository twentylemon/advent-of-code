package org.lemon.advent.lib.geometry

import org.lemon.advent.*
import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

import org.scalacheck.*
import org.scalacheck.Prop.*

import scala.math.Integral.Implicits.*

abstract class SeqExtensionsTest[N](using num: Num[N]) extends UnitTest:
  import num.given

  given Arbitrary[Seq[Point[N]]] =
    Arbitrary(Gen.chooseNum(3, 10).flatMap(Gen.listOfN(_, Arbitrary.arbitrary[Point[N]])))

  def geometricArea(rect: Rect[N]) = (rect.right - rect.left) * (rect.bottom - rect.top)

  test("shoelaceArea of rectangle matches geometric area") {
    check((rect: Rect[N]) => rect.corners.shoelaceArea == geometricArea(rect))
  }

  test("shoelaceArea of right triangle is half base times height") {
    check((rect: Rect[N]) =>
      val triangle = Seq(rect.topLeft, rect.topRight, rect.bottomLeft)
      triangle.shoelaceArea == geometricArea(rect) / fromInt(2)
    )
  }

  test("shoelaceArea scales by k^2 when coordinates scale by k") {
    given Arbitrary[Int] = Arbitrary(Gen.chooseNum(1, 10))
    given Arbitrary[Seq[Point[N]]] = Arbitrary(for
      w <- Gen.chooseNum(2, 100)
      h <- Gen.chooseNum(2, 100)
      cutW <- Gen.chooseNum(1, w - 1)
      cutH <- Gen.chooseNum(1, h - 1)
      corners = Seq((0, 0), (w, 0), (w, h - cutH), (w - cutW, h - cutH), (w - cutW, h), (0, h))
    yield corners.map((x, y) => Point(fromInt(x), fromInt(y))))
    check((polygon: Seq[Point[N]], scale: Int) =>
      val k = fromInt[N](scale)
      polygon.map(_ * k).shoelaceArea == polygon.shoelaceArea * k * k
    )
  }

  test("shoelaceArea of arbitrary polygon is invariant to translation") {
    check((polygon: Seq[Point[N]], shift: Point[N]) =>
      polygon.shoelaceArea == polygon.map(_ + shift).shoelaceArea
    )
  }

  test("shoelaceArea of arbitrary polygon is invariant to winding order") {
    check((polygon: Seq[Point[N]]) => polygon.shoelaceArea == polygon.reverse.shoelaceArea)
  }

  test("shoelaceArea of arbitrary polygon is invariant to starting vertex") {
    check((polygon: Seq[Point[N]], rotation: Int) =>
      val n = (rotation % polygon.size).abs
      polygon.shoelaceArea == (polygon.drop(n) ++ polygon.take(n)).shoelaceArea
    )
  }

class IntSeqExtensionsTest extends SeqExtensionsTest[Int]
class LongSeqExtensionsTest extends SeqExtensionsTest[Long]
class BigIntSeqExtensionsTest extends SeqExtensionsTest[BigInt]
