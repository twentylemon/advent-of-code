package org.lemon.advent.lib

import org.lemon.advent.*

import org.scalacheck.{Arbitrary, Gen, Prop, Shrink}
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*
import org.scalacheck.Shrink.*

import scala.collection.immutable.NumericRange
import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

class RangeExtensionTest extends UnitTest:
  given Arbitrary[Range] = Arbitrary(for
    i <- Gen.choose(-1000, 1000)
    j <- Gen.choose(-1000, 1000)
    if i != j
  yield i to j by (j - i).sign)

  test("toNumericRange handles empty range") {
    (0 until 0).toNumericRange[Int].isEmpty shouldBe true
  }

  test("toNumericRange converts inclusive Range to NumericRange") {
    check((range: Range) => range.toSet == range.toNumericRange[Int].toSet)
  }

  test("toNumericRange converts exclusive Range to NumericRange") {
    check((range: Range) =>
      val exclusive = range.start until range.end by range.step
      exclusive.toSet == exclusive.toNumericRange[Int].toSet
    )
  }

  test("toInterval converts Range to Interval") {
    check((range: Range) => range.min == range.toInterval.min && range.max == range.toInterval.max)
  }

abstract class TupleExtensionTest[N](using num: Num[N]) extends UnitTest:
  import num.given

  test("toInterval is empty exactly when start > end") {
    check((a: N, b: N) => (a, b).toInterval.isEmpty == (a > b))
  }

  test("toInterval creates interval from tuple") {
    check((a: N, b: N) => (a, b).toInterval.start == a && (a, b).toInterval.end == b)
  }

class IntTupleExtensionTest extends TupleExtensionTest[Int]
class LongTupleExtensionTest extends TupleExtensionTest[Long]
class BigIntTupleExtensionTest extends TupleExtensionTest[BigInt]

abstract class EmptyIntervalTest[N](using num: Num[N]) extends UnitTest:
  import num.given

  test("is empty") {
    Interval.empty[N].isEmpty shouldBe true
  }

  test("not nonEmpty") {
    Interval.empty[N].nonEmpty shouldBe false
  }

  test("has size 0") {
    Interval.empty[N].size shouldBe 0
  }

  test("has knownSize 0") {
    Interval.empty[N].knownSize shouldBe 0
  }

  test("sums to 0") {
    val sum: N = Interval.empty[N].sum
    sum shouldBe `0`[N]
  }

  test("has length 0") {
    Interval.empty[N].length shouldBe `0`[N]
  }

  test("contains nothing") {
    check((n: N) => !Interval.empty[N].contains(n))
  }

  test("containsSlice empty interval") {
    Interval.empty[N].containsSlice(Interval.empty[N]) shouldBe true
  }

  test("does not containsSlice non-empty interval") {
    check((n: N) => !Interval.empty[N].containsSlice(Interval(n, n)))
  }

  test("head throws NoSuchElementException") {
    a[NoSuchElementException] should be thrownBy Interval.empty[N].head
  }

  test("headOption is None") {
    Interval.empty[N].headOption shouldBe None
  }

  test("last throws NoSuchElementException") {
    a[NoSuchElementException] should be thrownBy Interval.empty[N].last
  }

  test("lastOption is None") {
    Interval.empty[N].lastOption shouldBe None
  }

  test("min throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty[N].min
  }

  test("minOption is None") {
    Interval.empty[N].minOption shouldBe None
  }

  test("max throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty[N].max
  }

  test("midpoint throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty[N].midpoint
  }

  test("maxOption is None") {
    Interval.empty[N].maxOption shouldBe None
  }

  test("iterator is empty") {
    Interval.empty[N].iterator.isEmpty shouldBe true
  }

  test("indices is empty") {
    Interval.empty[N].indices.isEmpty shouldBe true
  }

  test("tail throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty[N].tail
  }

  test("init throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty[N].init
  }

  test("tails only contains the empty interval") {
    Interval.empty[N].tails.toSeq shouldBe Seq(Interval.empty[N])
  }

  test("inits only contains the empty interval") {
    Interval.empty[N].inits.toSeq shouldBe Seq(Interval.empty[N])
  }

  test("slice returns empty") {
    check((from: N, until: N) => Interval.empty[N].slice(from, until).isEmpty)
  }

  test("take returns empty") {
    check((n: N) => Interval.empty[N].take(n).isEmpty)
  }

  test("takeRight returns empty") {
    check((n: N) => Interval.empty[N].takeRight(n).isEmpty)
  }

  test("drop returns empty") {
    check((n: N) => Interval.empty[N].drop(n).isEmpty)
  }

  test("dropRight returns empty") {
    check((n: N) => Interval.empty[N].dropRight(n).isEmpty)
  }

  test("has no halves") {
    Interval.empty[N].halves shouldBe empty
  }

  test("intersects nothing") {
    check((a: N, b: N) => !Interval.empty[N].intersects(Interval(a, b)))
  }

  test("intersect returns empty") {
    check((a: N, b: N) => Interval.empty[N].intersect(Interval(a, b)).isEmpty)
  }

  test("clamp throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty[N].clamp(`0`)
  }

  test("wrap throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty[N].wrap(`0`)
  }

  test("toRange is empty") {
    Interval.empty[N].toRange.isEmpty shouldBe true
  }

  test("toNumericRange is empty") {
    Interval.empty[N].toNumericRange.isEmpty shouldBe true
  }

  test("toString is Interval.empty") {
    Interval.empty[N].toString shouldBe "Interval.empty"
  }

  test("isInclusive") {
    Interval.empty[N].isInclusive shouldBe true
  }

class IntEmptyIntervalTest extends EmptyIntervalTest[Int]
class LongEmptyIntervalTest extends EmptyIntervalTest[Long]
class BigIntEmptyIntervalTest extends EmptyIntervalTest[BigInt]

abstract class IntervalTest[N](using num: Num[N]) extends UnitTest:
  import num.given

  val intervalGen =
    for
      a <- Gen.chooseNum(num.min + `1`, num.max)
      b <- Gen.chooseNum(a, num.max)
    yield (a, b)

  val rangeIntervalGen =
    for
      start <- Gen.choose(num.min + `1`, num.max)
      size <- Gen.choose(1, (num.toBigInt(num.max) - num.toBigInt(start) + 1).min(Int.MaxValue).toInt)
    yield (start, start + fromInt(size - 1))

  val shortIntervalGen =
    for
      start <- Gen.choose(num.min + fromInt(1000), num.max - fromInt(2000))
      size <- Gen.choose(1, 1000)
    yield (start, start + fromInt(size - 1))

  val edgeIntervalGen =
    for
      size <- Gen.choose(1, 1000)
      start <- Gen.chooseNum(num.min, num.max - fromInt(size - 1))
    yield (start, start + fromInt(size - 1))

  val growableIntervalGen =
    val max = num.toBigInt(num.max)
    for
      start <- Gen.choose(num.min + fromInt(1000), num.max - fromInt(1000))
      size <- Gen.choose(BigInt(1), (max - 1000 - num.toBigInt(start) + 1).min(max - 2000))
    yield (start, start + num.fromBigInt(size - 1))

  def interval(a: N, b: N) = Interval(a, b)
  def range(a: N, b: N) = NumericRange.inclusive(a, b, `1`)
  def small(from: Int, to: Int): Gen[N] = Gen.choose(from, to).map(fromInt)
  given Arbitrary[Range] = Arbitrary(for
    i <- Gen.choose(-10000, 10000)
    j <- Gen.choose(-10000, 10000)
    if i != j
  yield i to j by (j - i).sign)
  given Arbitrary[NumericRange[N]] = Arbitrary(for
    (a, b) <- rangeIntervalGen
    ascending <- arbitrary[Boolean]
  yield if ascending then range(a, b) else NumericRange.inclusive(b, a, `-1`))

  test("apply builds the copy for the type") {
    check((a: N, b: N) =>
      Seq(Interval(a, b), Interval.empty[N], Interval[N](0 to 1), Interval(range(`0`, `1`)))
        .forall(_.getClass.getSimpleName == s"${num.copy}Interval")
    )
  }

  test("a tuple converts to the copy for the type") {
    check((a: N, b: N) =>
      val interval: Interval[N] = (a, b)
      interval == Interval(a, b) && interval.getClass.getSimpleName == s"${num.copy}Interval"
    )
  }

  test("Interval from Range preserves values") {
    check((range: Range) => Interval[N](range).toRange == (range.min to range.max))
  }

  test("Interval from empty Range is empty") {
    check((n: Int) => Interval[N](n until n).isEmpty)
  }

  test("Interval from NumericRange preserves values") {
    check((range: NumericRange[N]) =>
      Interval(range).toNumericRange == NumericRange.inclusive(range.min, range.max, `1`)
    )
  }

  test("Interval from empty NumericRange is empty") {
    check((n: N) => Interval(NumericRange(n, n, `1`)).isEmpty)
  }

  test("Interval rejects Range with step != 1 or -1") {
    check(forAll(arbitrary[Range], Gen.choose(2, 100)) { (range, k) =>
      Prop.throws(classOf[IllegalArgumentException])(Interval[N](range by range.step * k))
    })
  }

  test("Interval rejects NumericRange with step != 1 or -1") {
    check(forAll(arbitrary[NumericRange[N]], Gen.choose(2, 100)) { (range, k) =>
      Prop.throws(classOf[IllegalArgumentException])(Interval(range by range.step * fromInt(k)))
    })
  }

  test("isEmpty matches NumericRange") {
    check(forAll(intervalGen) { (a, b) => interval(a, b).isEmpty == range(a, b).isEmpty })
  }

  test("nonEmpty matches NumericRange") {
    check(forAll(intervalGen) { (a, b) => interval(a, b).nonEmpty == range(a, b).nonEmpty })
  }

  test("size matches NumericRange") {
    check(forAll(rangeIntervalGen) { (a, b) => interval(a, b).size == range(a, b).size })
  }

  test("knownSize matches NumericRange") {
    check(forAll(rangeIntervalGen) { (a, b) => interval(a, b).knownSize == range(a, b).knownSize })
  }

  test("knownSize is -1 when the length doesn't fit in an Int") {
    val intMax = fromInt[N](Int.MaxValue)
    val gen = for a <- Gen.chooseNum(num.min, num.max - intMax); b <- Gen.chooseNum(a + intMax, num.max) yield (a, b)
    check(forAll(gen) { (a, b) => interval(a, b).knownSize == -1 })
  }

  test("sum matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) => interval(a, b).sum == range(a, b).sum })
  }

  test("length matches NumericRange") {
    check(forAll(rangeIntervalGen) { (a, b) => interval(a, b).length == fromInt(range(a, b).length) })
  }

  test("contains matches NumericRange") {
    val gen =
      for
        (a, b) <- rangeIntervalGen
        x <- Gen.oneOf(arbitrary[N], Gen.choose(a, b))
      yield (a, b, x)
    check(forAll(gen) { (a, b, x) => interval(a, b).contains(x) == range(a, b).contains(x) })
  }

  test("contains every value from start to end, however long the interval") {
    val gen = for (a, b) <- intervalGen; x <- Gen.choose(a, b) yield (a, b, x)
    check(forAll(gen) { (a, b, x) => interval(a, b).contains(x) })
  }

  test("containsSlice matches NumericRange") {
    val gen =
      for
        (a, b) <- shortIntervalGen
        c <- Gen.choose(a - fromInt(10), b + fromInt(10))
        d <- Gen.choose(c, b + fromInt(10))
      yield (a, b, c, d)
    check(forAll(gen) { (a, b, c, d) =>
      interval(a, b).containsSlice(interval(c, d)) == range(a, b).containsSlice(range(c, d))
    })
  }

  test("apply matches NumericRange") {
    val gen =
      for
        (a, b) <- rangeIntervalGen
        i <- Gen.choose(0, (b - a).toInt)
      yield (a, b, i)
    check(forAll(gen) { (a, b, i) => interval(a, b)(fromInt(i)) == range(a, b)(i) })
  }

  test("apply throws IndexOutOfBoundsException outside the interval") {
    val gen =
      for
        (a, b) <- shortIntervalGen
        i <- Gen.oneOf(Gen.choose(-5, -1), Gen.choose((b - a).toInt + 1, (b - a).toInt + 5))
      yield (a, b, i)
    check(forAll(gen) { (a, b, i) => Prop.throws(classOf[IndexOutOfBoundsException])(interval(a, b)(fromInt(i))) })
  }

  test("head matches NumericRange") {
    check(forAll(intervalGen) { (a, b) => interval(a, b).head == range(a, b).head })
  }

  test("headOption matches NumericRange") {
    check(forAll(intervalGen) { (a, b) => interval(a, b).headOption == range(a, b).headOption })
  }

  test("last matches NumericRange") {
    check(forAll(rangeIntervalGen) { (a, b) => interval(a, b).last == range(a, b).last })
  }

  test("lastOption matches NumericRange") {
    check(forAll(rangeIntervalGen) { (a, b) => interval(a, b).lastOption == range(a, b).lastOption })
  }

  test("min matches NumericRange") {
    check(forAll(rangeIntervalGen) { (a, b) => interval(a, b).min == range(a, b).min })
  }

  test("minOption matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) => interval(a, b).minOption == range(a, b).minOption })
  }

  test("max matches NumericRange") {
    check(forAll(rangeIntervalGen) { (a, b) => interval(a, b).max == range(a, b).max })
  }

  test("maxOption matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) => interval(a, b).maxOption == range(a, b).maxOption })
  }

  test("midpoint matches the middle of NumericRange, rounding down") {
    check(forAll(rangeIntervalGen) { (a, b) => interval(a, b).midpoint == range(a, b)((range(a, b).length - 1) / 2) })
  }

  test("iterator matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) => interval(a, b).iterator.toSeq == range(a, b).iterator.toSeq })
  }

  test("iterator throws NoSuchElementException after the end") {
    check((a: N, n: Byte) =>
      n >= 0 ==> {
        val b = a + fromInt(n)
        val it = interval(a, b).iterator
        it.toSeq == range(a, b) && Prop.throws(classOf[NoSuchElementException])(it.next())
      }
    )
  }

  test("reverseIterator matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) => interval(a, b).reverseIterator.toSeq == range(a, b).reverse })
  }

  test("reverseIterator throws NoSuchElementException after the start") {
    check((a: N, n: Byte) =>
      n >= 0 ==> {
        val b = a + fromInt(n)
        val it = interval(a, b).reverseIterator
        it.toSeq == range(a, b).reverse && Prop.throws(classOf[NoSuchElementException])(it.next())
      }
    )
  }

  test("indices matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) => interval(a, b).indices.toSeq == range(a, b).indices.map(fromInt[N]) })
  }

  test("slice matches NumericRange") {
    val gen =
      for
        (a, b) <- edgeIntervalGen
        from <- Gen.choose(-5, (b - a).toInt + 5)
        until <- Gen.choose(-5, (b - a).toInt + 5)
      yield (a, b, from, until)
    check(forAll(gen) { (a, b, from, until) =>
      interval(a, b).slice(fromInt[N](from), fromInt[N](until)).toSeq == range(a, b).slice(from, until).toSeq
    })
  }

  test("take matches NumericRange") {
    val gen =
      for
        (a, b) <- edgeIntervalGen
        n <- Gen.choose(-5, (b - a).toInt + 5)
      yield (a, b, n)
    check(forAll(gen) { (a, b, n) => interval(a, b).take(fromInt[N](n)).toSeq == range(a, b).take(n).toSeq })
  }

  test("takeRight matches NumericRange") {
    val gen =
      for
        (a, b) <- edgeIntervalGen
        n <- Gen.choose(-5, (b - a).toInt + 5)
      yield (a, b, n)
    check(forAll(gen) { (a, b, n) => interval(a, b).takeRight(fromInt[N](n)).toSeq == range(a, b).takeRight(n).toSeq })
  }

  test("drop matches NumericRange") {
    val gen =
      for
        (a, b) <- edgeIntervalGen
        n <- Gen.choose(-5, (b - a).toInt + 5)
      yield (a, b, n)
    check(forAll(gen) { (a, b, n) => interval(a, b).drop(fromInt[N](n)).toSeq == range(a, b).drop(n).toSeq })
  }

  test("dropRight matches NumericRange") {
    val gen =
      for
        (a, b) <- edgeIntervalGen
        n <- Gen.choose(-5, (b - a).toInt + 5)
      yield (a, b, n)
    check(forAll(gen) { (a, b, n) => interval(a, b).dropRight(fromInt[N](n)).toSeq == range(a, b).dropRight(n).toSeq })
  }

  test("splitAt matches NumericRange") {
    val gen =
      for
        (a, b) <- shortIntervalGen
        n <- Gen.choose(-5, (b - a).toInt + 5)
      yield (a, b, n)
    check(forAll(gen) { (a, b, n) =>
      val (il, ir) = interval(a, b).splitAt(fromInt[N](n))
      val (rl, rr) = range(a, b).splitAt(n)
      il.toSeq == rl.toSeq && ir.toSeq == rr.toSeq
    })
  }

  test("halves are non-empty") {
    check(forAll(intervalGen) { (a, b) => interval(a, b).halves.forall(_.nonEmpty) })
  }

  test("there are at most 2 halves") {
    check(forAll(intervalGen) { (a, b) => interval(a, b).halves.size <= 2 })
  }

  test("the union of the halves is the interval") {
    check(forAll(intervalGen) { (a, b) =>
      interval(a, b).halves.foldLeft(Diet.empty[N])(_ + _) == Diet(interval(a, b))
    })
  }

  test("the first half ends before the second starts") {
    check(forAll(intervalGen) { (a, b) =>
      interval(a, b).halves match
        case Seq(first, second) => first.end < second.start
        case _ => true
    })
  }

  test("the first half is the same length as the second, or one longer") {
    check(forAll(intervalGen) { (a, b) =>
      interval(a, b).halves match
        case Seq(first, second) => first.length == second.length || first.length == second.length + `1`
        case Seq(only) => only.length == `1`
        case _ => false
    })
  }

  val predicateGen: Gen[(N, N, N => Boolean)] =
    for
      (a, b) <- shortIntervalGen
      below = Gen.choose(a - `1`, b + `1`).map(k => (x: N) => x < k)
      p <- Gen.oneOf(below, arbitrary[BigInt => Boolean].map(p => (x: N) => p(num.toBigInt(x))))
    yield (a, b, p)

  test("segmentLength matches NumericRange") {
    val gen = for (a, b, p) <- predicateGen; from <- Gen.chooseNum(-1, (b - a).toInt + 2) yield (a, b, p, from)
    check(forAll(gen) { (a, b, p, from) =>
      interval(a, b).segmentLength(p, fromInt(from)) == fromInt(range(a, b).segmentLength(p, from))
    })
  }

  test("indexWhere matches NumericRange") {
    val gen = for (a, b, p) <- predicateGen; from <- Gen.chooseNum(-1, (b - a).toInt + 2) yield (a, b, p, from)
    check(forAll(gen) { (a, b, p, from) =>
      interval(a, b).indexWhere(p, fromInt(from)) == fromInt(range(a, b).indexWhere(p, from))
    })
  }

  test("takeWhile matches NumericRange") {
    check(forAll(predicateGen) { (a, b, p) => interval(a, b).takeWhile(p).toSeq == range(a, b).takeWhile(p) })
  }

  test("dropWhile matches NumericRange") {
    check(forAll(predicateGen) { (a, b, p) => interval(a, b).dropWhile(p).toSeq == range(a, b).dropWhile(p) })
  }

  test("span matches NumericRange") {
    check(forAll(predicateGen) { (a, b, p) =>
      val (taken, dropped) = interval(a, b).span(p)
      (taken.toSeq, dropped.toSeq) == range(a, b).span(p)
    })
  }

  test("tail matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) => interval(a, b).tail.toSeq == range(a, b).tail.toSeq })
  }

  test("init matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) => interval(a, b).init.toSeq == range(a, b).init.toSeq })
  }

  test("tails matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) =>
      interval(a, b).tails.map(i => range(i.start, i.end)).toSeq == range(a, b).tails.toSeq
    })
  }

  test("inits matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) =>
      interval(a, b).inits.map(i => range(i.start, i.end)).toSeq == range(a, b).inits.toSeq
    })
  }

  test("indexOf matches NumericRange") {
    val gen =
      for (a, b) <- shortIntervalGen; x <- Gen.oneOf(arbitrary[N], Gen.choose(a - fromInt(5), b + fromInt(5)))
      yield (a, b, x)
    check(forAll(gen) { (a, b, x) => interval(a, b).indexOf(x) == fromInt(range(a, b).indexOf(x)) })
  }

  test("lastIndexOf matches NumericRange") {
    val gen =
      for (a, b) <- shortIntervalGen; x <- Gen.oneOf(arbitrary[N], Gen.choose(a - fromInt(5), b + fromInt(5)))
      yield (a, b, x)
    check(forAll(gen) { (a, b, x) => interval(a, b).lastIndexOf(x) == fromInt(range(a, b).lastIndexOf(x)) })
  }

  test("isDefinedAt matches NumericRange") {
    val gen =
      for
        (a, b) <- shortIntervalGen
        i <- Gen.choose(-5, (b - a).toInt + 5)
      yield (a, b, i)
    check(forAll(gen) { (a, b, i) => interval(a, b).isDefinedAt(fromInt(i)) == range(a, b).isDefinedAt(i) })
  }

  test("toRange roundtrips") {
    val gen =
      for
        a <- Gen.chooseNum(Int.MinValue + 1, Int.MaxValue)
        b <- Gen.chooseNum(a, Int.MaxValue)
      yield (a, b)
    check(forAll(gen) { (a, b) => interval(fromInt(a), fromInt(b)).toRange == (a to b) })
  }

  test("toNumericRange roundtrips") {
    check(forAll(rangeIntervalGen) { (a, b) => interval(a, b).toNumericRange == range(a, b) })
  }

  test("isInclusive is always true") {
    check(forAll(intervalGen) { (a, b) => interval(a, b).isInclusive })
  }

  test("toString formats correctly") {
    check(forAll(intervalGen) { (a, b) => interval(a, b).toString == s"Interval($a..$b)" })
  }

  test("intersects is symmetric") {
    val gen =
      for
        (a, b) <- intervalGen
        (c, d) <- intervalGen
      yield (a, b, c, d)
    check(forAll(gen) { (a, b, c, d) =>
      interval(a, b).intersects(interval(c, d)) == interval(c, d).intersects(interval(a, b))
    })
  }

  test("intersects matches NumericRange") {
    val bound = small(-128, 127)
    check(forAll(bound, bound, bound, bound) { (a, b, c, d) =>
      interval(a, b).intersects(interval(c, d)) == range(a, b).exists(range(c, d).contains)
    })
  }

  test("intersect is symmetric") {
    val gen =
      for
        (a, b) <- intervalGen
        (c, d) <- intervalGen
      yield (a, b, c, d)
    check(forAll(gen) { (a, b, c, d) =>
      interval(a, b).intersect(interval(c, d)) == interval(c, d).intersect(interval(a, b))
    })
  }

  test("intersect of overlapping intervals") {
    val gen =
      for
        (a, b) <- shortIntervalGen
        c <- Gen.choose(a, b)
        d <- Gen.choose(c, b + fromInt(100))
      yield (a, b, c, d)
    check(forAll(gen) { (a, b, c, d) => interval(a, b).intersect(interval(c, d)) == interval(a max c, b min d) })
  }

  test("intersect of disjoint intervals is empty") {
    val gen =
      for
        (a, b) <- shortIntervalGen
        gap <- small(1, 100)
        len <- small(1, 100)
      yield (a, b, b + gap, b + gap + len)
    check(forAll(gen) { (a, b, c, d) => interval(a, b).intersect(interval(c, d)).isEmpty })
  }

  test("ordering matches tuple ordering") {
    val gen = Gen.listOf(intervalGen).map(_.map(interval(_, _)))
    check(forAll(gen) { intervals =>
      intervals.sorted.map(i => (i.start, i.end)) == intervals.map(i => (i.start, i.end)).sorted
    })
  }

  test("shift moves every value") {
    val gen = for (a, b) <- shortIntervalGen; n <- small(-1000, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).shift(n).toSeq == range(a, b).map(_ + n) })
  }

  test("shift keeps the length") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(-1000, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).shift(n).length == Interval(a, b).length })
  }

  test("shift by the opposite amount is the original") {
    check((a: N, b: N, n: N) => Interval(a, b).shift(n).shift(-n) == Interval(a, b))
  }

  test("growStart lowers the start") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growStart(n).start == a - n })
  }

  test("growStart keeps the end") {
    check((a: N, b: N, n: N) => Interval(a, b).growStart(n).end == b)
  }

  test("growStart adds to the length") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growStart(n).length == Interval(a, b).length + n })
  }

  test("growStart encloses the original") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growStart(n).containsSlice(Interval(a, b)) })
  }

  test("drop undoes growStart") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growStart(n).drop(n) == Interval(a, b) })
  }

  test("growEnd raises the end") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growEnd(n).end == b + n })
  }

  test("growEnd keeps the start") {
    check((a: N, b: N, n: N) => Interval(a, b).growEnd(n).start == a)
  }

  test("growEnd adds to the length") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growEnd(n).length == Interval(a, b).length + n })
  }

  test("growEnd encloses the original") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growEnd(n).containsSlice(Interval(a, b)) })
  }

  test("dropRight undoes growEnd") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growEnd(n).dropRight(n) == Interval(a, b) })
  }

  test("expand lowers the start") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).expand(n).start == a - n })
  }

  test("expand raises the end") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).expand(n).end == b + n })
  }

  test("expand adds to the length at both ends") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).expand(n).length == Interval(a, b).length + fromInt[N](2) * n })
  }

  test("expand encloses the original") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).expand(n).containsSlice(Interval(a, b)) })
  }

  test("expand is growStart then growEnd") {
    check((a: N, b: N, n: N) => Interval(a, b).expand(n) == Interval(a, b).growStart(n).growEnd(n))
  }

  test("drop and dropRight undo expand") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).expand(n).drop(n).dropRight(n) == Interval(a, b) })
  }

  test("contract raises the start") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).contract(n).start == a + n })
  }

  test("contract lowers the end") {
    val gen = for (a, b) <- growableIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).contract(n).end == b - n })
  }

  test("contract takes from the length at both ends, down to empty") {
    val gen = for (a, b) <- shortIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) =>
      Interval(a, b).contract(n).length == (Interval(a, b).length - fromInt[N](2) * n).max(`0`)
    })
  }

  test("contract is enclosed by the original") {
    val gen = for (a, b) <- shortIntervalGen; n <- small(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).containsSlice(Interval(a, b).contract(n)) })
  }

  test("contract undoes expand") {
    check((a: N, b: N, n: N) => Interval(a, b).expand(n).contract(n) == Interval(a, b))
  }

  test("clamp lands in the interval") {
    val gen = for (a, b) <- intervalGen; value <- arbitrary[N] yield (a, b, value)
    check(forAll(gen) { (a, b, value) => interval(a, b).contains(interval(a, b).clamp(value)) })
  }

  test("clamp is between the clamped value and any value in the interval") {
    val gen =
      for
        (a, b) <- intervalGen
        inside <- Gen.choose(a, b)
        value <- arbitrary[N]
      yield (a, b, inside, value)
    check(forAll(gen) { (a, b, inside, value) =>
      val clamped = interval(a, b).clamp(value)
      (inside min value) <= clamped && clamped <= (inside max value)
    })
  }

  test("wrap lands in the interval") {
    val gen = for (a, b) <- rangeIntervalGen; value <- arbitrary[N] yield (a, b, value)
    check(forAll(gen) { (a, b, value) => interval(a, b).contains(interval(a, b).wrap(value)) })
  }

  test("wrap keeps the value's remainder modulo the length") {
    val gen =
      for
        (a, b) <- rangeIntervalGen
        (start, min, max) = (num.toBigInt(a), num.toBigInt(num.min), num.toBigInt(num.max))
        value <- Gen.choose((start + min).max(min), (start + max).min(max))
      yield (a, b, num.fromBigInt(value))
    check(forAll(gen) { (a, b, value) =>
      val length = interval(a, b).length
      interval(a, b).wrap(value) +% length == value +% length
    })
  }

  test("intervals equal across numeric types hash equally") {
    check((start: Int, end: Int) =>
      val interval = Interval(fromInt[N](start), fromInt[N](end))
      val others = Seq(Interval(start, end), Interval(start.toLong, end.toLong), Interval(BigInt(start), BigInt(end)))
      others.forall(other => interval == other && interval.## == other.##)
    )
  }

abstract class BoundedIntervalTest[N](using num: Num[N]) extends IntervalTest[N]:
  import num.given

  test("iterator stops at the type's max") {
    check(forAll(Gen.choose(0, 100)) { (n: Int) =>
      // take one extra so an iterator that wraps around fails instead of looping forever
      val start = num.max - fromInt(n)
      interval(start, num.max).iterator.take(n + 2).toSeq == range(start, num.max)
    })
  }

  test("reverseIterator stops at the type's min") {
    check(forAll(Gen.choose(0, 100)) { (n: Int) =>
      val end = num.min + fromInt(n)
      interval(num.min, end).reverseIterator.take(n + 2).toSeq == range(num.min, end).reverse
    })
  }

class BigIntIntervalTest extends IntervalTest[BigInt]
class IntIntervalTest extends BoundedIntervalTest[Int]
class LongIntervalTest extends BoundedIntervalTest[Long]:
  val intSliceGen =
    for
      (a, b) <- shortIntervalGen
      from <- Gen.choose(-5, (b - a).toInt + 5)
      until <- Gen.choose(-5, (b - a).toInt + 5)
    yield (Interval(a, b), from, until)

  test("slice(Int, Int) is slice(Long, Long)") {
    check(forAll(intSliceGen) { (i, from, until) => i.slice(from, until) == i.slice(from.toLong, until.toLong) })
  }

  for
    (name, byInt, byLong) <- Seq[(String, (Interval[Long], Int) => Any, (Interval[Long], Long) => Any)](
      ("take", _.take(_), _.take(_)),
      ("takeRight", _.takeRight(_), _.takeRight(_)),
      ("drop", _.drop(_), _.drop(_)),
      ("dropRight", _.dropRight(_), _.dropRight(_)),
      ("splitAt", _.splitAt(_), _.splitAt(_)),
    )
  do
    test(s"$name(Int) is $name(Long)") {
      check(forAll(intSliceGen) { (i, n, _) => byInt(i, n) == byLong(i, n.toLong) })
    }
