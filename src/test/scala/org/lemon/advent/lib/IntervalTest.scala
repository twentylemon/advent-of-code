package org.lemon.advent.lib

import org.lemon.advent.*

import org.scalacheck.{Arbitrary, Gen, Prop, Shrink}
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*
import org.scalacheck.Shrink.*

import scala.collection.immutable.NumericRange

class RangeExtensionTest extends UnitTest:
  given Arbitrary[Range] = Arbitrary(for
    i <- Gen.choose(-10000, 10000)
    j <- Gen.choose(-10000, 10000)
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

class TupleExtensionTest extends UnitTest:
  test("toInterval creates empty interval when start > end") {
    check((a: Long, b: Long) => a > b ==> (a, b).toInterval.isEmpty)
  }

  test("toInterval creates interval from tuple") {
    check((a: Long, b: Long) => a <= b ==> { (a, b).toInterval.start == a && (a, b).toInterval.end == b })
  }

class EmptyIntervalTest extends UnitTest:
  test("is empty") {
    Interval.empty.isEmpty shouldBe true
  }

  test("not nonEmpty") {
    Interval.empty.nonEmpty shouldBe false
  }

  test("has size 0") {
    Interval.empty.size shouldBe 0
  }

  test("has knownSize 0") {
    Interval.empty.knownSize shouldBe 0
  }

  test("sums to 0") {
    val sum: Long = Interval.empty.sum
    sum shouldBe 0
  }

  test("has length 0") {
    Interval.empty.length shouldBe 0
  }

  test("contains nothing") {
    check((n: Long) => !Interval.empty.contains(n))
  }

  test("containsSlice empty interval") {
    Interval.empty.containsSlice(Interval.empty) shouldBe true
  }

  test("does not containsSlice non-empty interval") {
    check((n: Long) => !Interval.empty.containsSlice(Interval(n, n)))
  }

  test("head throws NoSuchElementException") {
    a[NoSuchElementException] should be thrownBy Interval.empty.head
  }

  test("headOption is None") {
    Interval.empty.headOption shouldBe None
  }

  test("last throws NoSuchElementException") {
    a[NoSuchElementException] should be thrownBy Interval.empty.last
  }

  test("lastOption is None") {
    Interval.empty.lastOption shouldBe None
  }

  test("min throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty.min
  }

  test("minOption is None") {
    Interval.empty.minOption shouldBe None
  }

  test("max throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty.max
  }

  test("midpoint throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty.midpoint
  }

  test("maxOption is None") {
    Interval.empty.maxOption shouldBe None
  }

  test("iterator is empty") {
    Interval.empty.iterator.isEmpty shouldBe true
  }

  test("indices is empty") {
    Interval.empty.indices.isEmpty shouldBe true
  }

  test("tail throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty.tail
  }

  test("init throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty.init
  }

  test("tails only contains the empty interval") {
    Interval.empty.tails.toSeq shouldBe Seq(Interval.empty)
  }

  test("inits only contains the empty interval") {
    Interval.empty.inits.toSeq shouldBe Seq(Interval.empty)
  }

  test("slice returns empty") {
    check((from: Int, until: Int) => Interval.empty.slice(from, until).isEmpty)
  }

  test("take returns empty") {
    check((n: Long) => Interval.empty.take(n).isEmpty)
  }

  test("takeRight returns empty") {
    check((n: Long) => Interval.empty.takeRight(n).isEmpty)
  }

  test("drop returns empty") {
    check((n: Long) => Interval.empty.drop(n).isEmpty)
  }

  test("dropRight returns empty") {
    check((n: Long) => Interval.empty.dropRight(n).isEmpty)
  }

  test("has no halves") {
    Interval.empty.halves shouldBe empty
  }

  test("intersects nothing") {
    check((a: Long, b: Long) => !Interval.empty.intersects(Interval(a, b)))
  }

  test("intersect returns empty") {
    check((a: Long, b: Long) => Interval.empty.intersect(Interval(a, b)).isEmpty)
  }

  test("clamp throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty.clamp(0)
  }

  test("wrap throws UnsupportedOperationException") {
    an[UnsupportedOperationException] should be thrownBy Interval.empty.wrap(0)
  }

  test("toRange is empty") {
    Interval.empty.toRange.isEmpty shouldBe true
  }

  test("toNumericRange is empty") {
    Interval.empty.toNumericRange.isEmpty shouldBe true
  }

  test("toString is Interval.empty") {
    Interval.empty.toString shouldBe "Interval.empty"
  }

  test("isInclusive") {
    Interval.empty.isInclusive shouldBe true
  }

class IntervalTest extends UnitTest:
  val intervalGen =
    for
      a <- Gen.chooseNum(Long.MinValue + 1, Long.MaxValue)
      b <- Gen.chooseNum(a, Long.MaxValue)
    yield (a, b)

  val rangeIntervalGen =
    for
      start <- Gen.choose(Long.MinValue + 1, Long.MaxValue)
      size <- Gen.choose(1L, (BigInt(Long.MaxValue) - start + 1).min(Int.MaxValue).toLong)
    yield (start, start + size - 1)

  val shortIntervalGen =
    for
      start <- Gen.choose(Long.MinValue + 10000, Long.MaxValue - 20000)
      size <- Gen.choose(1L, 10000L)
    yield (start, start + size - 1)

  val edgeIntervalGen =
    for
      size <- Gen.choose(1L, 10000L)
      start <- Gen.chooseNum(Long.MinValue, Long.MaxValue - size + 1)
    yield (start, start + size - 1)

  val growableIntervalGen =
    for
      start <- Gen.choose(Long.MinValue + 1000, Long.MaxValue - 1000)
      size <- Gen.choose(1L, (BigInt(Long.MaxValue) - 1000 - start + 1).min(Long.MaxValue - 2000).toLong)
    yield (start, start + size - 1)

  def interval(a: Long, b: Long) = Interval(a, b)
  def range(a: Long, b: Long) = NumericRange.inclusive(a, b, 1L)
  given Arbitrary[Range] = Arbitrary(for
    i <- Gen.choose(-10000, 10000)
    j <- Gen.choose(-10000, 10000)
    if i != j
  yield i to j by (j - i).sign)

  test("Interval from Range preserves values") {
    check((range: Range) => Interval(range).toRange == (range.min to range.max))
  }

  test("Interval from empty Range is empty") {
    Interval(5 until 5).isEmpty shouldBe true
  }

  test("Interval from NumericRange preserves values") {
    check((range: Range) => Interval(range.toNumericRange[Long]).toRange == (range.min to range.max))
  }

  test("Interval from a NumericRange has its bounds, in either direction") {
    check(forAll(intervalGen) { (a, b) =>
      Interval(a to b) == interval(a, b) && Interval(b to a by -1L) == interval(a, b) &&
      (a == b || Interval(a until b) == interval(a, b - 1) && Interval(b until a by -1L) == interval(a + 1, b))
    })
  }

  test("Interval from empty NumericRange is empty") {
    Interval((5 until 5).toNumericRange[Long]).isEmpty shouldBe true
  }

  test("Interval from descending Range normalizes to ascending") {
    val interval = Interval(10 to 5 by -1)
    interval.start shouldBe 5
    interval.end shouldBe 10
  }

  test("Interval rejects Range with step != 1 or -1") {
    check(forAll(arbitrary[Range], Gen.choose(2, 100)) { (range, k) =>
      Prop.throws(classOf[IllegalArgumentException])(Interval(range by range.step * k))
    })
  }

  test("Interval rejects NumericRange with step != 1 or -1") {
    check(forAll(arbitrary[Range], Gen.choose(2, 100)) { (range, k) =>
      Prop.throws(classOf[IllegalArgumentException])(Interval((range by range.step * k).toNumericRange[Long]))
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
    val gen =
      for
        a <- Gen.chooseNum(Long.MinValue, Long.MaxValue - Int.MaxValue)
        b <- Gen.chooseNum(a + Int.MaxValue, Long.MaxValue)
      yield (a, b)
    check(forAll(gen) { (a, b) => interval(a, b).knownSize == -1 })
  }

  test("sum matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) => interval(a, b).sum == range(a, b).sum })
  }

  test("length matches NumericRange") {
    check(forAll(rangeIntervalGen) { (a, b) => interval(a, b).length == range(a, b).length })
  }

  test("contains matches NumericRange") {
    val gen = for (a, b) <- rangeIntervalGen; x <- arbitrary[Long] yield (a, b, x)
    check(forAll(gen) { (a, b, x) => interval(a, b).contains(x) == range(a, b).contains(x) })
  }

  test("containsSlice matches NumericRange") {
    val gen =
      for
        (a, b) <- shortIntervalGen
        c <- Gen.choose(a - 10, b + 10)
        d <- Gen.choose(c, b + 10)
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
    check(forAll(gen) { (a, b, i) => interval(a, b)(i) == range(a, b)(i) })
  }

  test("apply throws IndexOutOfBoundsException outside the interval") {
    val gen =
      for
        (a, b) <- shortIntervalGen
        i <- Gen.oneOf(Gen.choose(-5, -1), Gen.choose((b - a + 1).toInt, (b - a + 5).toInt))
      yield (a, b, i)
    check(forAll(gen) { (a, b, i) => Prop.throws(classOf[IndexOutOfBoundsException])(interval(a, b)(i)) })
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
    check((a: Long, n: Byte) =>
      n >= 0 ==> {
        val it = interval(a, a + n).iterator
        it.toSeq == range(a, a + n) && Prop.throws(classOf[NoSuchElementException])(it.next())
      }
    )
  }

  test("reverseIterator matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) => interval(a, b).reverseIterator.toSeq == range(a, b).reverse })
  }

  test("reverseIterator throws NoSuchElementException after the start") {
    check((a: Long, n: Byte) =>
      n >= 0 ==> {
        val it = interval(a, a + n).reverseIterator
        it.toSeq == range(a, a + n).reverse && Prop.throws(classOf[NoSuchElementException])(it.next())
      }
    )
  }

  test("indices matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) => interval(a, b).indices.toSeq == range(a, b).indices.toSeq })
  }

  test("slice matches NumericRange") {
    val gen =
      for
        (a, b) <- edgeIntervalGen
        from <- Gen.choose(-5, (b - a + 5).toInt)
        until <- Gen.choose(-5, (b - a + 5).toInt)
      yield (a, b, from, until)
    check(forAll(gen) { (a, b, from, until) =>
      interval(a, b).slice(from, until).toSeq == range(a, b).slice(from, until).toSeq
    })
  }

  test("take matches NumericRange") {
    val gen =
      for
        (a, b) <- edgeIntervalGen
        n <- Gen.choose(-5, (b - a + 5).toInt)
      yield (a, b, n)
    check(forAll(gen) { (a, b, n) => interval(a, b).take(n).toSeq == range(a, b).take(n).toSeq })
  }

  test("takeRight matches NumericRange") {
    val gen =
      for
        (a, b) <- edgeIntervalGen
        n <- Gen.choose(-5, (b - a + 5).toInt)
      yield (a, b, n)
    check(forAll(gen) { (a, b, n) => interval(a, b).takeRight(n).toSeq == range(a, b).takeRight(n).toSeq })
  }

  test("drop matches NumericRange") {
    val gen =
      for
        (a, b) <- edgeIntervalGen
        n <- Gen.choose(-5, (b - a + 5).toInt)
      yield (a, b, n)
    check(forAll(gen) { (a, b, n) => interval(a, b).drop(n).toSeq == range(a, b).drop(n).toSeq })
  }

  test("dropRight matches NumericRange") {
    val gen =
      for
        (a, b) <- edgeIntervalGen
        n <- Gen.choose(-5, (b - a + 5).toInt)
      yield (a, b, n)
    check(forAll(gen) { (a, b, n) => interval(a, b).dropRight(n).toSeq == range(a, b).dropRight(n).toSeq })
  }

  test("splitAt matches NumericRange") {
    val gen =
      for
        (a, b) <- shortIntervalGen
        n <- Gen.choose(-5, (b - a + 5).toInt)
      yield (a, b, n)
    check(forAll(gen) { (a, b, n) =>
      val (il, ir) = interval(a, b).splitAt(n)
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
      interval(a, b).halves.foldLeft(Diet.empty)(_ + _) == Diet(interval(a, b))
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
        case Seq(first, second) => first.length == second.length || first.length == second.length + 1
        case Seq(only) => only.length == 1
        case _ => false
    })
  }

  val predicateGen: Gen[(Long, Long, Long => Boolean)] =
    for
      (a, b) <- shortIntervalGen
      p <- Gen.oneOf(Gen.choose(a - 1, b + 1).map(k => (x: Long) => x < k), arbitrary[Long => Boolean])
    yield (a, b, p)

  test("segmentLength matches NumericRange") {
    val gen = for (a, b, p) <- predicateGen; from <- Gen.chooseNum(-1, (b - a + 2).toInt) yield (a, b, p, from)
    check(forAll(gen) { (a, b, p, from) =>
      interval(a, b).segmentLength(p, from) == range(a, b).segmentLength(p, from)
    })
  }

  test("indexWhere matches NumericRange") {
    val gen = for (a, b, p) <- predicateGen; from <- Gen.chooseNum(-1, (b - a + 2).toInt) yield (a, b, p, from)
    check(forAll(gen) { (a, b, p, from) => interval(a, b).indexWhere(p, from) == range(a, b).indexWhere(p, from) })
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
      interval(a, b).tails.map(_.toNumericRange).toSeq == range(a, b).tails.toSeq
    })
  }

  test("inits matches NumericRange") {
    check(forAll(shortIntervalGen) { (a, b) =>
      interval(a, b).inits.map(_.toNumericRange).toSeq == range(a, b).inits.toSeq
    })
  }

  test("indexOf matches NumericRange") {
    val gen = for (a, b) <- shortIntervalGen; x <- Gen.oneOf(arbitrary[Long], Gen.choose(a - 5, b + 5)) yield (a, b, x)
    check(forAll(gen) { (a, b, x) => interval(a, b).indexOf(x) == range(a, b).indexOf(x) })
  }

  test("lastIndexOf matches NumericRange") {
    val gen = for (a, b) <- shortIntervalGen; x <- Gen.oneOf(arbitrary[Long], Gen.choose(a - 5, b + 5)) yield (a, b, x)
    check(forAll(gen) { (a, b, x) => interval(a, b).lastIndexOf(x) == range(a, b).lastIndexOf(x) })
  }

  test("isDefinedAt matches NumericRange") {
    val gen =
      for
        (a, b) <- shortIntervalGen
        i <- Gen.choose(-5, (b - a + 5).toInt)
      yield (a, b, i)
    check(forAll(gen) { (a, b, i) => interval(a, b).isDefinedAt(i) == range(a, b).isDefinedAt(i) })
  }

  test("toRange roundtrips") {
    val gen =
      for
        a <- Gen.chooseNum(Int.MinValue + 1, Int.MaxValue)
        b <- Gen.chooseNum(a, Int.MaxValue)
      yield (a, b)
    check(forAll(gen) { (a, b) => Interval(a, b).toRange == (a to b) })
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
    check((a: Byte, b: Byte, c: Byte, d: Byte) =>
      interval(a, b).intersects(interval(c, d)) == range(a, b).exists(range(c, d).contains)
    )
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
        d <- Gen.choose(c, b + 100)
      yield (a, b, c, d)
    check(forAll(gen) { (a, b, c, d) => interval(a, b).intersect(interval(c, d)) == interval(a max c, b min d) })
  }

  test("intersect of disjoint intervals is empty") {
    val gen =
      for
        (a, b) <- shortIntervalGen
        gap <- Gen.choose(1, 100)
        len <- Gen.choose(1, 100)
      yield (a, b, b + gap, b + gap + len)
    check(forAll(gen) { (a, b, c, d) => interval(a, b).intersect(interval(c, d)).isEmpty })
  }

  test("ordering matches tuple ordering") {
    val gen = Gen.listOf(intervalGen).map(_.map(interval))
    check(forAll(gen) { intervals =>
      intervals.sorted.map(i => (i.start, i.end)) == intervals.map(i => (i.start, i.end)).sorted
    })
  }

  test("iterator stops at Long.MaxValue") {
    check(forAll(Gen.choose(0, 100)) { (n: Int) =>
      // take one extra so an iterator that wraps around fails instead of looping forever
      Interval(Long.MaxValue - n, Long.MaxValue).iterator.take(n + 2).toSeq == (Long.MaxValue - n to Long.MaxValue)
    })
  }

  test("reverseIterator stops at Long.MinValue") {
    check(forAll(Gen.choose(0, 100)) { (n: Int) =>
      Interval(Long.MinValue, Long.MinValue + n).reverseIterator.take(n + 2).toSeq ==
        (Long.MinValue + n to Long.MinValue by -1)
    })
  }

  test("shift moves every value") {
    val gen = for (a, b) <- shortIntervalGen; n <- Gen.choose(-1000, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).shift(n).toSeq == (a to b).map(_ + n) })
  }

  test("shift keeps the length") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(-1000, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).shift(n).length == Interval(a, b).length })
  }

  test("shift by the opposite amount is the original") {
    check((a: Long, b: Long, n: Long) => Interval(a, b).shift(n).shift(-n) == Interval(a, b))
  }

  test("growStart lowers the start") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growStart(n).start == a - n })
  }

  test("growStart keeps the end") {
    check((a: Long, b: Long, n: Long) => Interval(a, b).growStart(n).end == b)
  }

  test("growStart adds to the length") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growStart(n).length == Interval(a, b).length + n })
  }

  test("growStart encloses the original") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growStart(n).containsSlice(Interval(a, b)) })
  }

  test("drop undoes growStart") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growStart(n).drop(n) == Interval(a, b) })
  }

  test("growEnd raises the end") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growEnd(n).end == b + n })
  }

  test("growEnd keeps the start") {
    check((a: Long, b: Long, n: Long) => Interval(a, b).growEnd(n).start == a)
  }

  test("growEnd adds to the length") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growEnd(n).length == Interval(a, b).length + n })
  }

  test("growEnd encloses the original") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growEnd(n).containsSlice(Interval(a, b)) })
  }

  test("dropRight undoes growEnd") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).growEnd(n).dropRight(n) == Interval(a, b) })
  }

  test("expand lowers the start") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).expand(n).start == a - n })
  }

  test("expand raises the end") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).expand(n).end == b + n })
  }

  test("expand adds to the length at both ends") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).expand(n).length == Interval(a, b).length + 2 * n })
  }

  test("expand encloses the original") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).expand(n).containsSlice(Interval(a, b)) })
  }

  test("expand is growStart then growEnd") {
    check((a: Long, b: Long, n: Long) => Interval(a, b).expand(n) == Interval(a, b).growStart(n).growEnd(n))
  }

  test("drop and dropRight undo expand") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).expand(n).drop(n).dropRight(n) == Interval(a, b) })
  }

  test("contract raises the start") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).contract(n).start == a + n })
  }

  test("contract lowers the end") {
    val gen = for (a, b) <- growableIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).contract(n).end == b - n })
  }

  test("contract takes from the length at both ends, down to empty") {
    val gen = for (a, b) <- shortIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).contract(n).length == (Interval(a, b).length - 2 * n).max(0) })
  }

  test("contract is enclosed by the original") {
    val gen = for (a, b) <- shortIntervalGen; n <- Gen.choose(0, 1000) yield (a, b, n)
    check(forAll(gen) { (a, b, n) => Interval(a, b).containsSlice(Interval(a, b).contract(n)) })
  }

  test("contract undoes expand") {
    check((a: Long, b: Long, n: Long) => Interval(a, b).expand(n).contract(n) == Interval(a, b))
  }

  test("clamp lands in the interval") {
    val gen = for (a, b) <- intervalGen; value <- arbitrary[Long] yield (a, b, value)
    check(forAll(gen) { (a, b, value) => interval(a, b).contains(interval(a, b).clamp(value)) })
  }

  test("clamp is between the clamped value and any value in the interval") {
    val gen =
      for
        (a, b) <- intervalGen
        inside <- Gen.choose(a, b)
        value <- arbitrary[Long]
      yield (a, b, inside, value)
    check(forAll(gen) { (a, b, inside, value) =>
      val clamped = interval(a, b).clamp(value)
      (inside min value) <= clamped && clamped <= (inside max value)
    })
  }

  test("wrap lands in the interval") {
    val gen = for (a, b) <- rangeIntervalGen; value <- arbitrary[Long] yield (a, b, value)
    check(forAll(gen) { (a, b, value) => interval(a, b).contains(interval(a, b).wrap(value)) })
  }

  test("wrap keeps the value's remainder modulo the length") {
    val gen =
      for
        (a, b) <- rangeIntervalGen
        value <- Gen.choose(
          (BigInt(a) + Long.MinValue).max(Long.MinValue).toLong,
          (BigInt(a) + Long.MaxValue).min(Long.MaxValue).toLong
        )
      yield (a, b, value)
    check(forAll(gen) { (a, b, value) =>
      val length = interval(a, b).length
      interval(a, b).wrap(value) +% length == value +% length
    })
  }
