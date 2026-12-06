package org.lemon.advent.lib

import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Gen.*
import org.scalacheck.Prop.*
import org.lemon.advent.*

class CollectionsTest extends UnitTest:

  test("iterator nth is the element at that index") {
    val gen = for xs <- nonEmptyListOf(arbitrary[Int]); n <- chooseNum(0, xs.size - 1) yield (xs, n)
    check(forAll(gen) { (xs, n) => xs.iterator.nth(n) == xs(n) })
  }

  test("iterator nth throws IndexOutOfBoundsException for a negative index") {
    check(forAll(arbitrary[List[Int]], chooseNum(Int.MinValue, -1)) { (xs, n) =>
      Prop.throws(classOf[IndexOutOfBoundsException])(xs.iterator.nth(n))
    })
  }

  test("iterator nthOption matches lift") {
    val gen = for xs <- arbitrary[List[Int]]; n <- chooseNum(-1, xs.size) yield (xs, n)
    check(forAll(gen) { (xs, n) => xs.iterator.nthOption(n) == xs.lift(n) })
  }

  test("iterator last is the last element") {
    check(forAll(nonEmptyListOf(arbitrary[Int])) { xs => xs.iterator.last == xs.last })
  }

  test("cartesianProduct pairs every element of one with every element of the other") {
    check((xs: List[Int], ys: List[String]) => xs.cartesianProduct(ys).toSeq == xs.flatMap(x => ys.map((x, _))))
  }

  test("pairs is equal to stdlib combinations(2) of a set") {
    check((xs: Set[Int]) =>
      val pair = xs.pairs.toSeq.sorted
      val combo = xs.toSeq.combinations(2).map { case Seq(a, b) => (a, b) }.toSeq.sorted
      pair == combo
    )
  }

  test("triples is equal to stdlib combinations(3) of a set") {
    check((xs: Set[Int]) =>
      val trip = xs.triples.toSeq.sorted
      val combo = xs.toSeq.combinations(3).map { case Seq(a, b, c) => (a, b, c) }.toSeq.sorted
      trip == combo
    )
  }

  test("sliding2 is equivalent to sliding(2) with singletons removed") {
    check((xs: Seq[Int]) => xs.sliding(2).collect { case Seq(a, b) => (a, b) }.toSeq == xs.sliding2.toSeq)
  }

  test("iterator sliding2 is equivalent to sliding(2) with singletons removed") {
    check((xs: Seq[Int]) =>
      xs.iterator.sliding(2).collect { case Seq(a, b) => (a, b) }.toSeq == xs.iterator.sliding2.toSeq
    )
  }

  test("sliding3 is equivalent to sliding(3) with partial windows removed") {
    check((xs: Seq[Int]) =>
      xs.sliding(3).collect { case Seq(a, b, c) => (a, b, c) }.toSeq == xs.sliding3.toSeq
    )
  }

  test("iterator sliding3 is equivalent to sliding(3) with partial windows removed") {
    check((xs: Seq[Int]) =>
      xs.iterator.sliding(3).collect { case Seq(a, b, c) => (a, b, c) }.toSeq == xs.iterator.sliding3.toSeq
    )
  }

  test("sliding4 is equivalent to sliding(4) with partial windows removed") {
    check((xs: Seq[Int]) =>
      xs.sliding(4).collect { case Seq(a, b, c, d) => (a, b, c, d) }.toSeq == xs.sliding4.toSeq
    )
  }

  test("iterator sliding4 is equivalent to sliding(4) with partial windows removed") {
    check((xs: Seq[Int]) =>
      xs.iterator.sliding(4).collect { case Seq(a, b, c, d) => (a, b, c, d) }.toSeq == xs.iterator.sliding4.toSeq
    )
  }

  test("frequencies counts match elements") {
    check((it: Iterable[Int]) =>
      val freq = it.frequencies
      it.forall(elem => freq(elem) == it.count(_ == elem))
    )
  }

  test("frequencies keys are exactly the distinct elements") {
    check((it: Iterable[Int]) => it.frequencies.keySet == it.toSet)
  }

  test("keyOf finds a key mapped to the value") {
    check((map: Map[Int, Boolean], value: Boolean) => map.keyOf(value).map(map) == map.values.find(_ == value))
  }

  test("keysOf holds exactly the keys mapped to the value") {
    check((map: Map[Int, Boolean], value: Boolean) =>
      val keys = map.keysOf(value)
      keys.forall(map.get(_).contains(value)) && map.forall((k, v) => v != value || keys.contains(k))
    )
  }

  test("keysOf agrees with keyOf") {
    check((map: Map[Int, Boolean], value: Boolean) =>
      val keys = map.keysOf(value)
      map.keyOf(value).fold(keys.isEmpty)(keys.contains)
    )
  }

  test("split matches String#split") {
    val gen =
      for
        delim <- alphaNumChar
        repeat <- choose(1, 10)
        parts <- listOf(stringOf(alphaNumChar.suchThat(_ != delim)))
      yield (parts.mkString(delim.toString.repeat(repeat)), delim)

    check(forAll(gen) { (str: String, delim: Char) =>
      val expected = str.split(delim.toString).toList
      val splitResult = str.toList.map(_.toString).split(delim.toString)
      val actual = splitResult.map(_.mkString).toList
      actual == expected
    })
  }
