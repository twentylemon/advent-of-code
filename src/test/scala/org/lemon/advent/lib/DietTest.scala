package org.lemon.advent.lib

import org.lemon.advent.*

import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.*
import org.scalacheck.commands.Commands

import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*
import scala.util.Try

abstract class DietTest[N](using num: Num[N]) extends UnitTest:
  import num.given

  test("apply builds the copy for the type") {
    check((n: N, range: Range) =>
      val numericRange = range.toNumericRange[N]
      Seq(
        Diet.empty[N],
        Diet(n),
        Diet(Seq(n)),
        Diet[N](range),
        Diet[N](Seq(range)),
        Diet(numericRange),
        Diet(Seq(numericRange)),
        Diet(Interval(n, n)),
        Diet(Seq(Interval(n, n))),
        Diet(Seq((n, n))),
      ).forall(_.getClass.getSimpleName == s"${num.copy}Diet")
    )
  }

  test("a diet of 100,000 intervals added in increasing order still adds, removes, and counts") {
    val starts = (0 until 100_000).map(i => fromInt[N](2 * i))
    val diet = starts.foldLeft(Diet.empty[N])(_ + _)
    diet.size shouldBe fromInt[N](starts.size)
    (diet - starts.last).size shouldBe fromInt[N](starts.size - 1)
  }

  test("min of an empty diet throws NoSuchElementException") {
    a[NoSuchElementException] should be thrownBy Diet.empty[N].min
  }

  test("max of an empty diet throws NoSuchElementException") {
    a[NoSuchElementException] should be thrownBy Diet.empty[N].max
  }

  test("toString of an empty diet is Diet()") {
    Diet.empty[N].toString shouldBe "Diet()"
  }

  test("toString formats a single value") {
    check((n: N) => Diet(n).toString == s"Diet($n)")
  }

  test("toString formats an interval") {
    check((a: N, b: N) => a != b ==> (Diet(Interval(a min b, a max b)).toString == s"Diet(${a min b}..${a max b})"))
  }

  test("toString formats separate values") {
    val separateValues =
      for
        count <- Gen.choose(2, 10)
        first <- Gen.choose(num.min, num.max - fromInt(1000))
        gaps <- Gen.listOfN(count - 1, Gen.choose(2, 100))
      yield gaps.scanLeft(first)(_ + fromInt(_))
    check(forAll(separateValues) { values => Diet(values).toString == values.sorted.mkString("Diet(", ", ", ")") })
  }

  test("toString formats separate intervals") {
    val separateIntervals =
      for
        count <- Gen.choose(2, 5)
        first <- Gen.choose(num.min, num.max - fromInt(1000))
        specs <- Gen.listOfN(count, for len <- Gen.choose(1, 50); gap <- Gen.choose(2, 100) yield (len, gap))
      yield specs.scanLeft((first, first)) { case ((_, prevEnd), (len, gap)) =>
        val start = prevEnd + fromInt(gap)
        (start, start + fromInt(len - 1))
      }.tail
    check(forAll(separateIntervals) { intervals =>
      Diet(intervals).toString == intervals
        .map((s, e) => if s == e then s.toString else s"$s..$e")
        .mkString("Diet(", ", ", ")")
    })
  }

  class DietCommands(blockSize: N, block: Gen[N]) extends Commands:
    type State = Set[N]
    final class Sut(var diet: Diet[N])

    def first(b: N) = b * blockSize
    def last(b: N) = first(b + `1`) - `1`
    def values(blocks: Interval[N]) = Interval(first(blocks.start), last(blocks.end))
    def blockOf(n: N) = (n - (n +% blockSize)) / blockSize
    def runs(state: State): Seq[(N, N)] =
      state.toSeq.sorted
        .foldLeft(List.empty[(N, N)]) {
          case ((s, e) :: rest, b) if b == e + `1` => (s, b) :: rest
          case (acc, b) => (b, b) :: acc
        }
        .reverse
        .map((s, e) => (first(s), last(e)))

    val blocks =
      val lastBlock = num.max / blockSize
      for
        from <- block
        length <- Gen.choose(0, 20).map(fromInt[N])
        to = if from > lastBlock - length then lastBlock else from + length
        empty <- Gen.prob(0.1)
      yield if empty then Interval(to, from) else Interval(from, to)
    val value = Gen.oneOf(block.map(first), block.map(last), block.flatMap(b => Gen.choose(first(b), last(b))))
    val valueRange =
      for
        a <- value
        b <- value
        empty <- Gen.prob(0.1)
      yield if empty then (a max b, a min b) else (a min b, a max b)

    override def canCreateNewSut(newState: State, initSuts: Iterable[State], runningSuts: Iterable[Sut]) = true
    override def newSut(state: State) =
      Sut(if blockSize == `1` then Diet(state) else Diet(state.toList.map(b => values(Interval(b, b)))))
    override def destroySut(sut: Sut) = ()
    override def initialPreCondition(state: State) = true
    override def genInitialState = Gen.containerOf[Set, N](block)
    override def genCommand(state: State) =
      val commands = Seq(
        blocks.map(Add(_)),
        blocks.map(Remove(_)),
        Gen.listOf(blocks).map(Union(_)),
        Gen.listOf(blocks).map(Intersect(_)),
        Gen.listOf(blocks).map(Diff(_)),
        value.map(Contains(_)),
        valueRange.map(ContainsRange(_, _)),
        Gen.const(IsEmpty),
        Gen.const(NonEmpty),
        Gen.const(Min),
        Gen.const(MinOption),
        Gen.const(Max),
        Gen.const(MaxOption),
        Gen.const(IntervalsIterator),
        Gen.const(GapsMatchDiff),
        Gen.const(Size),
      )
      val unitOnly = Seq(block.map(AddValue(_)), block.map(RemoveValue(_)), Gen.const(ValuesIterator))
      val blockOnly = Seq(Gen.const(Gaps))
      Gen.oneOf(if blockSize == `1` then commands ++ unitOnly else commands ++ blockOnly).flatMap(identity)

    abstract class Update(f: Diet[N] => Diet[N], model: State => State) extends SuccessCommand:
      type Result = Diet[N]
      override def run(sut: Sut) =
        sut.diet = f(sut.diet)
        sut.diet
      override def nextState(state: State) = model(state)
      override def preCondition(state: State) = true
      override def postCondition(state: State, diet: Diet[N]): Prop =
        val intervals = diet.iterator.toSeq
        intervals.forall(_.nonEmpty) &&
        intervals.sliding2.forall((a, b) => num.toBigInt(a.end) + 1 < num.toBigInt(b.start)) &&
        intervals.map(i => (i.start, i.end)) == runs(model(state))

    case class AddValue(n: N) extends Update(_ + n, _ + n)
    case class Add(blocks: Interval[N]) extends Update(_ + values(blocks), _ ++ blocks)
    case class RemoveValue(n: N) extends Update(_ - n, _ - n)
    case class Remove(blocks: Interval[N]) extends Update(_ - values(blocks), _ -- blocks)
    case class Union(rhs: List[Interval[N]]) extends Update(_ ++ Diet(rhs.map(values)), _ ++ rhs.flatten)
    case class Intersect(rhs: List[Interval[N]]) extends Update(_ & Diet(rhs.map(values)), _ & rhs.flatten.toSet)
    case class Diff(rhs: List[Interval[N]]) extends Update(_ -- Diet(rhs.map(values)), _ -- rhs.flatten)

    abstract class Query[R](f: Diet[N] => R, model: State => R) extends Command:
      type Result = R
      override def run(sut: Sut) = f(sut.diet)
      override def nextState(state: State) = state
      override def preCondition(state: State) = true
      override def postCondition(state: State, result: Try[R]): Prop = result.toOption == Try(model(state)).toOption

    case class Contains(n: N) extends Query(_.contains(n), _.contains(blockOf(n)))
    case class ContainsRange(start: N, end: N) extends Query(
          _.contains(start, end),
          state => start > end || Interval(blockOf(start), blockOf(end)).forall(state),
        )
    case object IsEmpty extends Query(_.isEmpty, _.isEmpty)
    case object NonEmpty extends Query(_.nonEmpty, _.nonEmpty)
    case object Min extends Query(_.min, state => first(state.min))
    case object MinOption extends Query(_.minOption, _.minOption.map(first))
    case object Max extends Query(_.max, state => last(state.max))
    case object MaxOption extends Query(_.maxOption, _.maxOption.map(last))
    case object IntervalsIterator extends Query(_.iterator.map(i => (i.start, i.end)).toSeq, runs)
    case object Gaps extends Query(
          _.gaps.map(i => (i.start, i.end)).toSeq,
          state => if state.isEmpty then Seq.empty else runs(Interval(state.min, state.max).toSet -- state),
        )
    case object GapsMatchDiff extends Query(
          diet =>
            diet.gaps.toSeq == diet.minOption.toSeq.flatMap(min => (Diet(Interval(min, diet.max)) -- diet).iterator),
          _ => true,
        )
    case object ValuesIterator extends Query(_.valuesIterator.toSeq, _.toSeq.sorted)
    case object Size extends Query(_.size, state => fromInt[N](state.size) * blockSize)

  test("operations match a Set and keep the diet valid") {
    val nearZeroAndTheLimits = Gen.oneOf(
      Gen.choose(-50, 50).map(fromInt[N]),
      Gen.choose(num.min, num.min + fromInt(50)),
      Gen.choose(num.max - fromInt(50), num.max),
    )
    check(DietCommands(`1`, nearZeroAndTheLimits).property())
  }

  test("operations on huge diets match a Set of blocks and keep the diet valid") {
    val blockSize = num.max / fromInt(128) + `1`
    check(DietCommands(blockSize, Gen.chooseNum(-128, 127).map(fromInt[N])).property())
  }

class IntDietTest extends DietTest[Int]
class LongDietTest extends DietTest[Long]
class BigIntDietTest extends DietTest[BigInt]
