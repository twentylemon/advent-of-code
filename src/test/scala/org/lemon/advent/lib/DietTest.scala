package org.lemon.advent.lib

import org.lemon.advent.*

import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.*
import org.scalacheck.commands.Commands

import scala.collection.immutable.NumericRange
import scala.util.Try

class DietTest extends UnitTest:
  test("min of an empty diet throws NoSuchElementException") {
    a[NoSuchElementException] should be thrownBy Diet.empty.min
  }

  test("max of an empty diet throws NoSuchElementException") {
    a[NoSuchElementException] should be thrownBy Diet.empty.max
  }

  test("toString of an empty diet is Diet()") {
    Diet.empty.toString shouldBe "Diet()"
  }

  test("toString formats a single value") {
    check((n: Long) => Diet(n).toString == s"Diet($n)")
  }

  test("toString formats an interval") {
    check((a: Long, b: Long) =>
      a != b ==> (Diet(Interval(a min b, a max b)).toString == s"Diet(${a min b}..${a max b})")
    )
  }

  test("toString formats separate values") {
    val separateValues =
      for
        count <- Gen.choose(2, 10)
        first <- Gen.choose(-1000L, 1000L)
        gaps <- Gen.listOfN(count - 1, Gen.choose(2L, 100L))
      yield gaps.scanLeft(first)(_ + _)
    check(forAll(separateValues) { values => Diet(values).toString == values.sorted.mkString("Diet(", ", ", ")") })
  }

  test("toString formats separate intervals") {
    val separateRanges =
      for
        count <- Gen.choose(2, 5)
        first <- Gen.choose(-1000, 1000)
        specs <- Gen.listOfN(count, for len <- Gen.choose(1, 50); gap <- Gen.choose(2, 100) yield (len, gap))
      yield specs.scanLeft((first, first)) { case ((_, prevEnd), (len, gap)) =>
        val start = prevEnd + gap
        (start, start + len - 1)
      }.tail.map((s, e) => s to e)
    check(forAll(separateRanges) { ranges =>
      Diet(ranges).toString == ranges
        .map(r => if r.size == 1 then r.min.toString else s"${r.min}..${r.max}")
        .mkString("Diet(", ", ", ")")
    })
  }

  class DietCommands(blockSize: Long, block: Gen[Long]) extends Commands:
    type State = Set[Long]
    final class Sut(var diet: Diet)

    def first(b: Long) = b * blockSize
    def last(b: Long) = first(b + 1) - 1
    def values(blocks: NumericRange[Long]) =
      if blocks.isEmpty then blocks
      else if blocks.step > 0 then first(blocks.min) to last(blocks.max)
      else last(blocks.max) to first(blocks.min) by -1L
    def runs(state: State): Seq[(Long, Long)] =
      state.toSeq.sorted
        .foldLeft(List.empty[(Long, Long)]) {
          case ((s, e) :: rest, b) if b == e + 1 => (s, b) :: rest
          case (acc, b) => (b, b) :: acc
        }
        .reverse
        .map((s, e) => (first(s), last(e)))

    val blocks =
      for
        from <- block
        length <- Gen.choose(0, 20)
        ascending = from to (BigInt(from) + length).min(Long.MaxValue / blockSize).toLong
        blocks <- Gen.oneOf(ascending, ascending.reverse, from until from)
      yield blocks
    val value = Gen.oneOf(block.map(first), block.map(last), block.flatMap(b => Gen.choose(first(b), last(b))))
    val valueRange =
      for
        a <- value
        b <- value
        range <- Gen.oneOf((a min b) to (a max b), (a max b) to (a min b) by -1L, a until a)
      yield range

    override def canCreateNewSut(newState: State, initSuts: Iterable[State], runningSuts: Iterable[Sut]) = true
    override def newSut(state: State) =
      Sut(if blockSize == 1 then Diet(state) else Diet(state.toList.map(b => values(b to b))))
    override def destroySut(sut: Sut) = ()
    override def initialPreCondition(state: State) = true
    override def genInitialState = Gen.containerOf[Set, Long](block)
    override def genCommand(state: State) =
      val commands = Seq(
        blocks.map(Add(_)),
        blocks.map(Remove(_)),
        Gen.listOf(blocks).map(Union(_)),
        Gen.listOf(blocks).map(Intersect(_)),
        Gen.listOf(blocks).map(Diff(_)),
        value.map(Contains(_)),
        valueRange.map(ContainsRange(_)),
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
      Gen.oneOf(if blockSize == 1 then commands ++ unitOnly else commands ++ blockOnly).flatMap(identity)

    abstract class Update(f: Diet => Diet, model: State => State) extends SuccessCommand:
      type Result = Diet
      override def run(sut: Sut) =
        sut.diet = f(sut.diet)
        sut.diet
      override def nextState(state: State) = model(state)
      override def preCondition(state: State) = true
      override def postCondition(state: State, diet: Diet): Prop =
        val intervals = diet.iterator.toSeq
        intervals.forall(_.nonEmpty) && intervals.sliding2.forall((a, b) => BigInt(a.end) + 1 < b.start) &&
        intervals.map(i => (i.start, i.end)) == runs(model(state))

    case class AddValue(n: Long) extends Update(_ + n, _ + n)
    case class Add(blocks: NumericRange[Long]) extends Update(_ + values(blocks), _ ++ blocks)
    case class RemoveValue(n: Long) extends Update(_ - n, _ - n)
    case class Remove(blocks: NumericRange[Long]) extends Update(_ - values(blocks), _ -- blocks)
    case class Union(rhs: List[NumericRange[Long]]) extends Update(_ ++ Diet(rhs.map(values)), _ ++ rhs.flatten)
    case class Intersect(rhs: List[NumericRange[Long]]) extends Update(_ & Diet(rhs.map(values)), _ & rhs.flatten.toSet)
    case class Diff(rhs: List[NumericRange[Long]]) extends Update(_ -- Diet(rhs.map(values)), _ -- rhs.flatten)

    abstract class Query[R](f: Diet => R, model: State => R) extends Command:
      type Result = R
      override def run(sut: Sut) = f(sut.diet)
      override def nextState(state: State) = state
      override def preCondition(state: State) = true
      override def postCondition(state: State, result: Try[R]): Prop = result.toOption == Try(model(state)).toOption

    case class Contains(n: Long) extends Query(_.contains(n), _.contains(Math.floorDiv(n, blockSize)))
    class ContainsRange(range: NumericRange[Long]) extends Query(
          _.contains(range),
          state =>
            val values = Interval(range)
            values.isEmpty ||
            Interval(Math.floorDiv(values.start, blockSize), Math.floorDiv(values.end, blockSize)).forall(state),
        ):
      override def toString = s"ContainsRange(${range.start}, ${range.end}, ${range.step}, ${range.isInclusive})"
    case object IsEmpty extends Query(_.isEmpty, _.isEmpty)
    case object NonEmpty extends Query(_.nonEmpty, _.nonEmpty)
    case object Min extends Query(_.min, state => first(state.min))
    case object MinOption extends Query(_.minOption, _.minOption.map(first))
    case object Max extends Query(_.max, state => last(state.max))
    case object MaxOption extends Query(_.maxOption, _.maxOption.map(last))
    case object IntervalsIterator extends Query(_.iterator.map(i => (i.start, i.end)).toSeq, runs)
    case object Gaps extends Query(
          _.gaps.map(i => (i.start, i.end)).toSeq,
          state => if state.isEmpty then Seq.empty else runs((state.min to state.max).toSet -- state),
        )
    case object GapsMatchDiff extends Query(
          diet =>
            diet.gaps.toSeq == diet.minOption.toSeq.flatMap(min => (Diet(Interval(min, diet.max)) -- diet).iterator),
          _ => true,
        )
    case object ValuesIterator extends Query(_.valuesIterator.toSeq, _.toSeq.sorted)
    case object Size extends Query(_.size, _.size * blockSize)

  test("operations match a Set and keep the diet valid") {
    val nearZeroAndTheLimits = Gen.oneOf(
      Gen.choose(-50L, 50L),
      Gen.choose(Long.MinValue, Long.MinValue + 50),
      Gen.choose(Long.MaxValue - 50, Long.MaxValue),
    )
    check(DietCommands(1, nearZeroAndTheLimits).property())
  }

  test("operations on huge diets match a Set of blocks and keep the diet valid") {
    check(DietCommands(1L << 56, Gen.chooseNum(-128L, 127L)).property())
  }
