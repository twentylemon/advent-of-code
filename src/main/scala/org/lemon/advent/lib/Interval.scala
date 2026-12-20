package org.lemon.advent.lib

import scala.annotation.nowarn
import scala.collection.AbstractIterator
import scala.collection.immutable.NumericRange
import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

private object GenericInterval:
  def empty[N: Integral]: Interval[N] = Interval(`1`, `0`)

  def apply[N: Integral](range: Range): Interval[N] =
    if range.isEmpty then empty
    else
      require(range.step == 1 || range.step == -1, "range must have step 1 or -1")
      Interval[N](fromInt(range.min), fromInt(range.max))

  def apply[N: Integral](range: NumericRange[N]): Interval[N] =
    if range.isEmpty then empty
    else
      require(range.step == 1 || range.step == -1, "range must have step 1 or -1")
      Interval(range.min, range.max)

  given [N: Integral]: Ordering[Interval[N]] = Ordering.by[Interval[N], N](_.start).orElseBy(_.end)

  given Conversion[Range, Interval[Int]] = _.toInterval
  given [N: Integral]: Conversion[NumericRange[N], Interval[N]] = _.toInterval
  given [N: Integral]: Conversion[(N, N), Interval[N]] = _.toInterval

/** A discrete range of values between `start` and `end` inclusive.
  * Differs from a Range in that it is always inclusive and has a fixed step of 1.
  * An interval is empty when `start > end`.
  *
  * @param start the start of the interval (inclusive)
  * @param end the end of the interval (inclusive)
  * @tparam N the numeric type of values stored
  */
private case class GenericInterval[@specialize(Int, Long) N: Integral](start: N, end: N)
    extends IntervalOps[N] with Iterable[N] with PartialFunction[N, N]:
  def isInclusive: Boolean = true
  override def isEmpty: Boolean = start > end

  @deprecated("use length instead")
  @nowarn("msg=overrides concrete, non-deprecated")
  override def size: Int = length.toInt
  def length: N = if isEmpty then `0` else end - start + `1`
  override def knownSize: Int =
    if isEmpty then 0 else if length > `0` && length <= fromInt(Int.MaxValue) then length.toInt else -1

  def contains(x: N): Boolean = x >= start && x <= end
  def containsSlice(that: Interval[N]): Boolean = that.isEmpty || (nonEmpty && that.start >= start && that.end <= end)

  override def apply(idx: N): N =
    val result = start + idx
    if !contains(result) then throw IndexOutOfBoundsException(idx.toString)
    result

  override def head: N = if isEmpty then throw new NoSuchElementException("head of empty interval") else start
  override def headOption: Option[N] = Option.unless(isEmpty)(start)
  override def last: N = if isEmpty then throw new NoSuchElementException("last of empty interval") else end
  override def lastOption: Option[N] = Option.unless(isEmpty)(end)

  def min: N = if isEmpty then throw UnsupportedOperationException("min of empty interval") else start
  def minOption: Option[N] = headOption
  def max: N = if isEmpty then throw UnsupportedOperationException("max of empty interval") else end
  def maxOption: Option[N] = lastOption

  /** Returns the middle value of this interval. If the interval has an even length,
    * this is the lower of the two middle values.
    * @return the middle value of this interval
    * @throws UnsupportedOperationException if this interval is empty
    */
  def midpoint: N =
    if isEmpty then throw UnsupportedOperationException("midpoint of empty interval")
    else
      val two = fromInt[N](2)
      def floorHalf(n: N): N = (n - (n +% two)) / two
      val bothOdd = (start +% two) * (end +% two)
      floorHalf(start) + floorHalf(end) + bothOdd

  override def iterator: Iterator[N] = steps(start, end, `1`)
  def reverseIterator: Iterator[N] = steps(end, start, `-1`)

  private def steps(first: N, stop: N, step: N): Iterator[N] =
    if isEmpty then Iterator.empty
    else
      new AbstractIterator[N]:
        private var current = first
        private var more = true
        def hasNext: Boolean = more
        def next(): N =
          if !more then Iterator.empty.next()
          val result = current
          if result == stop then more = false else current = result + step
          result

  def indices: Interval[N] = if isEmpty then Interval.empty[N] else Interval(`0`, length - `1`)

  def slice(from: N, until: N): Interval[N] = // specialize: override [Int]
    if isEmpty then this
    else
      val clampedFrom = (from max `0`) min length
      val clampedUntil = (until max `0`) min length
      if clampedFrom >= clampedUntil then Interval.empty[N]
      else Interval(start + clampedFrom, start + clampedUntil - `1`)

  def take(n: N): Interval[N] = slice(`0`, n) // specialize: override [Int]
  def takeRight(n: N): Interval[N] = slice(length - n, length) // specialize: override [Int]
  def drop(n: N): Interval[N] = slice(n, length) // specialize: override [Int]
  def dropRight(n: N): Interval[N] = slice(`0`, length - n) // specialize: override [Int]

  def splitAt(n: N): (Interval[N], Interval[N]) = (take(n), drop(n)) // specialize: override [Int]

  // specialize: [Long]
  // override def slice(from: Int, until: Int): Interval[N] = slice(from.toLong, until.toLong)
  // override def take(n: Int): Interval[N] = take(n.toLong)
  // override def takeRight(n: Int): Interval[N] = takeRight(n.toLong)
  // override def drop(n: Int): Interval[N] = drop(n.toLong)
  // override def dropRight(n: Int): Interval[N] = dropRight(n.toLong)
  // override def splitAt(n: Int): (Interval[N], Interval[N]) = splitAt(n.toLong)
  // specialize: end

  /** Returns the halves of this interval. If the interval has an odd length,
    * the middle value is in the first half.
    * @return the non-empty halves of this interval
    */
  def halves: Seq[Interval[N]] =
    if isEmpty then Seq.empty
    else
      val mid = midpoint
      Interval(start, mid) +: Option.when(mid < end)(Interval(mid + `1`, end)).toSeq

  def sum: N =
    val two = fromInt[N](2)
    if length % two == `0` then length / two * (start + end) else length * midpoint

  def segmentLength(p: N => Boolean, from: N = `0`): N = fromInt(drop(from).iterator.takeWhile(p).size)

  def indexWhere(p: N => Boolean, from: N = `0`): N =
    val index = drop(from).iterator.indexWhere(p)
    if index < 0 then `-1` else (from max `0`) + fromInt(index)

  override def takeWhile(p: N => Boolean): Interval[N] = take(segmentLength(p))
  override def dropWhile(p: N => Boolean): Interval[N] = drop(segmentLength(p))
  override def span(p: N => Boolean): (Interval[N], Interval[N]) = splitAt(segmentLength(p))

  override def tail: Interval[N] =
    if isEmpty then throw UnsupportedOperationException("tail of empty interval")
    else drop(`1`)

  override def init: Interval[N] =
    if isEmpty then throw UnsupportedOperationException("init of empty interval")
    else dropRight(`1`)

  override def tails: Iterator[Interval[N]] = Interval(`0`, length).iterator.map(drop)
  override def inits: Iterator[Interval[N]] = Interval(`0`, length).iterator.map(dropRight)

  def indexOf(elem: N): N = if contains(elem) then elem - start else `-1`
  def lastIndexOf(elem: N): N = indexOf(elem)

  def isDefinedAt(idx: N): Boolean = contains(start + idx)

  def intersects(rhs: Interval[N]): Boolean = nonEmpty && rhs.nonEmpty && start <= rhs.end && rhs.start <= end

  /** @return whether one of the intervals starts right after the other ends, so their values run on without a gap */
  def abuts(rhs: Interval[N]): Boolean =
    nonEmpty && rhs.nonEmpty && (end < rhs.start && rhs.start - `1` == end || rhs.end < start && start - `1` == rhs.end)

  def intersect(rhs: Interval[N]): Interval[N] =
    if !intersects(rhs) then Interval.empty[N] else Interval(start max rhs.start, end min rhs.end)

  def &(rhs: Interval[N]): Interval[N] = intersect(rhs)

  def shift(n: N): Interval[N] = Interval(start + n, end + n)
  def growStart(n: N): Interval[N] = Interval(start - n, end)
  def growEnd(n: N): Interval[N] = Interval(start, end + n)
  def expand(n: N): Interval[N] = Interval(start - n, end + n)
  def contract(n: N): Interval[N] = expand(-n)

  /** @return the value in this interval closest to `value` */
  def clamp(value: N): N =
    if isEmpty then throw UnsupportedOperationException("clamp of empty interval")
    else value max start min end

  /** @return where `value` lands when this interval repeats forever in both directions */
  def wrap(value: N): N =
    if isEmpty then throw UnsupportedOperationException("wrap of empty interval")
    else ((value - start) +% length) + start

  def toRange: Range = if isEmpty then 0 until 0 else start.toInt to end.toInt
  def toNumericRange: NumericRange[N] = NumericRange.inclusive(start, end, `1`)

  override def toString: String = if isEmpty then "Interval.empty" else s"Interval($start..$end)"

  override def equals(that: Any): Boolean = that match
    // specialize: [Int]
    // case that: IntInterval => start == that.start && end == that.end
    // specialize: [Long]
    // case that: LongInterval => start == that.start && end == that.end
    // specialize: end
    case that: IntervalOps[?] => start == that.start && end == that.end
    case _ => false

  override def hashCode: Int =
    // specialize: [Int]
    // start * 0x9e3779b9 + end
    // specialize: else
    start.## * 0x9e3779b9 + end.##
    // specialize: end
