package org.lemon.advent.lib

import scala.collection.AbstractIterator
import scala.collection.immutable.NumericRange
import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

object GenericInterval:
  def empty[N: Integral]: GenericInterval[N] = GenericInterval(`1`, `0`)

  def apply[N: Integral](range: Range): GenericInterval[N] =
    if range.isEmpty then empty
    else
      require(range.step == 1 || range.step == -1, "range must have step 1 or -1")
      GenericInterval[N](fromInt(range.min), fromInt(range.max))

  def apply[N: Integral](range: NumericRange[N]): GenericInterval[N] =
    if range.isEmpty then empty
    else
      require(range.step == 1 || range.step == -1, "range must have step 1 or -1")
      GenericInterval(range.min, range.max)

  given [N: Integral]: Ordering[GenericInterval[N]] = Ordering.by[GenericInterval[N], N](_.start).orElseBy(_.end)

  given [N: Integral]: Conversion[Range, GenericInterval[N]] = GenericInterval[N](_)
  given [N: Integral]: Conversion[NumericRange[N], GenericInterval[N]] = GenericInterval(_)
  given [N: Integral]: Conversion[(N, N), GenericInterval[N]] = (tuple: (N, N)) => GenericInterval(tuple._1, tuple._2)

/** A discrete range of values between `start` and `end` inclusive.
  * Differs from a Range in that it is always inclusive and has a fixed step of 1.
  * An interval is empty when `start > end`.
  *
  * @param start the start of the interval (inclusive)
  * @param end the end of the interval (inclusive)
  * @tparam N the numeric type of values stored
  */
case class GenericInterval[N: Integral](start: N, end: N) extends Iterable[N] with PartialFunction[N, N]:
  def isInclusive: Boolean = true
  override def isEmpty: Boolean = start > end

  @deprecated("use length instead")
  override def size: Int = length.toInt
  def length: N = if isEmpty then `0` else end - start + `1`
  override def knownSize: Int =
    if isEmpty then 0 else if length > `0` && length <= fromInt(Int.MaxValue) then length.toInt else -1

  def contains(x: N): Boolean = x >= start && x <= end
  def containsSlice(that: GenericInterval[N]): Boolean =
    that.isEmpty || (nonEmpty && that.start >= start && that.end <= end)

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

  def indices: GenericInterval[N] = if isEmpty then GenericInterval.empty else GenericInterval(`0`, length - `1`)

  def slice(from: N, until: N): GenericInterval[N] = // specialize: override Int
    if isEmpty then this
    else
      val clampedFrom = (from max `0`) min length
      val clampedUntil = (until max `0`) min length
      if clampedFrom >= clampedUntil then GenericInterval.empty
      else GenericInterval(start + clampedFrom, start + clampedUntil - `1`)

  def take(n: N): GenericInterval[N] = slice(`0`, n) // specialize: override Int
  def takeRight(n: N): GenericInterval[N] = slice(length - n, length) // specialize: override Int
  def drop(n: N): GenericInterval[N] = slice(n, length) // specialize: override Int
  def dropRight(n: N): GenericInterval[N] = slice(`0`, length - n) // specialize: override Int

  def splitAt(n: N): (GenericInterval[N], GenericInterval[N]) = (take(n), drop(n)) // specialize: override Int

  // specialize: Long
  // override def slice(from: Int, until: Int): GenericInterval[N] = slice(from.toLong, until.toLong)
  // override def take(n: Int): GenericInterval[N] = take(n.toLong)
  // override def takeRight(n: Int): GenericInterval[N] = takeRight(n.toLong)
  // override def drop(n: Int): GenericInterval[N] = drop(n.toLong)
  // override def dropRight(n: Int): GenericInterval[N] = dropRight(n.toLong)
  // override def splitAt(n: Int): (GenericInterval[N], GenericInterval[N]) = splitAt(n.toLong)
  // specialize: end

  /** Returns the halves of this interval. If the interval has an odd length,
    * the middle value is in the first half.
    * @return the non-empty halves of this interval
    */
  def halves: Seq[GenericInterval[N]] =
    if isEmpty then Seq.empty
    else
      val mid = midpoint
      GenericInterval(start, mid) +: Option.when(mid < end)(GenericInterval(mid + `1`, end)).toSeq

  def sum: N =
    val two = fromInt[N](2)
    if length % two == `0` then length / two * (start + end) else length * midpoint

  def segmentLength(p: N => Boolean, from: N = `0`): N = fromInt(drop(from).iterator.takeWhile(p).size)

  def indexWhere(p: N => Boolean, from: N = `0`): N =
    val index = drop(from).iterator.indexWhere(p)
    if index < 0 then `-1` else (from max `0`) + fromInt(index)

  override def takeWhile(p: N => Boolean): GenericInterval[N] = take(segmentLength(p))
  override def dropWhile(p: N => Boolean): GenericInterval[N] = drop(segmentLength(p))
  override def span(p: N => Boolean): (GenericInterval[N], GenericInterval[N]) = splitAt(segmentLength(p))

  override def tail: GenericInterval[N] =
    if isEmpty then throw UnsupportedOperationException("tail of empty interval")
    else drop(`1`)

  override def init: GenericInterval[N] =
    if isEmpty then throw UnsupportedOperationException("init of empty interval")
    else dropRight(`1`)

  override def tails: Iterator[GenericInterval[N]] = GenericInterval(`0`, length).iterator.map(drop)
  override def inits: Iterator[GenericInterval[N]] = GenericInterval(`0`, length).iterator.map(dropRight)

  def indexOf(elem: N): N = if contains(elem) then elem - start else `-1`
  def lastIndexOf(elem: N): N = indexOf(elem)

  def isDefinedAt(idx: N): Boolean = contains(start + idx)

  def intersects(rhs: GenericInterval[N]): Boolean = nonEmpty && rhs.nonEmpty && start <= rhs.end && rhs.start <= end

  def intersect(rhs: GenericInterval[N]): GenericInterval[N] =
    if !intersects(rhs) then GenericInterval.empty else GenericInterval(start max rhs.start, end min rhs.end)

  def &(rhs: GenericInterval[N]): GenericInterval[N] = intersect(rhs)

  def shift(n: N): GenericInterval[N] = GenericInterval(start + n, end + n)
  def growStart(n: N): GenericInterval[N] = GenericInterval(start - n, end)
  def growEnd(n: N): GenericInterval[N] = GenericInterval(start, end + n)
  def expand(n: N): GenericInterval[N] = GenericInterval(start - n, end + n)
  def contract(n: N): GenericInterval[N] = expand(-n)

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

  override def hashCode: Int = start.## * 0x9e3779b9 + end.##
