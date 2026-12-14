package org.lemon.advent.lib

import scala.annotation.targetName
import scala.collection.AbstractIterator
import scala.collection.immutable.{NumericRange, TreeMap}

extension (range: Range)
  def toNumericRange[N: Integral]: NumericRange[N] =
    if range.isInclusive then NumericRange.inclusive(fromInt(range.start), fromInt(range.end), fromInt(range.step))
    else NumericRange(fromInt(range.start), fromInt(range.end), fromInt(range.step))

  def toInterval: Interval = Interval(range)

extension (range: NumericRange[Long])
  def toInterval: Interval = Interval(range)

extension (tuple: (Long, Long))
  def toInterval: Interval = Interval(tuple._1, tuple._2)

object Interval:
  val empty: Interval = Interval(1, 0)

  def apply(range: Range): Interval =
    if range.isEmpty then empty
    else
      require(range.step == 1 || range.step == -1, "range must have step 1 or -1")
      Interval(range.min, range.max)

  def apply(range: NumericRange[Long]): Interval =
    if range.isEmpty then empty
    else
      require(range.step == 1 || range.step == -1, "range must have step 1 or -1")
      val last = if range.isInclusive then range.end else range.end - range.step
      Interval(range.start min last, range.start max last)

  given Ordering[Interval] = Ordering.by[Interval, Long](_.start).orElseBy(_.end)

  given Conversion[Range, Interval] = _.toInterval
  given Conversion[NumericRange[Long], Interval] = _.toInterval
  given Conversion[(Long, Long), Interval] = _.toInterval

/** A discrete range of values between `start` and `end` inclusive.
  * Differs from a Range in that it is always inclusive and has a fixed step of 1.
  * An interval is empty when `start > end`.
  *
  * @param start the start of the interval (inclusive)
  * @param end the end of the interval (inclusive)
  */
case class Interval(start: Long, end: Long) extends Iterable[Long] with PartialFunction[Long, Long]:
  def isInclusive: Boolean = true
  override def isEmpty: Boolean = start > end

  @deprecated("use length instead")
  override def size: Int = length.toInt
  def length: Long = if isEmpty then 0 else end - start + 1
  override def knownSize: Int =
    if isEmpty then 0 else if length > 0 && length <= Int.MaxValue then length.toInt else -1

  def contains(x: Long): Boolean = x >= start && x <= end
  def containsSlice(that: Interval): Boolean = that.isEmpty || (nonEmpty && that.start >= start && that.end <= end)

  override def apply(idx: Long): Long =
    val result = start + idx
    if !contains(result) then throw IndexOutOfBoundsException(idx.toString)
    result

  override def head: Long = if isEmpty then throw new NoSuchElementException("head of empty interval") else start
  override def headOption: Option[Long] = Option.unless(isEmpty)(start)
  override def last: Long = if isEmpty then throw new NoSuchElementException("last of empty interval") else end
  override def lastOption: Option[Long] = Option.unless(isEmpty)(end)

  def min: Long = if isEmpty then throw UnsupportedOperationException("min of empty interval") else start
  def minOption: Option[Long] = headOption
  def max: Long = if isEmpty then throw UnsupportedOperationException("max of empty interval") else end
  def maxOption: Option[Long] = lastOption

  /** Returns the middle value of this interval. If the interval has an even length,
    * this is the lower of the two middle values.
    * @return the middle value of this interval
    * @throws UnsupportedOperationException if this interval is empty
    */
  def midpoint: Long =
    if isEmpty then throw UnsupportedOperationException("midpoint of empty interval")
    else
      def floorHalf(n: Long): Long = (n - (n +% 2L)) / 2
      val bothOdd = (start +% 2L) * (end +% 2L)
      floorHalf(start) + floorHalf(end) + bothOdd

  override def iterator: Iterator[Long] = steps(start, end, 1)
  def reverseIterator: Iterator[Long] = steps(end, start, -1)

  private def steps(first: Long, stop: Long, step: Long): Iterator[Long] =
    if isEmpty then Iterator.empty
    else
      new AbstractIterator[Long]:
        private var current = first
        private var more = true
        def hasNext: Boolean = more
        def next(): Long =
          if !more then Iterator.empty.next()
          val result = current
          if result == stop then more = false else current = result + step
          result

  def indices: Interval = if isEmpty then Interval.empty else Interval(0, length - 1)

  def slice(from: Long, until: Long): Interval =
    if isEmpty then this
    else
      val clampedFrom = (from max 0) min length
      val clampedUntil = (until max 0) min length
      if clampedFrom >= clampedUntil then Interval.empty
      else Interval(start + clampedFrom, start + clampedUntil - 1)

  def take(n: Long): Interval = slice(0, n)
  def takeRight(n: Long): Interval = slice(length - n, length)
  def drop(n: Long): Interval = slice(n, length)
  def dropRight(n: Long): Interval = slice(0, length - n)

  def splitAt(n: Long): (Interval, Interval) = (take(n), drop(n))

  override def slice(from: Int, until: Int): Interval = slice(from.toLong, until.toLong)
  override def take(n: Int): Interval = take(n.toLong)
  override def takeRight(n: Int): Interval = takeRight(n.toLong)
  override def drop(n: Int): Interval = drop(n.toLong)
  override def dropRight(n: Int): Interval = dropRight(n.toLong)
  override def splitAt(n: Int): (Interval, Interval) = splitAt(n.toLong)

  /** Returns the halves of this interval. If the interval has an odd length,
    * the middle value is in the first half.
    * @return the non-empty halves of this interval
    */
  def halves: Seq[Interval] =
    if isEmpty then Seq.empty
    else
      val mid = midpoint
      Interval(start, mid) +: Option.when(mid < end)(Interval(mid + 1, end)).toSeq

  def sum: Long =
    if length % 2 == 0 then length / 2 * (start + end) else length * midpoint

  def segmentLength(p: Long => Boolean, from: Long = 0): Long = drop(from).iterator.takeWhile(p).size

  def indexWhere(p: Long => Boolean, from: Long = 0): Long =
    val index = drop(from).iterator.indexWhere(p)
    if index < 0 then -1 else (from max 0) + index

  override def takeWhile(p: Long => Boolean): Interval = take(segmentLength(p))
  override def dropWhile(p: Long => Boolean): Interval = drop(segmentLength(p))
  override def span(p: Long => Boolean): (Interval, Interval) = splitAt(segmentLength(p))

  override def tail: Interval =
    if isEmpty then throw UnsupportedOperationException("tail of empty interval")
    else drop(1)

  override def init: Interval =
    if isEmpty then throw UnsupportedOperationException("init of empty interval")
    else dropRight(1)

  override def tails: Iterator[Interval] = Interval(0, length).iterator.map(drop)
  override def inits: Iterator[Interval] = Interval(0, length).iterator.map(dropRight)

  def indexOf(elem: Long): Long = if contains(elem) then elem - start else -1
  def lastIndexOf(elem: Long): Long = indexOf(elem)

  def isDefinedAt(idx: Long): Boolean = contains(start + idx)

  def intersects(rhs: Interval): Boolean = nonEmpty && rhs.nonEmpty && start <= rhs.end && rhs.start <= end

  def intersect(rhs: Interval): Interval =
    if !intersects(rhs) then Interval.empty else Interval(start max rhs.start, end min rhs.end)

  def &(rhs: Interval): Interval = intersect(rhs)

  def shift(n: Long): Interval = Interval(start + n, end + n)
  def growStart(n: Long): Interval = Interval(start - n, end)
  def growEnd(n: Long): Interval = Interval(start, end + n)
  def expand(n: Long): Interval = Interval(start - n, end + n)
  def contract(n: Long): Interval = expand(-n)

  /** @return the value in this interval closest to `value` */
  def clamp(value: Long): Long =
    if isEmpty then throw UnsupportedOperationException("clamp of empty interval")
    else value max start min end

  /** @return where `value` lands when this interval repeats forever in both directions */
  def wrap(value: Long): Long =
    if isEmpty then throw UnsupportedOperationException("wrap of empty interval")
    else ((value - start) +% length) + start

  def toRange: Range = if isEmpty then 0 until 0 else start.toInt to end.toInt
  def toNumericRange: NumericRange[Long] = NumericRange.inclusive(start, end, 1)

  override def toString: String = if isEmpty then "Interval.empty" else s"Interval($start..$end)"

  override def hashCode: Int = start.## * 0x9e3779b9 + end.##

object Diet:
  val empty: Diet = Diet(TreeMap.empty[Long, Long])

  // whether an interval starting at `s` overlaps or abuts one ending at `e`, without overflowing `e + 1`
  private def reaches(s: Long, e: Long): Boolean = s <= e || s - 1 == e

  private def build(intervals: Iterator[Interval]): Diet =
    val merged = intervals
      .filter(_.nonEmpty)
      .toSeq
      .sortBy(_.start)
      .foldLeft(List.empty[(Long, Long)]) {
        case ((s, e) :: rest, interval) if reaches(interval.start, e) => (s, e max interval.end) :: rest
        case (acc, interval) => (interval.start, interval.end) :: acc
      }
    Diet((TreeMap.newBuilder[Long, Long] ++= merged).result())

  def apply(values: Long*): Diet = apply(values)
  def apply(values: IterableOnce[Long]): Diet = build(values.iterator.map(v => Interval(v, v)))

  def apply(range: Range): Diet = empty.add(range)
  def apply(range: NumericRange[Long]): Diet = empty.add(range)
  def apply(interval: Interval): Diet = empty.add(interval)

  @targetName("fromIntervals")
  def apply(intervals: IterableOnce[Interval]): Diet = build(intervals.iterator)

  @targetName("fromIntervalPairs")
  def apply(intervals: IterableOnce[(Long, Long)]): Diet = build(intervals.iterator.map(Interval(_, _)))

  @targetName("fromRanges")
  def apply(ranges: IterableOnce[Range]): Diet = build(ranges.iterator.map(Interval(_)))

  @targetName("fromNumericRanges")
  def apply(ranges: IterableOnce[NumericRange[Long]]): Diet = build(ranges.iterator.map(Interval(_)))

/** A Discrete Interval Encoding Tree for storing sets of discrete values by encoding contiguous intervals
  * as single entries. When new ranges are added or removed, they are merged/split with existing intervals.
  *
  * @param intervals the underlying interval storage, mapping each interval's start to its end (inclusive)
  */
case class Diet private (intervals: TreeMap[Long, Long]) extends (Long => Boolean):
  /** Returns whether this tree contains the given value.
    *
    * @param value the value to check
    * @return true if the value is contained in any interval
    */
  def contains(value: Long): Boolean = contains(value, value)

  /** Returns whether this tree contains an entire range.
    *
    * @param start the start of the range to check (inclusive)
    * @param end the end of the range to check (inclusive)
    * @return true if all values in [start, end] are contained in this diet
    */
  def contains(start: Long, end: Long): Boolean =
    if start > end then true
    else
      // the interval starting at or before `start`; when `start + 1` overflows, that is the last interval
      val next = start + 1
      val floor = if next > start then intervals.maxBefore(next) else intervals.lastOption
      floor.exists((s, e) => start >= s && end <= e)

  def contains(range: Range): Boolean = contains(Interval(range))
  def contains(range: NumericRange[Long]): Boolean = contains(Interval(range))
  def contains(interval: Interval): Boolean = contains(interval.start, interval.end)

  override def apply(value: Long): Boolean = contains(value)
  def apply(start: Long, end: Long): Boolean = contains(start, end)
  def apply(range: Range): Boolean = contains(range)
  def apply(range: NumericRange[Long]): Boolean = contains(range)
  def apply(interval: Interval): Boolean = contains(interval)

  def isEmpty: Boolean = intervals.isEmpty
  def nonEmpty: Boolean = intervals.nonEmpty

  /** @return the total count of discrete values in the tree */
  def size: Long = intervals.iterator.map((start, end) => end - start + 1).sum

  /** Adds a single value to the tree.
    *
    * @param value the value to add
    * @return a new diet containing the value
    */
  def add(value: Long): Diet = add(value, value)

  /** Adds an inclusive range to the tree.
    *
    * @param start the start of the range (inclusive)
    * @param end the end of the range (inclusive)
    * @return a new diet containing all values in the range
    */
  def add(start: Long, end: Long): Diet =
    if start > end then this
    else
      // merge with the interval before `start` when that interval reaches `start`
      val (mergeStart, mergeEnd) = intervals.maxBefore(start) match
        case Some((s, e)) if Diet.reaches(start, e) => (s, end max e)
        case _ => (start, end)

      // find all intervals that `mergeStart..mergeEnd` overlaps or abuts
      intervals.minAfter(start) match
        case Some((s, e)) if Diet.reaches(s, mergeEnd) =>
          if e >= mergeEnd then // single interval merge hot path
            if s == mergeStart then this // `s..e` encloses `start..end`
            else Diet(intervals.removed(s).updated(mergeStart, e))
          else
            // at least one overlap, collect the rest
            val absorbed = intervals.iteratorFrom(start).takeWhile((s2, _) => Diet.reaches(s2, mergeEnd)).toList
            val finalEnd = absorbed.last._2 max mergeEnd
            Diet((intervals -- absorbed.iterator.map(_._1)).updated(mergeStart, finalEnd))
        case _ => Diet(intervals.updated(mergeStart, mergeEnd))

  /** Adds a range to this diet. The range is converted to increasing, so `5 to 3 by -1` will still add `3 to 5`.
    *
    * @param range the range to add
    * @return a new diet containing all values in the range
    * @throws IllegalArgumentException if the range has a step other than 1
    */
  def add(range: Range): Diet = add(Interval(range))
  def add(range: NumericRange[Long]): Diet = add(Interval(range))
  def add(interval: Interval): Diet = add(interval.start, interval.end)

  def +(value: Long): Diet = add(value)
  def +(start: Long, end: Long): Diet = add(start, end)
  def +(range: Range): Diet = add(range)
  def +(range: NumericRange[Long]): Diet = add(range)
  def +(interval: Interval): Diet = add(interval)

  /** Removes a single value from the tree.
    *
    * @param value the value to remove
    * @return a new diet without the value
    */
  def remove(value: Long): Diet = remove(value, value)

  /** Removes an inclusive range from this diet.
    *
    * @param start the start of the range to remove (inclusive)
    * @param end the end of the range to remove (inclusive)
    * @return a new diet with the range removed
    */
  def remove(start: Long, end: Long): Diet =
    if start > end then this
    else
      // handle interval that may overlap at the start
      val baseIntervals =
        intervals.maxBefore(start) match
          case Some((s, e)) if e >= start =>
            val withLeft = intervals.updated(s, start - 1)
            if e > end then withLeft.updated(end + 1, e) else withLeft
          case _ => intervals

      // handle intervals completely within the range and the one that may extend past end
      val affected = baseIntervals.iteratorFrom(start).takeWhile((s, _) => s <= end)
      val finalIntervals = affected.foldLeft(baseIntervals) { case (acc, (s, e)) =>
        val removed = acc.removed(s)
        if e > end then removed.updated(end + 1, e) else removed
      }

      Diet(finalIntervals)

  /** Removes a range from this diet. The range is converted to increasing, so `5 to 3 by -1` will still remove `3 to 5`.
    *
    * @param range the range to remove
    * @return a new diet with the range removed
    * @throws IllegalArgumentException if the range has a step other than 1
    */
  def remove(range: Range): Diet = remove(Interval(range))
  def remove(range: NumericRange[Long]): Diet = remove(Interval(range))
  def remove(interval: Interval): Diet = remove(interval.start, interval.end)

  def -(value: Long): Diet = remove(value)
  def -(start: Long, end: Long): Diet = remove(start, end)
  def -(range: Range): Diet = remove(range)
  def -(range: NumericRange[Long]): Diet = remove(range)
  def -(interval: Interval): Diet = remove(interval)

  /** Returns the union of this diet and another.
    *
    * @param rhs the other diet
    * @return a new diet containing all values from both diets
    */
  def union(rhs: Diet): Diet =
    val (big, small) = if intervals.size >= rhs.intervals.size then (this, rhs) else (rhs, this)
    small.intervals.foldLeft(big) { case (diet, (start, end)) => diet + (start, end) }

  def ++(rhs: Diet): Diet = union(rhs)

  /** Returns the intersection of this diet and another.
    *
    * @param rhs the other diet
    * @return a new diet containing only values present in both diets
    */
  def intersect(rhs: Diet): Diet =
    val (big, small) = if intervals.size >= rhs.intervals.size then (this, rhs) else (rhs, this)
    def overlaps(start: Long, end: Long): Iterator[(Long, Long)] =
      val scanFrom = big.intervals.maxBefore(start).filter((_, e) => e >= start).fold(start)(_._1)
      big.intervals
        .iteratorFrom(scanFrom)
        .takeWhile((s, _) => s <= end)
        .map((otherStart, otherEnd) => (start max otherStart, end min otherEnd))

    Diet(small.intervals.flatMap(overlaps))

  def &(rhs: Diet): Diet = intersect(rhs)

  /** Returns the difference of this diet and another (this - rhs).
    *
    * @param rhs the other diet
    * @return a new diet containing values in this diet but not in rhs
    */
  def diff(rhs: Diet): Diet =
    rhs.intervals.foldLeft(this) { case (diet, (start, end)) => diet - (start, end) }

  def --(rhs: Diet): Diet = diff(rhs)

  /** @return an iterator over this diet's intervals, in increasing order */
  def iterator: Iterator[Interval] = intervals.iterator.map(_.toInterval)

  /** @return an iterator over all discrete values in this diet */
  def valuesIterator: Iterator[Long] = iterator.flatten

  /** Returns the missing values between consecutive intervals of this diet. Only gaps enclosed by
    * [min, max] are included: the values below `min` and above `max` are not gaps.
    *
    * @return an iterator over the gaps between this diet's intervals, in increasing order
    */
  def gaps: Iterator[Interval] =
    intervals.iterator.sliding2.map { case ((_, end), (nextStart, _)) =>
      Interval(end + 1, nextStart - 1)
    }

  def min: Long = intervals.head._1
  def minOption: Option[Long] = intervals.headOption.map(_._1)
  def max: Long = intervals.last._2
  def maxOption: Option[Long] = intervals.lastOption.map(_._2)

  override def toString: String =
    intervals.map((s, e) => if s == e then s.toString else s"$s..$e").mkString("Diet(", ", ", ")")
