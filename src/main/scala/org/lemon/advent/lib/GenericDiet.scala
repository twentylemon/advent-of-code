package org.lemon.advent.lib

import scala.annotation.targetName
import scala.collection.immutable.{NumericRange, TreeMap}
import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

object GenericDiet:
  def empty[N: Integral]: GenericDiet[N] = GenericDiet(TreeMap.empty[N, N])

  // whether an interval starting at `s` overlaps or abuts one ending at `e`, without overflowing `e + 1`
  private def reaches[N: Integral](s: N, e: N): Boolean = s <= e || s - `1` == e

  private def build[N: Integral](intervals: Iterator[GenericInterval[N]]): GenericDiet[N] =
    val merged = intervals
      .filter(_.nonEmpty)
      .toSeq
      .sortBy(_.start)
      .foldLeft(List.empty[(N, N)]) {
        case ((s, e) :: rest, interval) if reaches(interval.start, e) => (s, e max interval.end) :: rest
        case (acc, interval) => (interval.start, interval.end) :: acc
      }
    GenericDiet((TreeMap.newBuilder[N, N] ++= merged).result())

  def apply[N: Integral](values: N*): GenericDiet[N] = apply(values)
  def apply[N: Integral](values: IterableOnce[N]): GenericDiet[N] =
    build(values.iterator.map(v => GenericInterval(v, v)))

  def apply[N: Integral](range: Range): GenericDiet[N] = empty[N].add(range)
  def apply[N: Integral](range: NumericRange[N]): GenericDiet[N] = empty[N].add(range)
  def apply[N: Integral](interval: GenericInterval[N]): GenericDiet[N] = empty[N].add(interval)

  @targetName("fromIntervals")
  def apply[N: Integral](intervals: IterableOnce[GenericInterval[N]]): GenericDiet[N] = build(intervals.iterator)

  @targetName("fromIntervalPairs")
  def apply[N: Integral](intervals: IterableOnce[(N, N)]): GenericDiet[N] =
    build(intervals.iterator.map(GenericInterval(_, _)))

  @targetName("fromRanges")
  def apply[N: Integral](ranges: IterableOnce[Range]): GenericDiet[N] =
    build(ranges.iterator.map(GenericInterval[N](_)))

  @targetName("fromNumericRanges")
  def apply[N: Integral](ranges: IterableOnce[NumericRange[N]]): GenericDiet[N] =
    build(ranges.iterator.map(GenericInterval(_)))

/** A Discrete GenericInterval Encoding Tree for storing sets of discrete values by encoding contiguous intervals
  * as single entries. When new ranges are added or removed, they are merged/split with existing intervals.
  *
  * @param intervals the underlying interval storage, mapping each interval's start to its end (inclusive)
  * @tparam N the numeric type of values stored
  */
case class GenericDiet[N: Integral] private (intervals: TreeMap[N, N]) extends (N => Boolean):
  /** Returns whether this tree contains the given value.
    *
    * @param value the value to check
    * @return true if the value is contained in any interval
    */
  def contains(value: N): Boolean = contains(value, value)

  /** Returns whether this tree contains an entire range.
    *
    * @param start the start of the range to check (inclusive)
    * @param end the end of the range to check (inclusive)
    * @return true if all values in [start, end] are contained in this diet
    */
  def contains(start: N, end: N): Boolean =
    if start > end then true
    else
      // the interval starting at or before `start`; when `start + 1` overflows, that is the last interval
      val next = start + `1`
      val floor = if next > start then intervals.maxBefore(next) else intervals.lastOption
      floor.exists((s, e) => start >= s && end <= e)

  def contains(range: Range): Boolean = contains(GenericInterval[N](range))
  def contains(range: NumericRange[N]): Boolean = contains(GenericInterval(range))
  def contains(interval: GenericInterval[N]): Boolean = contains(interval.start, interval.end)

  override def apply(value: N): Boolean = contains(value)
  def apply(start: N, end: N): Boolean = contains(start, end)
  def apply(range: Range): Boolean = contains(range)
  def apply(range: NumericRange[N]): Boolean = contains(range)
  def apply(interval: GenericInterval[N]): Boolean = contains(interval)

  def isEmpty: Boolean = intervals.isEmpty
  def nonEmpty: Boolean = intervals.nonEmpty

  /** @return the total count of discrete values in the tree */
  def size: N = intervals.iterator.map((start, end) => end - start + `1`).sum

  /** Adds a single value to the tree.
    *
    * @param value the value to add
    * @return a new diet containing the value
    */
  def add(value: N): GenericDiet[N] = add(value, value)

  /** Adds an inclusive range to the tree.
    *
    * @param start the start of the range (inclusive)
    * @param end the end of the range (inclusive)
    * @return a new diet containing all values in the range
    */
  def add(start: N, end: N): GenericDiet[N] =
    if start > end then this
    else
      // merge with the interval before `start` when that interval reaches `start`
      val (mergeStart, mergeEnd) = intervals.maxBefore(start) match
        case Some((s, e)) if GenericDiet.reaches(start, e) => (s, end max e)
        case _ => (start, end)

      // find all intervals that `mergeStart..mergeEnd` overlaps or abuts
      intervals.minAfter(start) match
        case Some((s, e)) if GenericDiet.reaches(s, mergeEnd) =>
          if e >= mergeEnd then // single interval merge hot path
            if s == mergeStart then this // `s..e` encloses `start..end`
            else GenericDiet(intervals.removed(s).updated(mergeStart, e))
          else
            // at least one overlap, collect the rest
            val absorbed = intervals.iteratorFrom(start).takeWhile((s2, _) => GenericDiet.reaches(s2, mergeEnd)).toList
            val finalEnd = absorbed.last._2 max mergeEnd
            GenericDiet((intervals -- absorbed.iterator.map(_._1)).updated(mergeStart, finalEnd))
        case _ => GenericDiet(intervals.updated(mergeStart, mergeEnd))

  /** Adds a range to this diet. The range is converted to increasing, so `5 to 3 by -1` will still add `3 to 5`.
    *
    * @param range the range to add
    * @return a new diet containing all values in the range
    * @throws IllegalArgumentException if the range has a step other than 1
    */
  def add(range: Range): GenericDiet[N] = add(GenericInterval[N](range))
  def add(range: NumericRange[N]): GenericDiet[N] = add(GenericInterval(range))
  def add(interval: GenericInterval[N]): GenericDiet[N] = add(interval.start, interval.end)

  def +(value: N): GenericDiet[N] = add(value)
  def +(start: N, end: N): GenericDiet[N] = add(start, end)
  def +(range: Range): GenericDiet[N] = add(range)
  def +(range: NumericRange[N]): GenericDiet[N] = add(range)
  def +(interval: GenericInterval[N]): GenericDiet[N] = add(interval)

  /** Removes a single value from the tree.
    *
    * @param value the value to remove
    * @return a new diet without the value
    */
  def remove(value: N): GenericDiet[N] = remove(value, value)

  /** Removes an inclusive range from this diet.
    *
    * @param start the start of the range to remove (inclusive)
    * @param end the end of the range to remove (inclusive)
    * @return a new diet with the range removed
    */
  def remove(start: N, end: N): GenericDiet[N] =
    if start > end then this
    else
      // handle interval that may overlap at the start
      val baseIntervals =
        intervals.maxBefore(start) match
          case Some((s, e)) if e >= start =>
            val withLeft = intervals.updated(s, start - `1`)
            if e > end then withLeft.updated(end + `1`, e) else withLeft
          case _ => intervals

      // handle intervals completely within the range and the one that may extend past end
      val affected = baseIntervals.iteratorFrom(start).takeWhile((s, _) => s <= end)
      val finalIntervals = affected.foldLeft(baseIntervals) { case (acc, (s, e)) =>
        val removed = acc.removed(s)
        if e > end then removed.updated(end + `1`, e) else removed
      }

      GenericDiet(finalIntervals)

  /** Removes a range from this diet. The range is converted to increasing, so `5 to 3 by -1` will still remove `3 to 5`.
    *
    * @param range the range to remove
    * @return a new diet with the range removed
    * @throws IllegalArgumentException if the range has a step other than 1
    */
  def remove(range: Range): GenericDiet[N] = remove(GenericInterval[N](range))
  def remove(range: NumericRange[N]): GenericDiet[N] = remove(GenericInterval(range))
  def remove(interval: GenericInterval[N]): GenericDiet[N] = remove(interval.start, interval.end)

  def -(value: N): GenericDiet[N] = remove(value)
  def -(start: N, end: N): GenericDiet[N] = remove(start, end)
  def -(range: Range): GenericDiet[N] = remove(range)
  def -(range: NumericRange[N]): GenericDiet[N] = remove(range)
  def -(interval: GenericInterval[N]): GenericDiet[N] = remove(interval)

  /** Returns the union of this diet and another.
    *
    * @param rhs the other diet
    * @return a new diet containing all values from both diets
    */
  def union(rhs: GenericDiet[N]): GenericDiet[N] =
    val (big, small) = if intervals.size >= rhs.intervals.size then (this, rhs) else (rhs, this)
    small.intervals.foldLeft(big) { case (diet, (start, end)) => diet + (start, end) }

  def ++(rhs: GenericDiet[N]): GenericDiet[N] = union(rhs)

  /** Returns the intersection of this diet and another.
    *
    * @param rhs the other diet
    * @return a new diet containing only values present in both diets
    */
  def intersect(rhs: GenericDiet[N]): GenericDiet[N] =
    val (big, small) = if intervals.size >= rhs.intervals.size then (this, rhs) else (rhs, this)
    def overlaps(start: N, end: N): Iterator[(N, N)] =
      val scanFrom = big.intervals.maxBefore(start).filter((_, e) => e >= start).fold(start)(_._1)
      big.intervals
        .iteratorFrom(scanFrom)
        .takeWhile((s, _) => s <= end)
        .map((otherStart, otherEnd) => (start max otherStart, end min otherEnd))

    GenericDiet(small.intervals.flatMap(overlaps))

  def &(rhs: GenericDiet[N]): GenericDiet[N] = intersect(rhs)

  /** Returns the difference of this diet and another (this - rhs).
    *
    * @param rhs the other diet
    * @return a new diet containing values in this diet but not in rhs
    */
  def diff(rhs: GenericDiet[N]): GenericDiet[N] =
    rhs.intervals.foldLeft(this) { case (diet, (start, end)) => diet - (start, end) }

  def --(rhs: GenericDiet[N]): GenericDiet[N] = diff(rhs)

  /** @return an iterator over this diet's intervals, in increasing order */
  def iterator: Iterator[GenericInterval[N]] = intervals.iterator.map((start, end) => GenericInterval(start, end))

  /** @return an iterator over all discrete values in this diet */
  def valuesIterator: Iterator[N] = iterator.flatten

  /** Returns the missing values between consecutive intervals of this diet. Only gaps enclosed by
    * [min, max] are included: the values below `min` and above `max` are not gaps.
    *
    * @return an iterator over the gaps between this diet's intervals, in increasing order
    */
  def gaps: Iterator[GenericInterval[N]] =
    intervals.iterator.sliding2.map { case ((_, end), (nextStart, _)) =>
      GenericInterval(end + `1`, nextStart - `1`)
    }

  def min: N = intervals.head._1
  def minOption: Option[N] = intervals.headOption.map(_._1)
  def max: N = intervals.last._2
  def maxOption: Option[N] = intervals.lastOption.map(_._2)

  override def toString: String =
    intervals.map((s, e) => if s == e then s.toString else s"$s..$e").mkString("Diet(", ", ", ")")
