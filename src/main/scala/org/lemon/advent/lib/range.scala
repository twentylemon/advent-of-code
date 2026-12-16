package org.lemon.advent.lib

import scala.annotation.targetName
import scala.collection.immutable.NumericRange
import scala.compiletime.{erasedValue, summonInline}

extension (range: Range)
  def toNumericRange[N: Integral]: NumericRange[N] =
    if range.isInclusive then NumericRange.inclusive(fromInt(range.start), fromInt(range.end), fromInt(range.step))
    else NumericRange(fromInt(range.start), fromInt(range.end), fromInt(range.step))

  def toInterval: Interval[Int] = IntInterval(range)

extension (range: NumericRange[Int])
  @targetName("intRangeToInterval")
  def toInterval: Interval[Int] = IntInterval(range)

extension (range: NumericRange[Long])
  @targetName("longRangeToInterval")
  def toInterval: Interval[Long] = LongInterval(range)

extension [N: Integral](range: NumericRange[N])
  def toInterval: GenericInterval[N] = GenericInterval(range)

extension (tuple: (Int, Int))
  @targetName("intPairToInterval")
  def toInterval: Interval[Int] = IntInterval(tuple._1, tuple._2)

extension (tuple: (Long, Long))
  @targetName("longPairToInterval")
  def toInterval: Interval[Long] = LongInterval(tuple._1, tuple._2)

extension [N: Integral](tuple: (N, N))
  def toInterval: GenericInterval[N] = GenericInterval(tuple._1, tuple._2)

/** A discrete range of values between `start` and `end` inclusive.
  * Differs from a Range in that it is always inclusive and has a fixed step of 1.
  * An interval is empty when `start > end`.
  *
  * @tparam N the numeric type of values stored
  */
type Interval[N] = N match
  case Int => IntInterval
  case Long => LongInterval
  case _ => GenericInterval[N]

object Interval:
  def apply(start: Int, end: Int): Interval[Int] = IntInterval(start, end)
  def apply(start: Long, end: Long): Interval[Long] = LongInterval(start, end)
  def apply[N: Integral](start: N, end: N): GenericInterval[N] = GenericInterval(start, end)

  def apply(range: Range): Interval[Int] = IntInterval(range)
  @targetName("fromIntRange")
  def apply(range: NumericRange[Int]): Interval[Int] = IntInterval(range)
  @targetName("fromLongRange")
  def apply(range: NumericRange[Long]): Interval[Long] = LongInterval(range)
  def apply[N: Integral](range: NumericRange[N]): GenericInterval[N] = GenericInterval(range)

  transparent inline def empty[N] = inline erasedValue[N] match
    case _: Int => IntInterval.empty
    case _: Long => LongInterval.empty
    case _ => GenericInterval.empty[N](using summonInline[Integral[N]])

  def unapply(interval: Interval[Int]): Interval[Int] = interval
  def unapply(interval: Interval[Long]): Interval[Long] = interval
  def unapply[N](interval: GenericInterval[N]): GenericInterval[N] = interval

/** A Discrete Interval Encoding Tree for storing sets of discrete values by encoding contiguous intervals
  * as single entries. When new ranges are added or removed, they are merged/split with existing intervals.
  *
  * @tparam N the numeric type of values stored
  */
type Diet[N] = N match
  case Int => IntDiet
  case Long => LongDiet
  case _ => GenericDiet[N]

object Diet:
  transparent inline def empty[N] = inline erasedValue[N] match
    case _: Int => IntDiet.empty
    case _: Long => LongDiet.empty
    case _ => GenericDiet.empty[N](using summonInline[Integral[N]])

  def apply(values: Int*): Diet[Int] = IntDiet(values)
  @targetName("ofLongs")
  def apply(values: Long*): Diet[Long] = LongDiet(values)
  def apply[N: Integral](values: N*): GenericDiet[N] = GenericDiet(values)

  @targetName("fromInts")
  def apply(values: IterableOnce[Int]): Diet[Int] = IntDiet(values)
  @targetName("fromLongs")
  def apply(values: IterableOnce[Long]): Diet[Long] = LongDiet(values)
  def apply[N: Integral](values: IterableOnce[N]): GenericDiet[N] = GenericDiet(values)

  def apply(range: Range): Diet[Int] = IntDiet(range)
  @targetName("fromIntRange")
  def apply(range: NumericRange[Int]): Diet[Int] = IntDiet(range)
  @targetName("fromLongRange")
  def apply(range: NumericRange[Long]): Diet[Long] = LongDiet(range)
  def apply[N: Integral](range: NumericRange[N]): GenericDiet[N] = GenericDiet(range)

  def apply(interval: Interval[Int]): Diet[Int] = IntDiet(interval)
  def apply(interval: Interval[Long]): Diet[Long] = LongDiet(interval)
  def apply[N: Integral](interval: GenericInterval[N]): GenericDiet[N] = GenericDiet(interval)

  @targetName("fromIntIntervals")
  def apply(intervals: IterableOnce[Interval[Int]]): Diet[Int] = IntDiet(intervals)
  @targetName("fromLongIntervals")
  def apply(intervals: IterableOnce[Interval[Long]]): Diet[Long] = LongDiet(intervals)
  @targetName("fromIntervals")
  def apply[N: Integral](intervals: IterableOnce[GenericInterval[N]]): GenericDiet[N] = GenericDiet(intervals)

  @targetName("fromIntPairs")
  def apply(intervals: IterableOnce[(Int, Int)]): Diet[Int] = IntDiet(intervals)
  @targetName("fromLongPairs")
  def apply(intervals: IterableOnce[(Long, Long)]): Diet[Long] = LongDiet(intervals)
  @targetName("fromIntervalPairs")
  def apply[N: Integral](intervals: IterableOnce[(N, N)]): GenericDiet[N] = GenericDiet(intervals)

  @targetName("fromRanges")
  def apply(ranges: IterableOnce[Range]): Diet[Int] = IntDiet(ranges)

  @targetName("fromIntNumericRanges")
  def apply(ranges: IterableOnce[NumericRange[Int]]): Diet[Int] = IntDiet(ranges)
  @targetName("fromLongNumericRanges")
  def apply(ranges: IterableOnce[NumericRange[Long]]): Diet[Long] = LongDiet(ranges)
  @targetName("fromNumericRanges")
  def apply[N: Integral](ranges: IterableOnce[NumericRange[N]]): GenericDiet[N] = GenericDiet(ranges)
