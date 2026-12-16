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

extension [N](range: NumericRange[N])
  inline def toInterval: Interval[N] = Interval(range)

extension (tuple: (Int, Int))
  @targetName("intPairToInterval")
  def toInterval: Interval[Int] = IntInterval(tuple._1, tuple._2)

extension (tuple: (Long, Long))
  @targetName("longPairToInterval")
  def toInterval: Interval[Long] = LongInterval(tuple._1, tuple._2)

extension [N](tuple: (N, N))
  inline def toInterval: Interval[N] = Interval(tuple._1, tuple._2)

/** A discrete range of values between `start` and `end` inclusive.
  * Differs from a Range in that it is always inclusive and has a fixed step of 1.
  * An interval is empty when `start > end`.
  *
  * @tparam N the numeric type of values stored
  */
type Interval[N] <: IntervalOps[N] = N match
  case Int => IntInterval & IntervalOps[N]
  case Long => LongInterval & IntervalOps[N]
  case _ => GenericInterval[N]

object Interval:
  def apply(start: Int, end: Int): Interval[Int] = IntInterval(start, end)
  def apply(start: Long, end: Long): Interval[Long] = LongInterval(start, end)
  inline def apply[N](start: N, end: N): Interval[N] = (inline erasedValue[N] match {
    case _: Int => apply(start.asInstanceOf[Int], end.asInstanceOf[Int])
    case _: Long => apply(start.asInstanceOf[Long], end.asInstanceOf[Long])
    case _ =>
      summonInline[GenericInterval[N] =:= Interval[N]]
      GenericInterval(start, end)(using summonInline[Integral[N]])
  }).asInstanceOf[Interval[N]]

  def apply(range: Range): Interval[Int] = IntInterval(range)
  @targetName("fromIntRange")
  def apply(range: NumericRange[Int]): Interval[Int] = IntInterval(range)
  @targetName("fromLongRange")
  def apply(range: NumericRange[Long]): Interval[Long] = LongInterval(range)
  inline def apply[N](range: NumericRange[N]): Interval[N] = (inline erasedValue[N] match {
    case _: Int => apply(range.asInstanceOf[NumericRange[Int]])
    case _: Long => apply(range.asInstanceOf[NumericRange[Long]])
    case _ =>
      summonInline[GenericInterval[N] =:= Interval[N]]
      GenericInterval(range)(using summonInline[Integral[N]])
  }).asInstanceOf[Interval[N]]

  inline def empty[N]: Interval[N] = (inline erasedValue[N] match {
    case _: Int => IntInterval.empty
    case _: Long => LongInterval.empty
    case _ =>
      summonInline[GenericInterval[N] =:= Interval[N]]
      GenericInterval.empty[N](using summonInline[Integral[N]])
  }).asInstanceOf[Interval[N]]

  def unapply[N](interval: IntervalOps[N]): IntervalOps[N] = interval

/** A Discrete Interval Encoding Tree for storing sets of discrete values by encoding contiguous intervals
  * as single entries. When new ranges are added or removed, they are merged/split with existing intervals.
  *
  * @tparam N the numeric type of values stored
  */
type Diet[N] <: DietOps[N] = N match
  case Int => IntDiet & DietOps[N]
  case Long => LongDiet & DietOps[N]
  case _ => GenericDiet[N]

object Diet:
  inline def empty[N]: Diet[N] = (inline erasedValue[N] match {
    case _: Int => IntDiet.empty
    case _: Long => LongDiet.empty
    case _ =>
      summonInline[GenericDiet[N] =:= Diet[N]]
      GenericDiet.empty[N](using summonInline[Integral[N]])
  }).asInstanceOf[Diet[N]]

  @targetName("ofInts")
  def apply(values: Int*): Diet[Int] = IntDiet(values)
  @targetName("ofLongs")
  def apply(values: Long*): Diet[Long] = LongDiet(values)
  inline def apply[N](values: N*): Diet[N] = (inline erasedValue[N] match {
    case _: Int => apply(values.asInstanceOf[Seq[Int]]*)
    case _: Long => apply(values.asInstanceOf[Seq[Long]]*)
    case _ =>
      summonInline[GenericDiet[N] =:= Diet[N]]
      GenericDiet(values)(using summonInline[Integral[N]])
  }).asInstanceOf[Diet[N]]

  @targetName("fromInts")
  def apply(values: IterableOnce[Int]): Diet[Int] = IntDiet(values)
  @targetName("fromLongs")
  def apply(values: IterableOnce[Long]): Diet[Long] = LongDiet(values)
  inline def apply[N](values: IterableOnce[N]): Diet[N] = (inline erasedValue[N] match {
    case _: Int => apply(values.asInstanceOf[IterableOnce[Int]])
    case _: Long => apply(values.asInstanceOf[IterableOnce[Long]])
    case _ =>
      summonInline[GenericDiet[N] =:= Diet[N]]
      GenericDiet(values)(using summonInline[Integral[N]])
  }).asInstanceOf[Diet[N]]

  def apply(range: Range): Diet[Int] = IntDiet(range)
  @targetName("fromIntRange")
  def apply(range: NumericRange[Int]): Diet[Int] = IntDiet(range)
  @targetName("fromLongRange")
  def apply(range: NumericRange[Long]): Diet[Long] = LongDiet(range)
  inline def apply[N](range: NumericRange[N]): Diet[N] = (inline erasedValue[N] match {
    case _: Int => apply(range.asInstanceOf[NumericRange[Int]])
    case _: Long => apply(range.asInstanceOf[NumericRange[Long]])
    case _ =>
      summonInline[GenericDiet[N] =:= Diet[N]]
      GenericDiet(range)(using summonInline[Integral[N]])
  }).asInstanceOf[Diet[N]]

  @targetName("ofIntInterval")
  def apply(interval: Interval[Int]): Diet[Int] = IntDiet(interval)
  @targetName("ofLongInterval")
  def apply(interval: Interval[Long]): Diet[Long] = LongDiet(interval)
  inline def apply[N](interval: IntervalOps[N]): Diet[N] = (inline erasedValue[N] match {
    case _: Int => apply(interval.asInstanceOf[Interval[Int]])
    case _: Long => apply(interval.asInstanceOf[Interval[Long]])
    case _ =>
      summonInline[GenericDiet[N] =:= Diet[N]]
      GenericDiet(interval.asInstanceOf[Interval[N]])(using summonInline[Integral[N]])
  }).asInstanceOf[Diet[N]]

  @targetName("fromIntIntervals")
  def apply(intervals: IterableOnce[Interval[Int]]): Diet[Int] = IntDiet(intervals)
  @targetName("fromLongIntervals")
  def apply(intervals: IterableOnce[Interval[Long]]): Diet[Long] = LongDiet(intervals)
  @targetName("fromIntervals")
  inline def apply[N](intervals: IterableOnce[IntervalOps[N]]): Diet[N] = (inline erasedValue[N] match {
    case _: Int => apply(intervals.asInstanceOf[IterableOnce[Interval[Int]]])
    case _: Long => apply(intervals.asInstanceOf[IterableOnce[Interval[Long]]])
    case _ =>
      summonInline[GenericDiet[N] =:= Diet[N]]
      GenericDiet(intervals.asInstanceOf[IterableOnce[Interval[N]]])(using summonInline[Integral[N]])
  }).asInstanceOf[Diet[N]]

  @targetName("fromIntPairs")
  def apply(intervals: IterableOnce[(Int, Int)]): Diet[Int] = IntDiet(intervals)
  @targetName("fromLongPairs")
  def apply(intervals: IterableOnce[(Long, Long)]): Diet[Long] = LongDiet(intervals)
  @targetName("fromIntervalPairs")
  inline def apply[N](intervals: IterableOnce[(N, N)]): Diet[N] = (inline erasedValue[N] match {
    case _: Int => apply(intervals.asInstanceOf[IterableOnce[(Int, Int)]])
    case _: Long => apply(intervals.asInstanceOf[IterableOnce[(Long, Long)]])
    case _ =>
      summonInline[GenericDiet[N] =:= Diet[N]]
      GenericDiet(intervals)(using summonInline[Integral[N]])
  }).asInstanceOf[Diet[N]]

  @targetName("fromRanges")
  def apply(ranges: IterableOnce[Range]): Diet[Int] = IntDiet(ranges)

  @targetName("fromIntNumericRanges")
  def apply(ranges: IterableOnce[NumericRange[Int]]): Diet[Int] = IntDiet(ranges)
  @targetName("fromLongNumericRanges")
  def apply(ranges: IterableOnce[NumericRange[Long]]): Diet[Long] = LongDiet(ranges)
  @targetName("fromNumericRanges")
  inline def apply[N](ranges: IterableOnce[NumericRange[N]]): Diet[N] = (inline erasedValue[N] match {
    case _: Int => apply(ranges.asInstanceOf[IterableOnce[NumericRange[Int]]])
    case _: Long => apply(ranges.asInstanceOf[IterableOnce[NumericRange[Long]]])
    case _ =>
      summonInline[GenericDiet[N] =:= Diet[N]]
      GenericDiet(ranges)(using summonInline[Integral[N]])
  }).asInstanceOf[Diet[N]]
