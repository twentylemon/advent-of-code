package org.lemon.advent.lib

import scala.collection.immutable.NumericRange

extension (range: Range)
  def toNumericRange[N: Integral]: NumericRange[N] =
    if range.isInclusive then NumericRange.inclusive(fromInt(range.start), fromInt(range.end), fromInt(range.step))
    else NumericRange(fromInt(range.start), fromInt(range.end), fromInt(range.step))

  def toInterval: Interval[Int] = Interval(range)

extension [N: Integral](range: NumericRange[N])
  inline def toInterval: Interval[N] = Interval(range)

extension [N: Integral](tuple: (N, N))
  inline def toInterval: Interval[N] = Interval(tuple._1, tuple._2)
