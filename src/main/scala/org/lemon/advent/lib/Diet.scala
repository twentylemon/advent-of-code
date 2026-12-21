package org.lemon.advent.lib

import scala.annotation.{tailrec, targetName}
import scala.collection.AbstractIterator
import scala.collection.immutable.NumericRange
import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*
import scala.util.hashing.MurmurHash3

private object GenericDiet:
  def empty[N: Integral]: Diet[N] = emptyTree

  private def emptyTree[N: Integral]: GenericDiet[N] = new GenericDiet(null.asInstanceOf[Interval[N]], null, null, 0)

  def apply[N: Integral](values: N*): Diet[N] = apply(values)
  def apply[N: Integral](values: IterableOnce[N]): Diet[N] = build(values.iterator.map(v => Interval(v, v)))

  def apply[N: Integral](range: Range): Diet[N] = empty.add(range)
  def apply[N: Integral](range: NumericRange[N]): Diet[N] = empty.add(range)
  def apply[N: Integral](interval: Interval[N]): Diet[N] = empty.add(interval)

  @targetName("fromIntervals")
  def apply[N: Integral](intervals: IterableOnce[Interval[N]]): Diet[N] = build(intervals.iterator)

  @targetName("fromIntervalPairs")
  def apply[N: Integral](intervals: IterableOnce[(N, N)]): Diet[N] = build(intervals.iterator.map(Interval(_, _)))

  @targetName("fromRanges")
  def apply[N: Integral](ranges: IterableOnce[Range]): Diet[N] = build(ranges.iterator.map(Interval[N](_)))

  @targetName("fromNumericRanges")
  def apply[N: Integral](ranges: IterableOnce[NumericRange[N]]): Diet[N] = build(ranges.iterator.map(Interval(_)))

  private def build[N: Integral](intervals: Iterator[Interval[N]]): Diet[N] =
    val merged = intervals
      .filter(_.nonEmpty)
      .toSeq
      .sortWith(_.start < _.start)
      .foldLeft(Vector.empty[Interval[N]]) {
        case (acc, next) if acc.nonEmpty && (acc.last.intersects(next) || acc.last.abuts(next)) =>
          acc.updated(acc.size - 1, Interval(acc.last.start, acc.last.end max next.end))
        case (acc, next) => acc :+ next
      }
    val empty = emptyTree
    def tree(from: Int, until: Int): GenericDiet[N] =
      if from == until then empty
      else
        val mid = (from + until) >>> 1
        node(merged(mid), tree(from, mid), tree(mid + 1, until))
    tree(0, merged.size)

  private def node[N: Integral](interval: Interval[N], left: GenericDiet[N], right: GenericDiet[N]): GenericDiet[N] =
    new GenericDiet(interval, left, right, (left.height max right.height) + 1)

  private def balance[N: Integral](interval: Interval[N], left: GenericDiet[N], right: GenericDiet[N]): GenericDiet[N] =
    if left.height > right.height + 1 then
      val (outer, inner) = (left.left, left.right)
      if outer.height >= inner.height then node(left.interval, outer, node(interval, inner, right))
      else node(inner.interval, node(left.interval, outer, inner.left), node(interval, inner.right, right))
    else if right.height > left.height + 1 then
      val (inner, outer) = (right.left, right.right)
      if outer.height >= inner.height then node(right.interval, node(interval, left, inner), outer)
      else node(inner.interval, node(interval, left, inner.left), node(right.interval, inner.right, outer))
    else node(interval, left, right)

  private def join[N: Integral](left: GenericDiet[N], interval: Interval[N], right: GenericDiet[N]): GenericDiet[N] =
    if left.height > right.height + 1 then balance(left.interval, left.left, join(left.right, interval, right))
    else if right.height > left.height + 1 then balance(right.interval, join(left, interval, right.left), right.right)
    else node(interval, left, right)

  private def concat[N: Integral](left: GenericDiet[N], right: GenericDiet[N]): GenericDiet[N] =
    if left.isEmpty then right
    else if right.isEmpty then left
    else join(left, right.leftmost.interval, right.withoutFirst)

  private def inOrder[N: Integral](root: GenericDiet[N], from: N): Iterator[Interval[N]] =
    new AbstractIterator[Interval[N]]:
      private val nodes = new Array[GenericDiet[N]](root.height)
      private var top = 0
      spine(root)

      @tailrec
      private def spine(diet: GenericDiet[N]): Unit =
        if diet.nonEmpty then
          if diet.interval.end < from then spine(diet.right)
          else
            nodes(top) = diet
            top += 1
            spine(diet.left)

      def hasNext: Boolean = top > 0
      def next(): Interval[N] =
        if top == 0 then Iterator.empty.next()
        top -= 1
        val diet = nodes(top)
        spine(diet.right)
        diet.interval

/** A Discrete Interval Encoding Tree for storing sets of discrete values by encoding contiguous intervals
  * as single entries. When new ranges are added or removed, they are merged/split with existing intervals.
  *
  * Each node holds one interval, with the intervals before it on its left and those after it on its right, and the
  * heights of its two sides differ by at most one. An empty diet has height 0.
  *
  * @param interval this node's interval, which an empty diet doesn't have
  * @param left the intervals before this one
  * @param right the intervals after this one
  * @param height the height of this tree
  * @tparam N the numeric type of values stored
  */
private case class GenericDiet[@specialize(Int, Long) N: Integral] private (
    private val interval: Interval[N],
    private val left: GenericDiet[N],
    private val right: GenericDiet[N],
    private val height: Int,
) extends DietOps[N] with (N => Boolean):
  import GenericDiet.{balance, build, concat, emptyTree, inOrder, join, node}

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
  def contains(start: N, end: N): Boolean = contains(Interval(start, end))

  def contains(range: Range): Boolean = contains(Interval[N](range))
  def contains(range: NumericRange[N]): Boolean = contains(Interval(range))

  /** Returns whether this tree contains an entire interval.
    *
    * @param interval the interval to check
    * @return true if all values in the interval are contained in this diet
    */
  def contains(interval: Interval[N]): Boolean =
    if interval.isEmpty then true
    else
      val floor = lastStartingBy(interval.start)
      floor.nonEmpty && floor.interval.containsSlice(interval)

  override def apply(value: N): Boolean = contains(value)
  def apply(start: N, end: N): Boolean = contains(start, end)
  def apply(range: Range): Boolean = contains(range)
  def apply(range: NumericRange[N]): Boolean = contains(range)
  def apply(interval: Interval[N]): Boolean = contains(interval)

  def isEmpty: Boolean = height == 0
  def nonEmpty: Boolean = !isEmpty

  /** @return the total count of discrete values in the tree */
  def size: N = if isEmpty then `0` else left.size + interval.length + right.size

  /** Adds a single value to the tree.
    *
    * @param value the value to add
    * @return a new diet containing the value
    */
  def add(value: N): Diet[N] = add(value, value)

  /** Adds an inclusive range to the tree.
    *
    * @param start the start of the range (inclusive)
    * @param end the end of the range (inclusive)
    * @return a new diet containing all values in the range
    */
  def add(start: N, end: N): Diet[N] = add(Interval(start, end))

  /** Adds a range to this diet. The range is converted to increasing, so `5 to 3 by -1` will still add `3 to 5`.
    *
    * @param range the range to add
    * @return a new diet containing all values in the range
    * @throws IllegalArgumentException if the range has a step other than 1
    */
  def add(range: Range): Diet[N] = add(Interval[N](range))
  def add(range: NumericRange[N]): Diet[N] = add(Interval(range))

  /** Adds an interval to this diet.
    *
    * @param interval the interval to add
    * @return a new diet containing all values in the interval
    */
  def add(interval: Interval[N]): Diet[N] =
    if interval.isEmpty then this
    else
      // `interval.start - 1` and `interval.end + 1` overflow at the type's limits, with nothing beyond to touch
      val touchFrom = if interval.start - `1` < interval.start then interval.start - `1` else interval.start
      val touchTo = if interval.end + `1` > interval.end then interval.end + `1` else interval.end
      val first = firstEndingFrom(touchFrom)
      if first.isEmpty || first.interval.start > touchTo then inserted(interval)
      else if first.interval.containsSlice(interval) then this
      else
        val last = if first.interval.end >= touchTo then first else lastStartingBy(touchTo)
        val mergeStart = interval.start min first.interval.start
        val mergeEnd = interval.end max last.interval.end
        val merged =
          if mergeStart == interval.start && mergeEnd == interval.end then interval
          else Interval(mergeStart, mergeEnd)
        if first eq last then replaced(first, merged)
        else join(endingBefore(touchFrom), merged, startingAfter(touchTo))

  private def inserted(added: Interval[N]): GenericDiet[N] =
    if isEmpty then node(added, this, this)
    else if added.start < interval.start then balance(interval, left.inserted(added), right)
    else balance(interval, left, right.inserted(added))

  private def replaced(target: GenericDiet[N], merged: Interval[N]): GenericDiet[N] =
    if this eq target then node(merged, left, right)
    else if merged.start < interval.start then node(interval, left.replaced(target, merged), right)
    else node(interval, left, right.replaced(target, merged))

  def +(value: N): Diet[N] = add(value)
  def +(start: N, end: N): Diet[N] = add(start, end)
  def +(range: Range): Diet[N] = add(range)
  def +(range: NumericRange[N]): Diet[N] = add(range)
  def +(interval: Interval[N]): Diet[N] = add(interval)

  /** Removes a single value from the tree.
    *
    * @param value the value to remove
    * @return a new diet without the value
    */
  def remove(value: N): Diet[N] = remove(value, value)

  /** Removes an inclusive range from this diet.
    *
    * @param start the start of the range to remove (inclusive)
    * @param end the end of the range to remove (inclusive)
    * @return a new diet with the range removed
    */
  def remove(start: N, end: N): Diet[N] = remove(Interval(start, end))

  /** Removes a range from this diet. The range is converted to increasing, so `5 to 3 by -1` will still remove `3 to 5`.
    *
    * @param range the range to remove
    * @return a new diet with the range removed
    * @throws IllegalArgumentException if the range has a step other than 1
    */
  def remove(range: Range): Diet[N] = remove(Interval[N](range))
  def remove(range: NumericRange[N]): Diet[N] = remove(Interval(range))

  /** Removes an interval from this diet.
    *
    * @param interval the interval to remove
    * @return a new diet with the interval removed
    */
  def remove(interval: Interval[N]): Diet[N] =
    if interval.isEmpty then this
    else
      val first = firstEndingFrom(interval.start)
      if first.isEmpty || first.interval.start > interval.end then this
      else
        val last = if first.interval.end >= interval.end then first else lastStartingBy(interval.end)
        if first eq last then carved(first, interval)
        else
          val (firstStart, lastEnd) = (first.interval.start, last.interval.end)
          val (before, after) = (endingBefore(interval.start), startingAfter(interval.end))
          val lower =
            if firstStart < interval.start then join(before, Interval(firstStart, interval.start - `1`), emptyTree)
            else before
          val upper =
            if lastEnd > interval.end then join(emptyTree, Interval(interval.end + `1`, lastEnd), after)
            else after
          concat(lower, upper)

  private def carved(target: GenericDiet[N], cut: Interval[N]): GenericDiet[N] =
    if this eq target then
      if interval.start < cut.start && interval.end > cut.end then
        balance(Interval(interval.start, cut.start - `1`), left, right.inserted(Interval(cut.end + `1`, interval.end)))
      else if interval.start < cut.start then node(Interval(interval.start, cut.start - `1`), left, right)
      else if interval.end > cut.end then node(Interval(cut.end + `1`, interval.end), left, right)
      else concat(left, right)
    else if cut.start < interval.start then balance(interval, left.carved(target, cut), right)
    else balance(interval, left, right.carved(target, cut))

  def -(value: N): Diet[N] = remove(value)
  def -(start: N, end: N): Diet[N] = remove(start, end)
  def -(range: Range): Diet[N] = remove(range)
  def -(range: NumericRange[N]): Diet[N] = remove(range)
  def -(interval: Interval[N]): Diet[N] = remove(interval)

  /** Returns the union of this diet and another.
    *
    * @param rhs the other diet
    * @return a new diet containing all values from both diets
    */
  def union(rhs: Diet[N]): Diet[N] =
    val other = treeOf(rhs)
    val (big, small) = if height >= other.height then (this, other) else (other, this)
    small.iterator.foldLeft[Diet[N]](big)((diet, interval) => diet + interval)

  def ++(rhs: Diet[N]): Diet[N] = union(rhs)

  /** Returns the intersection of this diet and another.
    *
    * @param rhs the other diet
    * @return a new diet containing only values present in both diets
    */
  def intersect(rhs: Diet[N]): Diet[N] =
    val other = treeOf(rhs)
    val (big, small) = if height >= other.height then (this, other) else (other, this)
    def overlaps(interval: Interval[N]): Iterator[Interval[N]] =
      inOrder(big, interval.start).takeWhile(_.start <= interval.end).map(_ & interval)

    build(small.iterator.flatMap(overlaps))

  def &(rhs: Diet[N]): Diet[N] = intersect(rhs)

  /** Returns the difference of this diet and another (this - rhs).
    *
    * @param rhs the other diet
    * @return a new diet containing values in this diet but not in rhs
    */
  def diff(rhs: Diet[N]): Diet[N] =
    rhs.iterator.foldLeft[Diet[N]](this)((diet, interval) => diet - interval)

  def --(rhs: Diet[N]): Diet[N] = diff(rhs)

  /** @return an iterator over this diet's intervals, in increasing order */
  def iterator: Iterator[Interval[N]] = if isEmpty then Iterator.empty else inOrder(this, leftmost.interval.start)

  /** @return an iterator over all discrete values in this diet */
  def valuesIterator: Iterator[N] = iterator.flatten

  /** Returns the missing values between consecutive intervals of this diet. Only gaps enclosed by
    * [min, max] are included: the values below `min` and above `max` are not gaps.
    *
    * @return an iterator over the gaps between this diet's intervals, in increasing order
    */
  def gaps: Iterator[Interval[N]] =
    iterator.sliding2.map((before, after) => Interval(before.end + `1`, after.start - `1`))

  def min: N = minOption.get
  def minOption: Option[N] = Option.when(nonEmpty)(leftmost.interval.start)
  def max: N = maxOption.get
  def maxOption: Option[N] = Option.when(nonEmpty)(rightmost.interval.end)

  private def treeOf(diet: Diet[N]): GenericDiet[N] = diet.asInstanceOf[GenericDiet[N]]

  @tailrec
  private def leftmost: GenericDiet[N] = if left.isEmpty then this else left.leftmost

  @tailrec
  private def rightmost: GenericDiet[N] = if right.isEmpty then this else right.rightmost

  private def withoutFirst: GenericDiet[N] =
    if left.isEmpty then right else balance(interval, left.withoutFirst, right)

  private def endingBefore(value: N): GenericDiet[N] =
    if isEmpty then this
    else if interval.end < value then join(left, interval, right.endingBefore(value))
    else left.endingBefore(value)

  private def startingAfter(value: N): GenericDiet[N] =
    if isEmpty then this
    else if interval.start > value then join(left.startingAfter(value), interval, right)
    else right.startingAfter(value)

  private def firstEndingFrom(value: N): GenericDiet[N] =
    if isEmpty then this
    else if interval.end < value then right.firstEndingFrom(value)
    else
      val inLeft = left.firstEndingFrom(value)
      if inLeft.isEmpty then this else inLeft

  private def lastStartingBy(value: N): GenericDiet[N] =
    if isEmpty then this
    else if interval.start > value then left.lastStartingBy(value)
    else
      val inRight = right.lastStartingBy(value)
      if inRight.isEmpty then this else inRight

  override def equals(that: Any): Boolean = that match
    case that: DietOps[?] => iterator.sameElements(that.iterator)
    case _ => false

  override def hashCode: Int = MurmurHash3.orderedHash(iterator)

  override def toString: String =
    iterator.map { case Interval(s, e) => if s == e then s.toString else s"$s..$e" }.mkString("Diet(", ", ", ")")
