package org.lemon.advent.lib

import scala.collection.immutable.TreeMap

object MinQueue:
  def empty[P: Ordering, A]: MinQueue[P, A] = Empty()
  def apply[P: Ordering, A](priority: P, a: A): MinQueue[P, A] = NonEmpty(priority, List(a), TreeMap.empty)

/** An immutable min priority queue, keeping elements of equal priority together in a bucket. */
enum MinQueue[P, A](using ord: Ordering[P]):
  case Empty[P: Ordering, A]() extends MinQueue[P, A]
  case NonEmpty[P: Ordering, A](priority: P, bucket: List[A], rest: TreeMap[P, List[A]]) extends MinQueue[P, A]

  /** Adds an element with the given priority.
    * @return a queue with the element added
    */
  def enqueue(priority: P, a: A): MinQueue[P, A] = this match
    case Empty() => NonEmpty(priority, List(a), TreeMap.empty)
    case NonEmpty(smallest, bucket, rest) =>
      val order = ord.compare(priority, smallest)
      if order < 0 then NonEmpty(priority, List(a), rest.updated(smallest, bucket))
      else if order == 0 then NonEmpty(smallest, a :: bucket, rest)
      else NonEmpty(smallest, bucket, rest.updated(priority, a :: rest.getOrElse(priority, Nil)))

  /** Removes an element with the smallest priority. Elements of equal priority come out LIFO.
    * @return the smallest priority, its element, and the rest of the queue, or `None` if this queue is empty
    */
  def dequeue: Option[(P, A, MinQueue[P, A])] = this match
    case Empty() => None
    case NonEmpty(smallest, bucket, rest) =>
      val next: MinQueue[P, A] =
        if bucket.tail.nonEmpty then NonEmpty(smallest, bucket.tail, rest)
        else if rest.isEmpty then Empty()
        else
          val (nextPriority, nextBucket) = rest.head
          NonEmpty(nextPriority, nextBucket, rest.tail)
      Some((smallest, bucket.head, next))
