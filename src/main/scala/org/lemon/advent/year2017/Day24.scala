package org.lemon.advent.year2017

import org.lemon.advent.lib.*

import scala.collection.immutable.BitSet

private object Day24:

  def parse(input: String) = input.linesIterator.map { case s"$a/$b" => (a.toInt, b.toInt) }.toIndexedSeq

  def bestBridge(components: Seq[(Int, Int)])(using Ordering[(Int, Int)]) =
    val indexed = components.zipWithIndex
    lazy val best: (Int, BitSet) => (Int, Int) = memoize { (port, used) =>
      indexed
        .filterNot((_, i) => used(i))
        .collect {
          case ((a, b), i) if a == port => (i, b)
          case ((a, b), i) if b == port => (i, a)
        }
        .map((i, next) =>
          val (length, strength) = best(next, used + i)
          (length + 1, strength + port + next)
        )
        .maxOption
        .getOrElse((0, 0))
    }
    best(0, BitSet.empty)._2

  def part1(input: String) =
    bestBridge(parse(input))(using Ordering.by[(Int, Int), Int](_._2))

  def part2(input: String) =
    bestBridge(parse(input))
