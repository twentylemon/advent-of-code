package org.lemon.advent.year2017

import org.lemon.advent.lib.*

private object Day15:

  def parse(input: String) = input.linesIterator.toSeq match
    case Seq(s"Generator A starts with $a", s"Generator B starts with $b") => (a.toLong, b.toLong)

  def generator(seed: Long, factor: Long): Iterator[Long] =
    Iterator.iterate(seed)(_ * factor % Int.MaxValue).drop(1)

  def part1(input: String) =
    val (seedA, seedB) = parse(input)
    generator(seedA, factor = 16807)
      .zip(generator(seedB, factor = 48271))
      .take(40_000_000)
      .count((a, b) => (a & 0xffff) == (b & 0xffff))

  def part2(input: String) =
    val (seedA, seedB) = parse(input)
    generator(seedA, factor = 16807).filter(_ % 4 == 0)
      .zip(generator(seedB, factor = 48271).filter(_ % 8 == 0))
      .take(5_000_000)
      .count((a, b) => (a & 0xffff) == (b & 0xffff))
