package org.lemon.advent.year2022

import org.lemon.advent.lib.*

private object Day20:

  def mix(seq: Seq[Long], times: Int = 1): Seq[Long] =
    val order = Iterator.fill(times)(seq.indices).flatten.foldLeft(seq.indices.toVector)((order, i) =>
      val mixIndex = order.indexOf(i)
      val removed = order.patch(mixIndex, Nil, 1)
      val posMod = (mixIndex + seq(i)) +% removed.size.toLong
      removed.patch(if posMod == 0 then removed.size else posMod.toInt, Seq(i), 0)
    )
    order.map(seq)

  def part1(input: String) =
    val m = mix(input.linesIterator.map(_.toLong).toIndexedSeq)
    val i = m.indexOf(0L)
    m((i + 1000) % m.size) + m((i + 2000) % m.size) + m((i + 3000) % m.size)

  def part2(input: String) =
    val m = mix(input.linesIterator.map(_.toLong).map(811589153L * _).toIndexedSeq, 10)
    val i = m.indexOf(0L)
    m((i + 1000) % m.size) + m((i + 2000) % m.size) + m((i + 3000) % m.size)
