package org.lemon.advent.year2017

import org.lemon.advent.lib.*

import scala.annotation.tailrec

private object Day05:

  def parse(input: String) = input.linesIterator.map(_.toInt).toSeq

  def run(instructions: Seq[Int], change: Int => Int) =
    val offsets = instructions.toArray

    @tailrec
    def loop(pointer: Int, steps: Int): Int =
      if !offsets.isDefinedAt(pointer) then steps
      else
        val offset = offsets(pointer)
        offsets(pointer) = change(offset)
        loop(pointer + offset, steps + 1)

    loop(0, 0)

  def part1(input: String) =
    run(parse(input), _ + 1)

  def part2(input: String) =
    run(parse(input), offset => if offset >= 3 then offset - 1 else offset + 1)
