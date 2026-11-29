package org.lemon.advent.year2017

import org.lemon.advent.lib.*

import scala.annotation.tailrec

private object Day05:

  def parse(input: String) = input.linesIterator.map(_.toInt).toIndexedSeq

  @tailrec
  def run(instructions: Seq[Int], change: Int => Int, pointer: Int = 0, steps: Int = 0): Int =
    if !instructions.isDefinedAt(pointer) then steps
    else
      val offset = instructions(pointer)
      run(instructions.updated(pointer, change(offset)), change, pointer + offset, steps + 1)

  def part1(input: String) =
    run(parse(input), _ + 1)

  def part2(input: String) =
    run(parse(input), offset => if offset >= 3 then offset - 1 else offset + 1)
