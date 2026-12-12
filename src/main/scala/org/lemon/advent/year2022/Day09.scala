package org.lemon.advent.year2022

import org.lemon.advent.lib.geometry.*

private object Day09:

  def drag(head: Coord, tail: Coord): Coord =
    if head.chessboard(tail) > 1 then
      val diff = head - tail
      tail + (diff.x.sign, diff.y.sign)
    else tail

  def trackTail(input: String, numberOfKnots: Int) = input.linesIterator
    .flatMap { case s"$dir $n" => Iterator.fill(n.toInt)(Direction(dir)) }
    .scanLeft(Seq.fill(numberOfKnots)(Coord.origin))((rope, dir) => rope.tail.scanLeft(rope.head.move(dir))(drag))
    .map(_.last)
    .toSet

  def part1(input: String) = trackTail(input, 2).size

  def part2(input: String) = trackTail(input, 10).size
