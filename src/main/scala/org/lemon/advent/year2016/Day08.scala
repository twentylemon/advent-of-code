package org.lemon.advent.year2016

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

private object Day08:

  enum Instruction:
    case Rect(width: Int, height: Int)
    case RotateRow(row: Int, shift: Int)
    case RotateCol(col: Int, shift: Int)

    def apply(lit: Set[Coord], area: Area): Set[Coord] = this match
      case Rect(width, height) => lit ++ Area(width, height)
      case RotateRow(row, shift) => lit.map(c => if c.row == row then area.wrap(c.shiftRight(shift)) else c)
      case RotateCol(col, shift) => lit.map(c => if c.col == col then area.wrap(c.shiftDown(shift)) else c)

  import Instruction.*

  def parse(input: String) = input.linesIterator.map {
    case s"rect ${a}x$b" => Rect(a.toInt, b.toInt)
    case s"rotate row y=$y by $s" => RotateRow(y.toInt, s.toInt)
    case s"rotate column x=$x by $s" => RotateCol(x.toInt, s.toInt)
  }.toSeq

  def run(input: String, area: Area) =
    parse(input).foldLeft(Set.empty[Coord])((state, instr) => instr(state, area))

  def part1(input: String, width: Int = 50, height: Int = 6) =
    run(input, Area(width, height)).size

  def part2(input: String) =
    val area = Area(50, 6)
    val state = run(input, area)
    area.show(c => if state(c) then '#' else ' ')
