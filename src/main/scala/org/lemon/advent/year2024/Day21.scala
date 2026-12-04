package org.lemon.advent.year2024

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*
import org.lemon.advent.lib.graph.*

private object Day21:

  val directional = IndexedSeq(
    " ^A".toSeq,
    "<v>".toSeq,
  )
  val directionalMap = asMap(directional)
  val keypad = IndexedSeq(
    "789".toSeq,
    "456".toSeq,
    "123".toSeq,
    " 0A".toSeq,
  )
  val keypadMap = asMap(keypad)

  def asMap(buttons: Seq[Seq[Char]]): Map[Char, Coord] =
    Area(buttons).filter(buttons(_) != ' ').map(coord => buttons(coord) -> coord).toMap

  def pathsBetween(buttons: Seq[Seq[Char]])(start: Char, end: Char) =
    def adjacency(coord: Coord): Seq[Coord] = coord.adjacent.filter(buttons.isDefinedAt).filter(buttons(_) != ' ')
    val map = asMap(buttons)
    allShortestPaths(adjacency, map(start), map(end))
      .map(path => path.path.map(buttons(_)).mkString)

  def asNested(map: Map[Char, Coord])(path: String) =
    'A' +: path.sliding2.map((from, to) =>
      map(from).directionTo(map(to)) match
        case Some(Direction.Up) => '^'
        case Some(Direction.Down) => 'v'
        case Some(Direction.Left) => '<'
        case Some(Direction.Right) => '>'
        case _ => throw AssertionError(s"no direction from $from to $to")
    ).mkString :+ 'A'

  def pathLength(totalBots: Int): String => Long =
    val paths = memoize((board: Seq[Seq[Char]], from: Char, to: Char) => pathsBetween(board)(from, to))
    lazy val length: (Char, Char, Int) => Long = memoize {
      case (from, to, 0) => paths(directional, from, to).map(_.size).min
      case (from, to, depth) =>
        val (board, map) = if depth == totalBots then (keypad, keypadMap) else (directional, directionalMap)
        paths(board, from, to)
          .map(asNested(map))
          .map(nested =>
            nested.sliding2
              .map((start, end) => length(start, end, depth - 1))
              .sum
          )
          .min
    }
    code => ('A' +: code).sliding2.map((start, end) => length(start, end, totalBots)).sum

  def complexity(code: String, distance: Long) = code.filter(_.isDigit).toInt * distance

  def part1(input: String) =
    val length = pathLength(2)
    input.linesIterator
      .map(code => complexity(code, length(code)))
      .sum

  def part2(input: String) =
    val length = pathLength(25)
    input.linesIterator
      .map(code => complexity(code, length(code)))
      .sum
