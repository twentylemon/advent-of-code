package org.lemon.advent.year2026

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

private object Day09:
  import Direction.*

  def parse = Coord.gridToMap

  val traces = Map(
    '|' -> Set(Up, Down),
    '-' -> Set(Left, Right),
    'F' -> Set(Down, Right),
    '7' -> Set(Down, Left),
    'L' -> Set(Up, Right),
    'J' -> Set(Up, Left),
  )

  def connecting(dir: Direction) = traces.keySet.filter(traces(_).contains(dir))

  def candidates(grid: Map[Coord, Char], coord: Coord) =
    Direction.values.foldLeft(traces.keySet)((options, dir) =>
      grid.get(coord + dir) match
        case Some('.') => options
        case Some(neighbour) if traces.get(neighbour).exists(_.contains(dir.turnAround)) => options & connecting(dir)
        case _ => options -- connecting(dir)
    )

  def deduce(grid: Map[Coord, Char]) =
    grid.transform((coord, c) =>
      if c != '.' then c
      else
        val options = candidates(grid, coord)
        if options.size == 1 then options.head else c
    )

  def part1(input: String) =
    val costs = Map('|' -> 2, '-' -> 3, 'F' -> 5, '7' -> 7, 'L' -> 11, 'J' -> 13)
    val (board, _) = Iterator.iterate(parse(input))(deduce).sliding2.find(_ == _).get
    board.toSeq
      .flatMap((coord, c) => costs.get(c).map(_ * (1L + coord.y + 1000L * coord.x)))
      .sum

  def part2(input: String) =
    0
