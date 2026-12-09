package org.lemon.advent.year2026

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*
import org.lemon.advent.lib.graph.*

private object Day09:
  import Direction.*

  val traces = Map(
    '|' -> Seq(Up, Down),
    '-' -> Seq(Left, Right),
    'F' -> Seq(Down, Right),
    '7' -> Seq(Down, Left),
    'L' -> Seq(Up, Right),
    'J' -> Seq(Up, Left),
  )

  def parse = Coord.gridToMap

  def connecting(dir: Direction) = traces.keySet.filter(traces(_).contains(dir))

  def connectsBack(board: Map[Coord, Char], coord: Coord, dir: Direction) =
    board.get(coord + dir).flatMap(traces.get).exists(_.contains(dir.turnAround))

  def candidates(board: Map[Coord, Char], coord: Coord) =
    Direction.values.foldLeft(traces.keySet)((options, dir) =>
      board.get(coord + dir) match
        case Some('.') => options
        case _ if connectsBack(board, coord, dir) => options & connecting(dir)
        case _ => options -- connecting(dir)
    )

  def deduce(grid: Map[Coord, Char]) =
    grid.keysOf('.').foldLeft(grid)((board, coord) =>
      val options = candidates(board, coord)
      if options.size == 1 then board.updated(coord, options.head) else board
    )

  def printTime(board: Map[Coord, Char]) =
    val costs = Map('|' -> 2, '-' -> 3, 'F' -> 5, '7' -> 7, 'L' -> 11, 'J' -> 13)
    board.toSeq
      .flatMap((coord, c) => costs.get(c).map(_ * (1L + coord.y + 1000L * coord.x)))
      .sum

  def part1(input: String) =
    val (board, _) = Iterator.iterate(parse(input))(deduce).sliding2.find(_ == _).get
    printTime(board)

  def connect(board: Map[Coord, Char], circuits: DisjointSet[Coord], coord: Coord) =
    traces.getOrElse(board(coord), Seq.empty)
      .filter(connectsBack(board, coord, _))
      .foldLeft(circuits)((circuits, dir) => circuits.union(coord, coord + dir))

  def place(board: Map[Coord, Char], circuits: DisjointSet[Coord], coord: Coord, trace: Char) =
    val placed = board.updated(coord, trace)
    (placed, connect(placed, circuits, coord))

  def openCandidates(board: Map[Coord, Char], circuits: DisjointSet[Coord], coord: Coord) =
    candidates(board, coord).filterNot(trace =>
      val Seq(a, b) = traces(trace).map(coord + _)
      circuits.connected(a, b) && board.values.count(_ == '.') > 1
    )

  def loopCandidates(board: Map[Coord, Char], circuits: DisjointSet[Coord], coord: Coord) =
    openCandidates(board, circuits, coord).filterNot(trace =>
      val (placed, joined) = place(board, circuits, coord, trace)
      coord.adjacent.exists(next => placed.get(next).contains('.') && openCandidates(placed, joined, next).isEmpty)
    )

  def repair(grid: Map[Coord, Char], circuits: DisjointSet[Coord]) =
    grid.keysOf('.').foldLeft((grid, circuits)) { case ((board, circuits), coord) =>
      val options = loopCandidates(board, circuits, coord)
      if options.size == 1 then place(board, circuits, coord, options.head) else (board, circuits)
    }

  def part2(input: String) =
    val (grid, _) = Iterator.iterate(parse(input))(deduce).sliding2.find(_ == _).get
    val circuits = grid.keys.foldLeft(DisjointSet.empty[Coord])(connect(grid, _, _))
    val ((board, _), _) = Iterator.iterate((grid, circuits))(repair).sliding2.find(_ == _).get
    printTime(board)
