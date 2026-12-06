package org.lemon.advent.year2016

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*
import org.lemon.advent.lib.graph.*

import scala.collection.mutable

private object Day17:

  def pathToString(path: Seq[Direction]) = path.map {
    case Direction.Up => 'U'
    case Direction.Down => 'D'
    case Direction.Left => 'L'
    case Direction.Right => 'R'
  }.mkString.reverse

  def adjacency(passcode: String)(node: (Coord, List[Direction])) =
    val (coord, path) = node
    val hash = (passcode + pathToString(path)).md5
    List(
      (Direction.Up, (hash(0) >> 4) & 0x0f),
      (Direction.Down, hash(0) & 0x0f),
      (Direction.Left, (hash(1) >> 4) & 0x0f),
      (Direction.Right, hash(1) & 0x0f)
    ).collect {
      case (dir, ch) if ch >= 0x0b && ch <= 0x0f && Area(4, 4).contains(coord + dir) => (coord + dir) -> (dir :: path)
    }

  def part1(input: String) =
    val end = Coord(3, 3)
    pathFind(
      adjacency = adjacency(input),
      heuristic = _._1.manhattan(end),
      start = (Coord.origin, List.empty[Direction]),
      ends = _._1 == end,
    ).map(p => pathToString(p.at._2)).get

  def part2(input: String) =
    val paths = mutable.Set.empty[Int]
    val queue = mutable.Queue((Coord.origin, List.empty[Direction]))
    val end = Coord(3, 3)

    while queue.nonEmpty do
      val state @ (coord, path) = queue.dequeue()
      if coord == end then paths += path.length
      else queue ++= adjacency(input)(state)

    paths.max
