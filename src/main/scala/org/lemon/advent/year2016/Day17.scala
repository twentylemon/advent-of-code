package org.lemon.advent.year2016

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*
import org.lemon.advent.lib.graph.*

import scala.annotation.tailrec
import scala.collection.immutable.Queue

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
      heuristic = _._1.manhattan(end).toInt,
      start = (Coord.origin, List.empty[Direction]),
      ends = _._1 == end,
    ).map(p => pathToString(p.at._2)).get

  def part2(input: String) =
    val end = Coord(3, 3)
    @tailrec
    def loop(queue: Queue[(Coord, List[Direction])], longest: Int): Int = queue.dequeueOption match
      case None => longest
      case Some(((coord, path), rest)) if coord == end => loop(rest, longest max path.length)
      case Some((state, rest)) => loop(rest.enqueueAll(adjacency(input)(state)), longest)
    loop(Queue((Coord.origin, List.empty[Direction])), 0)
