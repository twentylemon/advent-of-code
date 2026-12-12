package org.lemon.advent.year2026

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*
import org.lemon.advent.lib.graph.*

private object Day12:

  case class Room(recursive: Seq[String], mundane: Seq[String])

  type Costs = Map[(Direction, Direction), Long]

  def parse(input: String) = input.chunks
    .map(_.trim)
    .grouped(3)
    .map { case Seq(s"""Room "$name":""", recursive, mundane) =>
      name.head -> Room(recursive.linesIterator.toIndexedSeq, mundane.linesIterator.toIndexedSeq)
    }
    .toMap

  def door(size: Int, direction: Direction) = direction match
    case Direction.Up => Coord(size / 2, 0)
    case Direction.Down => Coord(size / 2, size - 1)
    case Direction.Left => Coord(0, size / 2)
    case Direction.Right => Coord(size - 1, size / 2)

  def doorCosts[N](adjacency: N => Iterable[(N, Long)], door: Direction => N): Costs =
    (for
      from <- Direction.values
      distances = distanceFrom(adjacency, door(from))
      to <- Direction.values
      if from != to
      distance <- distances.get(door(to))
    yield (from, to) -> distance).toMap

  def mundane(grid: Seq[String]) =
    def adjacency(coord: Coord) =
      coord.adjacent.collect { case next if grid.isDefinedAt(next) && grid(next) == '.' => next -> 1L }
    doorCosts(adjacency, door(grid.size, _))

  def adjacency(costs: Map[Char, Costs], grid: Seq[String])(node: (Coord, Direction)) =
    val (coord, direction) = node
    val through = costs(grid(coord)).collect { case ((`direction`, to), cost) => (coord, to) -> cost }
    val next = coord + direction
    val across = Option.when(grid.isDefinedAt(next))((next, direction.turnAround) -> 1L)
    through ++ across

  def recursive(costs: Map[Char, Costs], grid: Seq[String]) =
    doorCosts(adjacency(costs, grid), direction => (door(grid.size, direction), direction))

  def part1(input: String) =
    val rooms = parse(input)
    val costs = Iterator.iterate(rooms.transform((_, room) => mundane(room.mundane)))(costs =>
      rooms.transform((_, room) => recursive(costs, room.recursive))
    ).nth(8)
    val workshop = rooms('T').recursive
    val area = Area(workshop)
    pathFind(
      adjacency(costs, workshop),
      _ => 0L,
      area.leftCol.map((_, Direction.Left)).toSet,
      area.rightCol.map((_, Direction.Right)).toSet,
    ).get.distance
