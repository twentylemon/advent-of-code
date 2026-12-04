package org.lemon.advent.year2017

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

private object Day22:

  enum State:
    case Clean, Weakened, Infected, Flagged
    def next = State.fromOrdinal((ordinal + 1) % State.values.size)
  import State.*

  def parse = Coord.gridToMap

  def burst(infected: Set[Coord], virus: (Coord, Direction)) =
    val (pos, dir) = virus
    val facing = if infected(pos) then dir.turnRight else dir.turnLeft
    (if infected(pos) then infected - pos else infected + pos, (pos + facing, facing))

  def part1(input: String) =
    val grid = parse(input)
    val area = Area(grid)
    val infected = grid.keySet.filter(grid(_) == '#')
    Iterator.iterate((infected, (Coord(area.width / 2, area.height / 2), Direction.Up)))(burst.tupled)
      .take(10_000 + 1)
      .sliding2
      .count { case ((before, _), (after, _)) => after.size > before.size }

  def evolvedBurst(nodes: Seq[Seq[State]], virus: (Coord, Direction)) =
    val (pos, dir) = virus
    val node = nodes(pos)
    val facing = node match
      case Clean => dir.turnLeft
      case Weakened => dir
      case Infected => dir.turnRight
      case Flagged => dir.turnAround
    (nodes.updated(pos, node.next), (pos + facing, facing))

  def part2(input: String) =
    val grid = parse(input)
    val area = Area(grid)
    val size = 1001
    val offset = Coord(size / 2, size / 2) - Coord(area.width / 2, area.height / 2)
    val nodes =
      Vector.tabulate(size, size)((y, x) => if grid.get(Coord(x, y) - offset).contains('#') then Infected else Clean)
    Iterator.iterate((nodes, (Coord(size / 2, size / 2), Direction.Up)))(evolvedBurst.tupled)
      .take(10_000_000)
      .count { case (nodes, (pos, _)) => nodes(pos) == Weakened }
