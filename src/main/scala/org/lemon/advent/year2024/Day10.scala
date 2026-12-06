package org.lemon.advent.year2024

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*
import org.lemon.advent.lib.graph.*

private object Day10:

  def parse = Coord.gridToMap

  def part1(input: String) =
    val grid = parse(input)
    val adjacency = grid.map((c, h) => c -> c.adjacent.filter(grid.contains).filter(grid(_) == h + 1))
    grid
      .keysOf('0')
      .iterator
      .map(c => fill(adjacency, c).count(grid(_) == '9'))
      .sum

  def part2(input: String) =
    val grid = parse(input)
    val adjacency = grid.map((c, h) => c -> c.adjacent.filter(grid.contains).filter(grid(_) == h + 1))
    val ends = grid.keysOf('9')
    grid
      .keysOf('0')
      .iterator
      .map(countPaths(adjacency, _, ends))
      .sum
