package org.lemon.advent.year2026

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*
import org.lemon.advent.lib.graph.*

private object Day10:

  def parse(input: String) = input.chunks.map(Coord.gridToMap)

  def adjacency(grid: Map[Coord, Char])(coord: Coord) =
    coord.adjacent.filter(grid.getOrElse(_, '#') != '#')

  def instructions(grid: Map[Coord, Char]) =
    val shelters = grid.keysOf('S')
    grid.keysOf('@').toSeq
      .map(robot => distanceFrom(adjacency(grid), robot).view.filterKeys(shelters).values.min)
      .sum

  def part1(input: String) =
    parse(input).map(instructions).map(_.toLong).product

  def broadcast(grid: Map[Coord, Char]) =
    val fromShelters = grid.keysOf('S').toSeq.map(distanceFrom(adjacency(grid), _))
    val robots = grid.keysOf('@').toSeq
    val toHome = robots.map(robot => fromShelters.filter(_.contains(robot)).minBy(_(robot)))

    def move(robot: Coord, direction: Direction) =
      if grid.getOrElse(robot + direction, '#') == '#' then robot else robot + direction

    pathFind(
      (robots: Seq[Coord]) => Direction.values.iterator.map(d => robots.map(move(_, d))),
      robots => robots.zip(toHome).map((robot, distances) => distances(robot)).max,
      robots,
      robots => robots.forall(grid(_) == 'S'),
    ).get.distance

  def part2(input: String) =
    parse(input).map(broadcast).map(_.toLong).product
