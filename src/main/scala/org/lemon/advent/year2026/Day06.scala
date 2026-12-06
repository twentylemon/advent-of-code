package org.lemon.advent.year2026

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

private object Day06:

  def parse(input: String) = input.linesIterator
    .flatMap { case s"$light-$links" =>
      links.csv.map(_.toInt).flatMap(link => Seq((light.toInt, link), (link, light.toInt)))
    }
    .toSet
    .groupMap(_._1)(_._2)

  def untangle(wires: Map[Int, Set[Int]]) =
    val size = math.sqrt(wires.size).toInt
    val corner = wires.keys.find(wires(_).size == 2).get
    def edge(first: Int) =
      Iterator.iterate((corner, first))((prev, light) =>
        (light, wires(light).find(next => next != prev && wires(next).size < 4).get)
      )
        .map(_._1)
        .take(size)
    val row = edge(wires(corner).head).zipWithIndex.map((light, x) => Coord(x, 0) -> light)
    val col = edge(wires(corner).last).zipWithIndex.map((light, y) => Coord(0, y) -> light)
    Area(size, size).dropLeft(1).dropTop(1)
      .foldLeft((row ++ col).toMap)((grid, at) =>
        grid + (at -> (wires(grid(at.left)) & wires(grid(at.up)) - grid(at.left.up)).head)
      )

  def part1(input: String) =
    val grid = untangle(parse(input))
    val middle = math.sqrt(grid.size).toInt / 2
    grid(Coord(middle, middle))

  def part2(input: String, example: Boolean = false) =
    val wires = parse(input)
    val (anchors, target) =
      if example then (Map(1 -> Coord(11, 20), 2 -> Coord(10, 22), 3 -> Coord(12, 20)), 7)
      else (Map(1 -> Coord(47, 30), 2 -> Coord(29, 59), 3 -> Coord(56, 35)), 2026)
    val grid = untangle(wires).map(_.swap)
    val step = anchors(1).manhattan(anchors(2)) / grid(1).manhattan(grid(2))
    Seq[Coord => Coord](identity, _.flip)
      .flatMap(f => Iterator.iterate(f)(_.andThen(_.rotateRight)).take(4))
      .map(orientation => (light: Int) => anchors(1) + orientation(grid(light) - grid(1)) * step)
      .find(place => anchors.forall((light, at) => place(light) == at))
      .map(place => place(target))
      .map(at => s"${at.x},${at.y}")
      .get
