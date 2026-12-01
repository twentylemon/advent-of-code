package org.lemon.advent.year2017

import org.lemon.advent.lib.*
import org.lemon.advent.lib.graph.*

private object Day12:

  def parse(input: String) = input.linesIterator.map {
    case s"$id <-> $others" => id.toInt -> others.csv.map(_.toInt)
  }.toMap

  def groups(pipes: Map[Int, Seq[Int]]): DisjointSet[Int] =
    val programs = DisjointSet(pipes.keys)
    pipes.foldLeft(programs) { case (groups, (id, others)) => others.foldLeft(groups)(_.union(id, _)) }

  def part1(input: String) =
    groups(parse(input)).components.find(_.contains(0)).get.size

  def part2(input: String) =
    groups(parse(input)).components.size
