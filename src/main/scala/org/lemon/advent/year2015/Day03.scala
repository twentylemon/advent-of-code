package org.lemon.advent.year2015

import org.lemon.advent.lib.geometry.*

private object Day03:

  def parse(input: String) = input.map(Direction(_))

  def part1(input: String) =
    val steps = parse(input)
    steps.scanLeft(Coord.origin)(_ + _).distinct.size

  def part2(input: String) =
    val steps = parse(input)
    val santa = steps.zipWithIndex.collect { case (step, i) if i % 2 == 0 => step }
    val robosanta = steps.zipWithIndex.collect { case (step, i) if i % 2 == 1 => step }
    (santa.scanLeft(Coord.origin)(_ + _) ++ robosanta.scanLeft(Coord.origin)(_ + _)).distinct.size
