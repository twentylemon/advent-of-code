package org.lemon.advent.year2017

import org.lemon.advent.lib.*

private object Day10:

  def part1(input: String, size: Int = 256) =
    val lengths = input.csv.map(_.toInt)
    knot(lengths, size, rounds = 1).take(2).product

  def part2(input: String) =
    knotHash(input).toString(16).padLeft(32, '0')
