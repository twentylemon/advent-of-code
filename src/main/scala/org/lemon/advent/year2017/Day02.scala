package org.lemon.advent.year2017

import org.lemon.advent.lib.*

private object Day02:

  def parse(input: String) = input.linesIterator.map(_.wsv.map(_.toInt)).toSeq

  def part1(input: String) =
    parse(input).map(row => row.max - row.min).sum

  def part2(input: String) =
    parse(input)
      .flatMap(_.pairs.collect {
        case (a, b) if a % b == 0 => a / b
        case (a, b) if b % a == 0 => b / a
      })
      .sum
