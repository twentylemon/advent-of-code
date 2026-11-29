package org.lemon.advent.year2017

import org.lemon.advent.lib.*

private object Day04:

  def parse(input: String) = input.linesIterator.map(_.wsv).toSeq

  def part1(input: String) =
    parse(input).count(words => words.distinct.size == words.size)

  def part2(input: String) =
    parse(input).map(_.map(_.frequencies)).count(words => words.distinct.size == words.size)
