package org.lemon.advent.year2017

import org.lemon.advent.lib.*

private object Day01:

  def parse(input: String) =
    input.trim.map(_.asDigit)

  def part1(input: String) =
    val digits = parse(input)
    (digits :+ digits.head).sliding2.filter(_ == _).map((digit, _) => digit).sum

  def part2(input: String) =
    val digits = parse(input)
    val indices = digits.indices.toInterval
    digits.zipWithIndex
      .filter((digit, i) => digit == digits(indices.wrap(i + digits.size / 2)))
      .map((digit, _) => digit)
      .sum
