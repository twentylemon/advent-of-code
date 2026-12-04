package org.lemon.advent.year2026

import org.lemon.advent.lib.*

private object Day04:

  def instructionCount(barcode: String) =
    val colours = barcode.filter(_ != '?').distinct
    if colours.isEmpty then 1
    else
      (colours.length to barcode.length).find(k =>
        (0 until k)
          .foldLeft(Seq(""))((prefixes, i) =>
            val options = if barcode(i) == '?' then colours else barcode(i).toString
            prefixes.flatMap(prefix => options.map(prefix + _))
          )
          .exists(instructions => barcode.indices.forall(j => barcode(j) == '?' || barcode(j) == instructions(j % k)))
      ).get

  def part1(input: String) =
    input.linesIterator.map(instructionCount).sum

  def part2(input: String) =
    instructionCount(input.linesIterator.mkString)
