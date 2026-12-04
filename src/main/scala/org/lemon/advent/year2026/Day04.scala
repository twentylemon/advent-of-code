package org.lemon.advent.year2026

private object Day04:

  def isOneColour(barcode: String, start: Int, step: Int) =
    (start until barcode.length by step).map(barcode).filter(_ != '?').distinct.size <= 1

  def instructionCount(barcode: String) =
    (1 to barcode.length).find(k =>
      (0 until k).forall(isOneColour(barcode, _, k))
    ).get

  def part1(input: String) =
    input.linesIterator.map(instructionCount).sum

  def part2(input: String) =
    instructionCount(input.linesIterator.mkString)
