package org.lemon.advent.year2017

import org.lemon.advent.lib.*

private object Day13:

  case class Scanner(depth: Int, length: Int):
    val cycle = (0 until length) ++ (length - 2 until 0 by -1)
    def catches(delay: Int): Boolean = cycle((depth + delay) % cycle.size) == 0

  def parse(input: String) = input.linesIterator.map {
    case s"$depth: $length" => Scanner(depth.toInt, length.toInt)
  }.toSeq

  def part1(input: String) =
    parse(input)
      .filter(_.catches(delay = 0))
      .map(scanner => scanner.depth * scanner.length)
      .sum

  def part2(input: String) =
    val scanners = parse(input).sortBy(_.cycle.size)
    val (safe, _) = scanners.foldLeft((Seq(0), 1)) { case ((safe, modulus), scanner) =>
      val nextModulus = modulus.lcm(scanner.cycle.size)
      val delays = safe.flatMap(_ until nextModulus by modulus)
      (delays.filterNot(scanner.catches), nextModulus)
    }
    safe.min
