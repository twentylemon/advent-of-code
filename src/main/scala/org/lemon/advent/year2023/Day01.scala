package org.lemon.advent.year2023

private object Day01:

  def part1(input: String) =
    input.linesIterator.map(_.filter(_.isDigit)).map(n => s"${n.head}${n.last}").map(_.toInt).sum

  val nums = Map(
    "one" -> 1,
    "two" -> 2,
    "three" -> 3,
    "four" -> 4,
    "five" -> 5,
    "six" -> 6,
    "seven" -> 7,
    "eight" -> 8,
    "nine" -> 9,
  ) ++ (1 to 9).map(x => x.toString -> x)

  def find(line: String): (Int, Int) =
    val present = nums.filter((k, _) => line.contains(k))
    (present.minBy((k, _) => line.indexOf(k))._2, present.maxBy((k, _) => line.lastIndexOf(k))._2)

  def part2(input: String) =
    input.linesIterator
      .map(find)
      .map((x, y) => 10 * x + y)
      .sum
