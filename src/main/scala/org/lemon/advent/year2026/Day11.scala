package org.lemon.advent.year2026

import org.lemon.advent.lib.*

private object Day11:

  enum Condition:
    case Greater(y: Long)
    case Lesser(y: Long)
    case Always

    def apply(acc: Long) = this match
      case Greater(y) => acc > y
      case Lesser(y) => acc < y
      case Always => true

  enum Instruction:
    case Add(x: Long, condition: Condition)
    case Subtract(x: Long, condition: Condition)

  import Condition.*
  import Instruction.*

  def parseCondition(condition: String) = condition match
    case s"acc < $y" => Lesser(y.toLong)
    case s"acc > $y" => Greater(y.toLong)

  def parse(input: String) = input.linesIterator.map {
    case s"acc = acc + $x if $condition" => Add(x.toLong, parseCondition(condition))
    case s"acc = $x - acc if $condition" => Subtract(x.toLong, parseCondition(condition))
    case s"acc = acc + $x" => Add(x.toLong, Always)
    case s"acc = $x - acc" => Subtract(x.toLong, Always)
  }.toSeq

  def run(acc: Long, instruction: Instruction) = instruction match
    case Add(x, condition) if condition(acc) => acc + x
    case Subtract(x, condition) if condition(acc) => x - acc
    case _ => acc

  def part1(input: String) =
    parse(input).foldLeft(2026L)(run)

  def unrun(range: Interval[Long], instruction: Instruction) =
    val (condition, before) = instruction match
      case Add(x, condition) => (condition, range.shift(-x))
      case Subtract(x, condition) => (condition, Interval(x - range.end, x - range.start))
    val (runs, skips) = condition match
      case Greater(y) => (Interval(y + 1, Long.MaxValue), Interval(Long.MinValue, y))
      case Lesser(y) => (Interval(Long.MinValue, y - 1), Interval(y, Long.MaxValue))
      case Always => (Interval(Long.MinValue, Long.MaxValue), Interval.empty[Long])
    Seq(before & runs, range & skips)

  def part2(input: String) =
    parse(input)
      .foldRight(Diet(2026L))((instruction, diet) => Diet(diet.toIntervals.flatMap(unrun(_, instruction))))
      .size
