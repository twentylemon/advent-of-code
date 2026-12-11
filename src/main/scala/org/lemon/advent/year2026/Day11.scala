package org.lemon.advent.year2026

import org.lemon.advent.lib.*

private object Day11:

  enum Instruction:
    case Add(x: Long, condition: Long => Boolean)
    case Subtract(x: Long, condition: Long => Boolean)

  import Instruction.*

  def parseCondition(condition: String): Long => Boolean = condition match
    case s"acc < $y" => _ < y.toLong
    case s"acc > $y" => _ > y.toLong

  def parse(input: String) = input.linesIterator.map {
    case s"acc = acc + $x if $condition" => Add(x.toLong, parseCondition(condition))
    case s"acc = $x - acc if $condition" => Subtract(x.toLong, parseCondition(condition))
    case s"acc = acc + $x" => Add(x.toLong, _ => true)
    case s"acc = $x - acc" => Subtract(x.toLong, _ => true)
  }.toSeq

  def run(acc: Long, instruction: Instruction) = instruction match
    case Add(x, condition) if condition(acc) => acc + x
    case Subtract(x, condition) if condition(acc) => x - acc
    case _ => acc

  def part1(input: String) =
    parse(input).foldLeft(2026L)(run)

  def unrun(instruction: Instruction)(acc: Long) =
    val (before, condition) = instruction match
      case Add(x, condition) => (acc - x, condition)
      case Subtract(x, condition) => (x - acc, condition)
    Set(before).filter(condition) ++ Set(acc).filterNot(condition)

  def part2(input: String) =
    parse(input).foldRight(Set(2026L))((instruction, accs) => accs.flatMap(unrun(instruction))).size
