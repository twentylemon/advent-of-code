package org.lemon.advent.year2017

import org.lemon.advent.lib.*

private object Day08:

  type Registers = Map[String, Int]

  case class Instruction(register: String, amount: Int, condition: Registers => Boolean)

  def parseCondition(condition: String): Registers => Boolean =
    condition match
      case s"$register > $value" => _(register) > value.toInt
      case s"$register < $value" => _(register) < value.toInt
      case s"$register >= $value" => _(register) >= value.toInt
      case s"$register <= $value" => _(register) <= value.toInt
      case s"$register == $value" => _(register) == value.toInt
      case s"$register != $value" => _(register) != value.toInt

  def parse(input: String): Seq[Instruction] =
    input.linesIterator.map {
      case s"$register inc $amount if $condition" => Instruction(register, amount.toInt, parseCondition(condition))
      case s"$register dec $amount if $condition" => Instruction(register, -amount.toInt, parseCondition(condition))
    }.toSeq

  def run(registers: Registers, instruction: Instruction): Registers =
    val Instruction(register, amount, condition) = instruction
    if condition(registers) then registers.updated(register, registers(register) + amount)
    else registers

  def part1(input: String) =
    val registers = Map.empty[String, Int].withDefaultValue(0)
    parse(input).foldLeft(registers)(run).values.max

  def part2(input: String) =
    val registers = Map.empty[String, Int].withDefaultValue(0)
    parse(input).iterator.scanLeft(registers)(run).flatMap(_.values).max
