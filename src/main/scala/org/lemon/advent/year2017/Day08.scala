package org.lemon.advent.year2017

private object Day08:

  type Registers = Map[String, Int]

  case class Condition(register: String, op: String, value: Int)
  case class Instruction(register: String, amount: Int, condition: Condition)

  def parseCondition(condition: String) = condition match
    case s"$register $op $value" => Condition(register, op, value.toInt)

  def parse(input: String): Seq[Instruction] =
    input.linesIterator.map {
      case s"$register inc $amount if $condition" => Instruction(register, amount.toInt, parseCondition(condition))
      case s"$register dec $amount if $condition" => Instruction(register, -amount.toInt, parseCondition(condition))
    }.toSeq

  def holds(registers: Registers, condition: Condition) =
    val Condition(register, op, value) = condition
    val lhs = registers(register)
    op match
      case ">" => lhs > value
      case "<" => lhs < value
      case ">=" => lhs >= value
      case "<=" => lhs <= value
      case "==" => lhs == value
      case "!=" => lhs != value

  def run(registers: Registers, instruction: Instruction): Registers =
    val Instruction(register, amount, condition) = instruction
    if holds(registers, condition) then registers.updated(register, registers(register) + amount)
    else registers

  def part1(input: String) =
    val registers = Map.empty[String, Int].withDefaultValue(0)
    parse(input).foldLeft(registers)(run).values.max

  def part2(input: String) =
    val registers = Map.empty[String, Int].withDefaultValue(0)
    parse(input).iterator.scanLeft(registers)(run).flatMap(_.values).max
