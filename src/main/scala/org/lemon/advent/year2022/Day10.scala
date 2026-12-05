package org.lemon.advent.year2022

private object Day10:

  case class State(registers: Map[String, Int])

  sealed trait Instruction
  case class Add(register: String, operand: Int) extends Instruction
  case object Noop extends Instruction

  def parse(instruction: String): Instruction = instruction match
    case "noop" => Noop
    case s"add$r $n" => Add(register = r, operand = n.toInt)

  def execute(state: State, instruction: Instruction) = instruction match
    case Add(register, operand) =>
      Seq(state, state.copy(registers = state.registers.updatedWith(register)(_.map(_ + operand))))
    case Noop => Seq(state)

  def signalStrength(state: State, cycle: Int) = cycle * state.registers("x")

  def part1(input: String) =
    input.linesIterator
      .map(parse)
      .foldLeft(Seq.fill(2)(State(Map("x" -> 1))))((state, instruction) => state ++ execute(state.last, instruction))
      .zipWithIndex
      .filter((_, cycle) => cycle % 40 == 20)
      .map(signalStrength.tupled)
      .sum

  def part2(input: String) =
    input.linesIterator
      .map(parse)
      .foldLeft(Seq.fill(1)(State(Map("x" -> 1))))((state, instruction) => state ++ execute(state.last, instruction))
      .zipWithIndex
      .map((state, cycle) =>
        cycle match
          case x if (state.registers("x") - cycle % 40).abs < 2 => "#"
          case _ => "."
      )
      .dropRight(1)
      .grouped(40)
      .map(_.mkString)
      .mkString("\n")
