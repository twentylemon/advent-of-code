package org.lemon.advent.year2017

import scala.annotation.tailrec

private object Day23:

  sealed trait Instruction
  case class Set(x: String, y: String) extends Instruction
  case class Sub(x: String, y: String) extends Instruction
  case class Mul(x: String, y: String) extends Instruction
  case class Jnz(x: String, offset: String) extends Instruction

  case class State(
      instructions: Seq[Instruction],
      registers: Map[String, Long],
      pointer: Int = 0,
      executed: Map[Int, Int] = Map.empty.withDefaultValue(0),
  )

  def parse(input: String) = input.linesIterator.map {
    case s"set $x $y" => Set(x, y)
    case s"sub $x $y" => Sub(x, y)
    case s"mul $x $y" => Mul(x, y)
    case s"jnz $x $offset" => Jnz(x, offset)
  }.toIndexedSeq

  def run(state: State) =
    def valueOf(x: String) = x.toLongOption.getOrElse(state.registers(x))
    def step(r: String)(value: Long) =
      state.copy(registers = state.registers.updated(r, value), pointer = state.pointer + 1)

    state.instructions.lift(state.pointer).map { instruction =>
      val next = instruction match
        case Set(x, y) => step(x)(valueOf(y))
        case Sub(x, y) => step(x)(valueOf(x) - valueOf(y))
        case Mul(x, y) => step(x)(valueOf(x) * valueOf(y))
        case Jnz(x, offset) if valueOf(x) != 0 => state.copy(pointer = state.pointer + valueOf(offset).toInt)
        case _ => state.copy(pointer = state.pointer + 1)
      next.copy(executed = next.executed.updated(state.pointer, next.executed(state.pointer) + 1))
    }

  def runUntilTerminated(state: State) =
    @tailrec
    def loop(state: State): State = run(state) match
      case Some(next) => loop(next)
      case None => state
    loop(state)

  def start(instructions: Seq[Instruction], a: Long) =
    State(instructions, Map("a" -> a).withDefaultValue(0L))

  def part1(input: String) =
    val end = runUntilTerminated(start(parse(input), 0))
    end.instructions.zipWithIndex.collect { case (_: Mul, i) => end.executed(i) }.sum

  def part2(input: String) =
    val instructions = parse(input)
    val settled = Iterator.iterate(start(instructions, 1))(run(_).get)
      .find(_.registers.contains("f"))
      .get
    val step = instructions.collect { case Sub("b", y) => -y.toLong }.last
    (settled.registers("b") to settled.registers("c") by step).count(b => !BigInt(b).isProbablePrime(20))
