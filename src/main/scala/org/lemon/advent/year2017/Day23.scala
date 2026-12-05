package org.lemon.advent.year2017

import scala.annotation.tailrec

private object Day23:

  case class State(
      instructions: Seq[Instruction],
      registers: Map[String, Long],
      pointer: Int = 0,
      executed: Map[Class[? <: Instruction], Int] = Map.empty.withDefaultValue(0),
  ):
    def valueOf(x: String) = x.toLongOption.getOrElse(registers(x))
    def step(r: String)(value: Long) = copy(registers = registers.updated(r, value), pointer = pointer + 1)

  enum Instruction:
    case Set(x: String, y: String)
    case Sub(x: String, y: String)
    case Mul(x: String, y: String)
    case Jnz(x: String, offset: String)

    def apply(state: State): State = this match
      case Set(x, y) => state.step(x)(state.valueOf(y))
      case Sub(x, y) => state.step(x)(state.valueOf(x) - state.valueOf(y))
      case Mul(x, y) => state.step(x)(state.valueOf(x) * state.valueOf(y))
      case Jnz(x, offset) if state.valueOf(x) != 0 => state.copy(pointer = state.pointer + state.valueOf(offset).toInt)
      case _ => state.copy(pointer = state.pointer + 1)

  import Instruction.*

  def parse(input: String) = input.linesIterator.map {
    case s"set $x $y" => Set(x, y)
    case s"sub $x $y" => Sub(x, y)
    case s"mul $x $y" => Mul(x, y)
    case s"jnz $x $offset" => Jnz(x, offset)
  }.toIndexedSeq

  def run(state: State) =
    state.instructions.lift(state.pointer).map { instruction =>
      val next = instruction(state)
      next.copy(executed = next.executed.updated(instruction.getClass, next.executed(instruction.getClass) + 1))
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
    runUntilTerminated(start(parse(input), 0)).executed(classOf[Mul])

  def part2(input: String) =
    val instructions = parse(input)
    val settled = Iterator.iterate(start(instructions, 1))(run(_).get)
      .find(_.registers.contains("f"))
      .get
    val step = instructions.collect { case Sub("b", y) => -y.toLong }.last
    (settled.registers("b") to settled.registers("c") by step).count(b => !BigInt(b).isProbablePrime(20))
