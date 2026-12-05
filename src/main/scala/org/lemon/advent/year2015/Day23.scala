package org.lemon.advent.year2015

import org.lemon.advent.lib.*

private object Day23:

  case class State(registers: Map[String, Int], pointer: Int):
    def step(r: String)(map: Option[Int] => Option[Int]) = State(registers.updatedWith(r)(map), pointer + 1)
    def jump(offset: Int) = copy(pointer = pointer + offset)

  enum Instruction:
    case Hlf(override val register: String)
    case Tpl(override val register: String)
    case Inc(override val register: String)
    case Jmp(offset: Int)
    case Jie(override val register: String, offset: Int)
    case Jio(override val register: String, offset: Int)

    def register: String = ""

    def apply(state: State): State = this match
      case Hlf(r) => state.step(r)(_.map(_ / 2))
      case Tpl(r) => state.step(r)(_.map(_ * 3))
      case Inc(r) => state.step(r)(_.map(_ + 1))
      case Jmp(offset) => state.jump(offset)
      case Jie(r, offset) if state.registers(r) % 2 == 0 => state.jump(offset)
      case Jio(r, offset) if state.registers(r) == 1 => state.jump(offset)
      case _ => state.copy(pointer = state.pointer + 1)

  import Instruction.*

  def parse(input: String) = input.linesIterator.map {
    case s"hlf $r" => Hlf(r)
    case s"tpl $r" => Tpl(r)
    case s"inc $r" => Inc(r)
    case s"jmp $off" => Jmp(off.toInt)
    case s"jie $r, $off" => Jie(r, off.toInt)
    case s"jio $r, $off" => Jio(r, off.toInt)
  }.toIndexedSeq

  def run(program: Seq[Instruction])(state: State) =
    program.lift(state.pointer).map(_(state))

  def part1(input: String, register: String = "b") =
    val program = parse(input)
    val state = State(program.map(_.register -> 0).toMap, 0)
    Iterator.unfold(state)(run(program)(_).map(s => s -> s)).last.registers(register)

  def part2(input: String) =
    val program = parse(input)
    val state = State(program.map(_.register -> 0).toMap + ("a" -> 1), 0)
    Iterator.unfold(state)(run(program)(_).map(s => s -> s)).last.registers("b")
