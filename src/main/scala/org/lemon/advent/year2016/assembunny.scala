package org.lemon.advent.year2016

private object Assembunny:

  case class State(
      program: Seq[Instruction],
      registers: Map[String, Int],
      output: Option[Int] = None,
      pointer: Int = 0
  ):
    def valueOf(x: String) = x.toIntOption.getOrElse(registers(x))
    def step(r: String)(value: Int) =
      copy(registers = registers.updated(r, value), pointer = pointer + 1, output = None)
    def jump(offset: String) = copy(pointer = pointer + valueOf(offset), output = None)

  enum Instruction:
    case Cpy(x: String, y: String)
    case Inc(x: String)
    case Dec(x: String)
    case Jnz(x: String, offset: String)
    case Tgl(x: String)
    case Out(x: String)

    def toggled: Instruction = this match
      case Inc(x) => Dec(x)
      case Dec(x) => Inc(x)
      case Tgl(x) => Inc(x)
      case Out(x) => Inc(x)
      case Jnz(x, y) => Cpy(x, y)
      case Cpy(x, y) => Jnz(x, y)

    def apply(state: State): State = this match
      case Cpy(x, y) => state.step(y)(state.valueOf(x))
      case Inc(x) => state.step(x)(state.valueOf(x) + 1)
      case Dec(x) => state.step(x)(state.valueOf(x) - 1)
      case Out(x) => state.copy(output = Some(state.valueOf(x)), pointer = state.pointer + 1)
      case Jnz(x, offset) if state.valueOf(x) != 0 => state.jump(offset)
      case Tgl(x) =>
        val at = state.pointer + state.valueOf(x)
        val toggled = state.program.lift(at).map(_.toggled)
        state.copy(program = state.program.patch(at, toggled, 1), pointer = state.pointer + 1, output = None)
      case _ => state.copy(pointer = state.pointer + 1, output = None)

  import Instruction.*

  def parse(input: String) = input.linesIterator.map {
    case s"cpy $x $y" => Cpy(x, y)
    case s"inc $x" => Inc(x)
    case s"dec $x" => Dec(x)
    case s"jnz $x $offset" => Jnz(x, offset)
    case s"tgl $x" => Tgl(x)
    case s"out $x" => Out(x)
  }.toIndexedSeq

  def run(state: State) =
    state.program.slice(state.pointer, state.pointer + 6) match
      case Seq(Cpy(b, c), Inc(a), Dec(c2), Jnz(c3, oc), Dec(d), Jnz(d2, od))
          if c == c2 && c == c3 && state.valueOf(oc) == -2 && d == d2 && state.valueOf(od) == -5 =>
        val total = state.valueOf(a) + state.valueOf(b) * state.valueOf(d)
        Some(state.copy(
          registers = state.registers.updated(a, total).updated(c, 0).updated(d, 0),
          pointer = state.pointer + 6,
          output = None,
        ))
      case Seq(Inc(a), Dec(b), Jnz(b2, o), _*) if b == b2 && state.valueOf(o) == -2 =>
        Some(state.copy(
          registers = state.registers.updated(a, state.valueOf(a) + state.valueOf(b)).updated(b, 0),
          pointer = state.pointer + 3,
          output = None,
        ))
      case _ => state.program.lift(state.pointer).map(_(state))
