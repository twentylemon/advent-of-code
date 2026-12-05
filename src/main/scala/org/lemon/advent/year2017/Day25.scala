package org.lemon.advent.year2017

import org.lemon.advent.lib.*

private object Day25:

  case class Tape(left: List[Boolean] = Nil, current: Boolean = false, right: List[Boolean] = Nil):
    def write(value: Boolean) = copy(current = value)
    def moveLeft = Tape(left.drop(1), left.headOption.getOrElse(false), current :: right)
    def moveRight = Tape(current :: left, right.headOption.getOrElse(false), right.drop(1))
    def ones = left.count(identity) + right.count(identity) + (if current then 1 else 0)

  case class Action(write: Boolean, moveRight: Boolean, next: Int)
  case class State(ifZero: Action, ifOne: Action)
  case class Program(states: Seq[State], state: Int, tape: Tape = Tape())

  def parseAction(write: String, move: String, continue: String) =
    (write, move, continue).runtimeChecked match
      case (s"- Write the value $v.", s"- Move one slot to the $d.", s"- Continue with state $n.") =>
        Action(write = v == "1", moveRight = d == "right", next = n.head - 'A')

  def parse(input: String) =
    val Seq(header, blocks*) = input.chunks.runtimeChecked
    val states = blocks
      .map(_.linesIterator.map(_.trim).toSeq)
      .map {
        case Seq(s"In state $name:", _, z1, z2, z3, _, o1, o2, o3) =>
          name -> State(parseAction(z1, z2, z3), parseAction(o1, o2, o3))
      }
      .sortBy(_._1)
      .map(_._2)
      .toIndexedSeq
    header.linesIterator.map(_.trim).toSeq match
      case Seq(s"Begin in state $start.", s"Perform a diagnostic checksum after $steps steps.") =>
        (Program(states, start.head - 'A'), steps.toInt)

  def step(program: Program) =
    val state = program.states(program.state)
    val Action(write, moveRight, next) = if program.tape.current then state.ifOne else state.ifZero
    val written = program.tape.write(write)
    program.copy(tape = if moveRight then written.moveRight else written.moveLeft, state = next)

  def part1(input: String) =
    val (program, steps) = parse(input)
    Iterator.iterate(program)(step).nth(steps).tape.ones
