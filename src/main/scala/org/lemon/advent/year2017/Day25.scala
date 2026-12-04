package org.lemon.advent.year2017

import org.lemon.advent.lib.*

import scala.util.chaining.*

private object Day25:

  case class Tape(left: List[Boolean] = Nil, current: Boolean = false, right: List[Boolean] = Nil):
    def write(value: Boolean) = copy(current = value)
    def moveLeft = Tape(left.drop(1), left.headOption.getOrElse(false), current :: right)
    def moveRight = Tape(current :: left, right.headOption.getOrElse(false), right.drop(1))
    def ones = left.count(identity) + right.count(identity) + (if current then 1 else 0)

  case class State(ifZero: Program => Program, ifOne: Program => Program)
  case class Program(states: Seq[State], state: Int, tape: Tape = Tape())

  def parseAction(write: String, move: String, continue: String): Program => Program =
    (write, move, continue).runtimeChecked match
      case (s"- Write the value $v.", s"- Move one slot to the $d.", s"- Continue with state $n.") =>
        val value = v == "1"
        val dir: Tape => Tape = if d == "right" then _.moveRight else _.moveLeft
        val next = n.head - 'A'
        program => program.copy(tape = program.tape.write(value).pipe(dir), state = next)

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
    val action = if program.tape.current then state.ifOne else state.ifZero
    action(program)

  def part1(input: String) =
    val (program, steps) = parse(input)
    Iterator.iterate(program)(step).nth(steps).tape.ones
