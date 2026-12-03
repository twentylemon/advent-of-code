package org.lemon.advent.year2017

import org.lemon.advent.lib.*

import scala.annotation.tailrec
import scala.collection.immutable.Queue

private object Day18:

  sealed trait Instruction
  case class Snd(x: String) extends Instruction
  case class Set(x: String, y: String) extends Instruction
  case class Add(x: String, y: String) extends Instruction
  case class Mul(x: String, y: String) extends Instruction
  case class Mod(x: String, y: String) extends Instruction
  case class Recover(x: String) extends Instruction
  case class Receive(x: String) extends Instruction
  case class Jgz(x: String, offset: String) extends Instruction

  case class State(
      id: Long,
      instructions: Seq[Instruction],
      registers: Map[String, Long],
      inbound: Queue[Long] = Queue.empty,
      outbound: Queue[Long] = Queue.empty,
      waiting: Boolean = false,
      sent: Int = 0,
      pointer: Int = 0,
  ):
    def terminated = instructions.lift(pointer).isEmpty

  def parse(input: String, receive: Boolean) = input.linesIterator.map {
    case s"snd $x" => Snd(x)
    case s"set $x $y" => Set(x, y)
    case s"add $x $y" => Add(x, y)
    case s"mul $x $y" => Mul(x, y)
    case s"mod $x $y" => Mod(x, y)
    case s"rcv $x" => if receive then Receive(x) else Recover(x)
    case s"jgz $x $offset" => Jgz(x, offset)
  }.toIndexedSeq

  def run(state: State) =
    def valueOf(x: String) = x.toLongOption.getOrElse(state.registers(x))
    def step(r: String)(value: Long) =
      state.copy(registers = state.registers.updated(r, value), pointer = state.pointer + 1)

    state.instructions.lift(state.pointer).map {
      case Snd(x) => state.copy(
          outbound = state.outbound.enqueue(valueOf(x)),
          sent = state.sent + 1,
          pointer = state.pointer + 1,
        )
      case Recover(x) if valueOf(x) != 0 => state.copy(waiting = true)
      case Receive(x) => state.inbound.dequeueOption match
          case Some((value, rest)) => step(x)(value).copy(inbound = rest, waiting = false)
          case None => state.copy(waiting = true)
      case Set(x, y) => step(x)(valueOf(y))
      case Add(x, y) => step(x)(valueOf(x) + valueOf(y))
      case Mul(x, y) => step(x)(valueOf(x) * valueOf(y))
      case Mod(x, y) => step(x)(valueOf(x) % valueOf(y))
      case Jgz(x, offset) if valueOf(x) > 0 => state.copy(pointer = state.pointer + valueOf(offset).toInt)
      case _ => state.copy(pointer = state.pointer + 1)
    }

  def runUntilBlocked(state: State) =
    @tailrec
    def loop(state: State): State = run(state) match
      case Some(next) if next.waiting => next
      case Some(next) => loop(next)
      case None => state
    loop(state)

  def start(instructions: Seq[Instruction], id: Long) =
    State(id, instructions, Map("p" -> id).withDefaultValue(0L))

  def part1(input: String) =
    runUntilBlocked(start(parse(input, receive = false), 0)).outbound.last

  def part2(input: String) =
    val instructions = parse(input, receive = true)

    @tailrec
    def loop(running: State, other: State): Seq[State] =
      val blocked = runUntilBlocked(running)
      if blocked.outbound.isEmpty && (other.waiting || other.terminated) then Seq(blocked, other)
      else loop(other.copy(inbound = other.inbound ++ blocked.outbound), blocked.copy(outbound = Queue.empty))

    loop(start(instructions, 0), start(instructions, 1)).find(_.id == 1).get.sent
