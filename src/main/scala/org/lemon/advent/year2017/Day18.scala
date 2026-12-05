package org.lemon.advent.year2017

import scala.annotation.tailrec
import scala.collection.immutable.Queue

private object Day18:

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
    def valueOf(x: String) = x.toLongOption.getOrElse(registers(x))
    def step(r: String)(value: Long) = copy(registers = registers.updated(r, value), pointer = pointer + 1)

  enum Instruction:
    case Snd(x: String)
    case Set(x: String, y: String)
    case Add(x: String, y: String)
    case Mul(x: String, y: String)
    case Mod(x: String, y: String)
    case Recover(x: String)
    case Receive(x: String)
    case Jgz(x: String, offset: String)

    def apply(state: State): State = this match
      case Snd(x) => state.copy(
          outbound = state.outbound.enqueue(state.valueOf(x)),
          sent = state.sent + 1,
          pointer = state.pointer + 1,
        )
      case Recover(x) if state.valueOf(x) != 0 => state.copy(waiting = true)
      case Receive(x) => state.inbound.dequeueOption match
          case Some((value, rest)) => state.step(x)(value).copy(inbound = rest, waiting = false)
          case None => state.copy(waiting = true)
      case Set(x, y) => state.step(x)(state.valueOf(y))
      case Add(x, y) => state.step(x)(state.valueOf(x) + state.valueOf(y))
      case Mul(x, y) => state.step(x)(state.valueOf(x) * state.valueOf(y))
      case Mod(x, y) => state.step(x)(state.valueOf(x) % state.valueOf(y))
      case Jgz(x, offset) if state.valueOf(x) > 0 => state.copy(pointer = state.pointer + state.valueOf(offset).toInt)
      case _ => state.copy(pointer = state.pointer + 1)

  import Instruction.*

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
    state.instructions.lift(state.pointer).map(_(state))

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
