package org.lemon.advent.year2023

import org.lemon.advent.lib.*

import scala.annotation.tailrec
import scala.collection.immutable.Queue

private object Day20:

  sealed trait Circuit:
    def name: String
    def downstream: Seq[String]

  case class Broadcast(name: String, downstream: Seq[String]) extends Circuit
  case class FlipFlip(name: String, downstream: Seq[String]) extends Circuit
  case class Conjuction(name: String, downstream: Seq[String]) extends Circuit
  case class Output(name: String) extends Circuit:
    def downstream: Seq[String] = Seq.empty

  case class Memory(flipFlips: Map[String, Boolean], conjuctions: Map[String, Map[String, Boolean]])

  def parse(input: String) =
    val circuits = input.linesIterator
      .map {
        case s"%$name -> $downstream" => FlipFlip(name = name, downstream = downstream.csv)
        case s"&$name -> $downstream" => Conjuction(name = name, downstream = downstream.csv)
        case s"broadcaster -> $downstream" => Broadcast(name = "broadcaster", downstream = downstream.csv)
      }
      .map(circuit => circuit.name -> circuit)
      .toMap + ("button" -> Broadcast(name = "button", downstream = Seq("broadcaster")))

    val expected = input.linesIterator.flatMap(_.split(" -> ").last.csv).distinct.filterNot(circuits.contains)
    circuits ++ expected.map(name => name -> Output(name))

  def initialMemory(circuits: Map[String, Circuit]) =
    val conjuctions = circuits.values.toSeq
      .flatMap(from => from.downstream.map(circuits).collect { case to: Conjuction => to.name -> from.name })
      .groupMap(_._1)(_._2 -> false)
      .transform((_, inputs) => inputs.toMap)
    Memory(Map.empty.withDefaultValue(false), conjuctions)

  def receive(memory: Memory, to: Circuit, signal: Boolean, from: Circuit): (Option[Boolean], Memory) = to match
    case Broadcast(_, _) => (Some(false), memory)
    case FlipFlip(name, _) if !signal =>
      val state = !memory.flipFlips(name)
      (Some(state), memory.copy(flipFlips = memory.flipFlips.updated(name, state)))
    case FlipFlip(_, _) => (None, memory)
    case Conjuction(name, _) =>
      val inputs = memory.conjuctions(name).updated(from.name, signal)
      (Some(inputs.values.exists(!_)), memory.copy(conjuctions = memory.conjuctions.updated(name, inputs)))
    case Output(_) => (None, memory)

  def pressTheButton(circuits: Map[String, Circuit], memory: Memory): (Seq[(Boolean, Circuit)], Memory) =
    @tailrec
    def loop(
        queue: Queue[(Boolean, Circuit, Circuit)],
        memory: Memory,
        pulses: Vector[(Boolean, Circuit)]
    ): (Seq[(Boolean, Circuit)], Memory) = queue.dequeueOption match
      case None => (pulses, memory)
      case Some(((signal, from, to), rest)) =>
        val (sent, next) = receive(memory, to, signal, from)
        val outgoing = sent.toSeq.flatMap(s => to.downstream.map(name => (s, to, circuits(name))))
        loop(rest.enqueueAll(outgoing), next, pulses :+ (signal, from))
    loop(Queue((false, circuits("button"), circuits("broadcaster"))), memory, Vector.empty)

  def part1(input: String) =
    val circuits = parse(input)
    val signals = Iterator.iterate((Seq.empty[(Boolean, Circuit)], initialMemory(circuits)))((_, memory) =>
      pressTheButton(circuits, memory)
    )
      .drop(1)
      .take(1000)
      .flatMap(_._1.map(_._1))
      .toSeq
    signals.count(!_).toLong * signals.count(identity)

  def part2(input: String): Long =
    val circuits = parse(input)

    // my input has (&xl, &ln, &xp, &gp) -> &df -> rx
    val chain = Seq("xl", "ln", "xp", "gp")

    Iterator.iterate((0L, initialMemory(circuits), Map.empty[String, Long]))((press, memory, firstHigh) =>
      val (pulses, next) = pressTheButton(circuits, memory)
      val highs = pulses.collect { case (true, from) if chain.contains(from.name) => from.name -> (press + 1) }
      (press + 1, next, highs.toMap ++ firstHigh)
    )
      .take(100000)
      .find((_, _, firstHigh) => firstHigh.size == chain.size)
      .map((_, _, firstHigh) => firstHigh.values.lcm)
      .getOrElse(0L)
