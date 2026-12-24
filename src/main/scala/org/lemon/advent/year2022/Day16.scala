package org.lemon.advent.year2022

import org.lemon.advent.lib.*
import org.lemon.advent.lib.graph.*

import scala.collection.immutable.BitSet

private object Day16:

  case class Valve(id: String, rate: Int, tunnels: Seq[String])

  def parseValve(in: String) = in match
    case s"Valve $id has flow rate=$rate; $_ $_ to $_ $tunnels" =>
      Valve(id = id, rate = rate.toInt, tunnels = tunnels.csv)

  def maxFlow(startValve: String, timeLimit: Int, turnsRemaining: Int, allValves: Seq[Valve]): Int =
    val valveByName = allValves.map(v => v.id -> v).toMap
    val flowValves = allValves.filter(_.rate > 0)

    val adjacency = (id: String) => valveByName(id).tunnels
    val sources = startValve +: flowValves.map(_.id)
    val targets = sources.map(from =>
      val distances = distanceFrom(adjacency, from)
      for
        (target, idx) <- flowValves.zip(1 to flowValves.size)
        distance <- distances.get(target.id)
      yield (target, idx, distance)
    ).toIndexedSeq

    lazy val compute: (Int, Int, BitSet, Int) => Int = memoize { (valve, timeLeft, openValves, turnsLeft) =>
      val best = targets(valve).iterator
        .filterNot((_, idx, _) => openValves(idx))
        .filter((_, _, d) => d + 1 < timeLeft)
        .map((target, idx, d) =>
          val remaining = timeLeft - d - 1
          remaining * target.rate + compute(idx, remaining, openValves + idx, turnsLeft)
        )
        .maxOption
        .getOrElse(0)

      // elebro takes over
      if turnsLeft > 0 then best.max(compute(0, timeLimit, openValves, turnsLeft - 1))
      else best
    }

    compute(0, timeLimit, BitSet.empty, turnsRemaining)

  def part1(input: String): Int =
    val allValves = input.linesIterator.map(parseValve).toSeq
    maxFlow("AA", 30, 0, allValves)

  def part2(input: String): Int =
    val allValves = input.linesIterator.map(parseValve).toSeq
    maxFlow("AA", 26, 1, allValves)
