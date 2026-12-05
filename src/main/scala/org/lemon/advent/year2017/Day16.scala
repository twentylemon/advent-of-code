package org.lemon.advent.year2017

import org.lemon.advent.lib.*

private object Day16:

  sealed trait Move
  case class Spin(n: Int) extends Move
  case class Exchange(a: Int, b: Int) extends Move
  case class Partner(a: Char, b: Char) extends Move

  def parse(input: String) = input.csv.map {
    case s"s$n" => Spin(n.toInt)
    case s"x$a/$b" => Exchange(a.toInt, b.toInt)
    case s"p$a/$b" => Partner(a.head, b.head)
  }

  def lineup(programs: Int) = ('a' to 'z').take(programs).mkString

  def shimmy(dancers: String, move: Move): String = move match
    case Spin(n) => dancers.takeRight(n) + dancers.dropRight(n)
    case Exchange(a, b) => dancers.updated(a, dancers(b)).updated(b, dancers(a))
    case Partner(a, b) => shimmy(dancers, Exchange(dancers.indexOf(a), dancers.indexOf(b)))

  def dance(moves: Seq[Move])(dancers: String) =
    moves.foldLeft(dancers)(shimmy)

  def part1(input: String, programs: Int = 16) =
    dance(parse(input))(lineup(programs))

  def part2(input: String, programs: Int = 16, dances: Int = 1_000_000_000) =
    findCycleBy(lineup(programs))(dance(parse(input))).stateAt(dances)
