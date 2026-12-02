package org.lemon.advent.year2017

import org.lemon.advent.lib.*

private object Day16:

  sealed trait Move extends (String => String)
  case class Spin(n: Int) extends Move:
    def apply(in: String) = in.takeRight(n) + in.dropRight(n)
  case class Exchange(a: Int, b: Int) extends Move:
    def apply(in: String) = in.updated(a, in(b)).updated(b, in(a))
  case class Partner(a: Char, b: Char) extends Move:
    def apply(in: String) = Exchange(in.indexOf(a), in.indexOf(b))(in)

  def parse(input: String) = input.csv.map {
    case s"s$n" => Spin(n.toInt)
    case s"x$a/$b" => Exchange(a.toInt, b.toInt)
    case s"p$a/$b" => Partner(a.head, b.head)
  }

  def lineup(programs: Int) = ('a' to 'z').take(programs).mkString

  def dance(moves: Seq[Move])(dancers: String) =
    moves.foldLeft(dancers)((dancers, move) => move(dancers))

  def part1(input: String, programs: Int = 16): String =
    dance(parse(input))(lineup(programs))

  def part2(input: String, programs: Int = 16, dances: Int = 1_000_000_000): String =
    findCycleBy(lineup(programs))(dance(parse(input))).stateAt(dances)
