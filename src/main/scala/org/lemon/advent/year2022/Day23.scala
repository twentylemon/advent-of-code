package org.lemon.advent.year2022

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

private object Day23:

  case class Check(conditions: Seq[Coord => Coord], move: Coord => Coord)

  def u(c: Coord) = c.up
  def d(c: Coord) = c.down
  def l(c: Coord) = c.left
  def r(c: Coord) = c.right
  def ul(c: Coord) = c.up.left
  def ur(c: Coord) = c.up.right
  def dl(c: Coord) = c.down.left
  def dr(c: Coord) = c.down.right

  def parse(input: String): Set[Coord] =
    Coord.gridToMap(input).keysOf('#')

  val checks =
    Seq(Check(Seq(u, ur, ul), u), Check(Seq(d, dr, dl), d), Check(Seq(l, ul, dl), l), Check(Seq(r, ur, dr), r))

  def candidate(elf: Coord, round: Int, elves: Set[Coord]) =
    def move(check: Check) =
      Option.unless(check.conditions.exists(f => elves(f(elf))))(check.move(elf))

    val shouldChill = !elf.surrounding.exists(elves)
    val check = Iterator.continually(checks).flatten.drop(round % checks.size)
    if shouldChill then None
    else check.take(checks.size).flatMap(move).nextOption()

  def simulate(elves: Set[Coord]) =
    Iterator.unfold((elves, 0))((elfyLads, round) =>
      val candidates = elfyLads.iterator.flatMap(elf => candidate(elf, round, elfyLads).map(elf -> _)).toMap
      val counts = candidates.values.frequencies
      val valid = candidates.filter((_, cand) => counts(cand) == 1)
      if valid.isEmpty then None
      else
        val afterMove = elfyLads -- valid.keySet ++ valid.values
        Some(afterMove, (afterMove, round + 1))
    )

  def part1(input: String) =
    val start = parse(input)
    val end = simulate(start).nth(9)
    Area(end).size - start.size

  def part2(input: String) =
    simulate(parse(input)).size + 1
