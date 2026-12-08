package org.lemon.advent.year2026

import org.lemon.advent.lib.*

import scala.annotation.tailrec

private object Day08:

  def parse(input: String) = input.linesIterator.toSeq match
    case Seq(s"Seed: $seed", s"Password start: $start", s"Password length: $length") =>
      (seed, start.toInt, length.toInt)

  def part1(input: String) =
    val (seed, start, length) = parse(input)
    Iterator.iterate((seed, 1)) { case (word, n) => (word + word.slice(n - 1, 2 * n - 1).reverse, n + 1) }
      .map(_._1)
      .find(_.length >= start - 1 + length)
      .map(_.slice(start - 1, start - 1 + length))
      .get

  def part2(input: String) =
    val (seed, start, length) = parse(input)
    def lengthAt(n: Long) = seed.length + n * (n + 1) / 2
    @tailrec
    def letter(p: Long): Char =
      if p <= seed.length then seed((p - 1).toInt)
      else
        val n = (1 to Int.MaxValue).view.map(lengthAt(_)).search(p).insertionPoint + 1L
        letter(n + lengthAt(n) - p)
    val first = start + 100000000000000L
    (first until first + length).map(letter).mkString
