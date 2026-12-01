package org.lemon.advent.year2017

import org.lemon.advent.lib.*

import scala.annotation.tailrec

private object Day09:

  def parse(input: String) = input.toList

  def score(stream: List[Char]): (Int, Int) =
    @tailrec
    def loop(stream: List[Char], depth: Int, garbage: Boolean, total: Int, removed: Int): (Int, Int) =
      stream match
        case '!' :: _ :: rest if garbage => loop(rest, depth, garbage, total, removed)
        case '>' :: rest if garbage => loop(rest, depth, garbage = false, total, removed)
        case _ :: rest if garbage => loop(rest, depth, garbage, total, removed + 1)
        case '{' :: rest => loop(rest, depth + 1, garbage, total, removed)
        case '}' :: rest => loop(rest, depth - 1, garbage, total + depth, removed)
        case '<' :: rest => loop(rest, depth, garbage = true, total, removed)
        case _ :: rest => loop(rest, depth, garbage, total, removed)
        case Nil => (total, removed)

    loop(stream, depth = 0, garbage = false, total = 0, removed = 0)

  def part1(input: String) =
    val (total, _) = score(parse(input))
    total

  def part2(input: String) =
    val (_, removed) = score(parse(input))
    removed
