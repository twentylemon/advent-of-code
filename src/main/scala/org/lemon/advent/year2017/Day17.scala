package org.lemon.advent.year2017

import org.lemon.advent.lib.*

import scala.annotation.tailrec

private object Day17:

  def part1(input: String) =
    val step = input.trim.toInt
    val (buffer, _) = (1 to 2017).foldLeft((Vector(0), 0)) { case ((buffer, pos), value) =>
      val insertAt = (pos + step) % buffer.size + 1
      (buffer.patch(insertAt, Seq(value), 0), insertAt)
    }
    buffer((buffer.indexOf(2017) + 1) % buffer.size)

  def part2(input: String) =
    val step = input.trim.toInt
    @tailrec
    def loop(prev: Int, pos: Int, afterZero: Int): Int =
      if prev == 50_000_000 then afterZero
      else
        val insertAt = (pos + step) % (prev + 1) + 1
        loop(prev + 1, insertAt, if insertAt == 1 then prev + 1 else afterZero)

    loop(0, 0, 0)
