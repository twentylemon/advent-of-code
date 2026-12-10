package org.lemon.advent.year2015

import org.lemon.advent.lib.*

private object Day10:

  def lookSay(str: String) = Iterator
    .unfold(0)(idx =>
      Option.when(idx < str.size) {
        val ch = str(idx)
        val length = str.segmentLength(_ == ch, idx)
        (s"$length$ch", idx + length)
      }
    )
    .mkString

  def part1(input: String, times: Int = 40) =
    Iterator.iterate(input)(lookSay).nth(times).size

  def part2(input: String) =
    Iterator.iterate(input)(lookSay).nth(50).size
