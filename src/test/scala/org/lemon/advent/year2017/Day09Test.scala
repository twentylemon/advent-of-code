package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day09.*

class Day09Test extends UnitTest:

  for
    (input, expected) <- Seq(
      "{}" -> 1,
      "{{{}}}" -> 6,
      "{{},{}}" -> 5,
      "{{{},{},{{}}}}" -> 16,
      "{<a>,<a>,<a>,<a>}" -> 1,
      "{{<ab>},{<ab>},{<ab>},{<ab>}}" -> 9,
      "{{<!!>},{<!!>},{<!!>},{<!!>}}" -> 9,
      "{{<a!>},{<a!>},{<a!>},{<ab>}}" -> 3,
    )
  do
    test(s"part 1 example $input") {
      part1(input) shouldBe expected
    }

  test("part 1") {
    part1(read(file(2017)(9))) shouldBe 14204
  }

  for
    (input, expected) <- Seq(
      "<>" -> 0,
      "<random characters>" -> 17,
      "<<<<>" -> 3,
      "<{!>}>" -> 2,
      "<!!>" -> 0,
      "<!!!>>" -> 0,
      """<{o"i!a,<{i<a>""" -> 10,
    )
  do
    test(s"part 2 example $input") {
      part2(input) shouldBe expected
    }

  test("part 2") {
    part2(read(file(2017)(9))) shouldBe 6622
  }
