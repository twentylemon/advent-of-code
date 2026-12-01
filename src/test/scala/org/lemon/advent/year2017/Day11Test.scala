package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day11.*

class Day11Test extends UnitTest:

  for
    (input, expected) <- Seq(
      "ne,ne,ne" -> 3,
      "ne,ne,sw,sw" -> 0,
      "ne,ne,s,s" -> 2,
      "se,sw,se,sw,sw" -> 3,
    )
  do
    test(s"part 1 example $input") {
      part1(input) shouldBe expected
    }

  test("part 1") {
    part1(read(file(2017)(11))) shouldBe 784
  }

  for
    (input, expected) <- Seq(
      "ne,ne,ne" -> 3,
      "ne,ne,sw,sw" -> 2,
      "ne,ne,s,s" -> 2,
      "se,sw,se,sw,sw" -> 3,
    )
  do
    test(s"part 2 example $input") {
      part2(input) shouldBe expected
    }

  test("part 2") {
    part2(read(file(2017)(11))) shouldBe 1558
  }
