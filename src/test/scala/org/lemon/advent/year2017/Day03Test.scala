package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day03.*

class Day03Test extends UnitTest:

  for
    (input, expected) <- Seq(
      "1" -> 0,
      "12" -> 3,
      "23" -> 2,
      "1024" -> 31,
    )
  do
    test(s"part 1 example $input") {
      part1(input) shouldBe expected
    }

  test("part 1") {
    part1(read(file(2017)(3))) shouldBe 480
  }

  for
    (input, expected) <- Seq(
      "1" -> 2,
      "2" -> 4,
      "4" -> 5,
      "5" -> 10,
      "100" -> 122,
      "747" -> 806,
    )
  do
    test(s"part 2 example $input") {
      part2(input) shouldBe expected
    }

  test("part 2") {
    part2(read(file(2017)(3))) shouldBe 349975
  }
