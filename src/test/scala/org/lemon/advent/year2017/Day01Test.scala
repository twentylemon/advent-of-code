package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day01.*

class Day01Test extends UnitTest:

  for
    (input, expected) <- Seq(
      "1122" -> 3,
      "1111" -> 4,
      "1234" -> 0,
      "91212129" -> 9,
    )
  do
    test(s"part 1 example $input") {
      part1(input) shouldBe expected
    }

  test("part 1") {
    part1(read(file(2017)(1))) shouldBe 1175
  }

  for
    (input, expected) <- Seq(
      "1212" -> 6,
      "1221" -> 0,
      "123425" -> 4,
      "123123" -> 12,
      "12131415" -> 4,
    )
  do
    test(s"part 2 example $input") {
      part2(input) shouldBe expected
    }

  test("part 2") {
    part2(read(file(2017)(1))) shouldBe 1166
  }
