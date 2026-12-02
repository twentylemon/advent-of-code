package org.lemon.advent.year2026

import org.lemon.advent.*
import org.lemon.advent.year2026.Day02.*

class Day02Test extends UnitTest:

  for
    (input, expected) <- Seq(
      "obbvb" -> 16,
      "roygbv" -> 11,
      "vbgyor" -> 30,
      "vvvvvv" -> 35,
    )
  do
    test(s"part 1 example $input") {
      part1(input) shouldBe expected
    }

  test("part 1") {
    part1(read(file(2026)(2))) shouldBe 3714
  }

  for
    (input, expected) <- Seq(
      "rybryb" -> 32,
      "vrvbvg" -> 33,
      "groovyyoyo" -> 55,
      "roygbvroygbvroygbv" -> 103,
    )
  do
    test(s"part 2 example $input") {
      part2(input) shouldBe expected
    }

  test("part 2") {
    part2(read(file(2026)(2))) shouldBe 6097
  }
