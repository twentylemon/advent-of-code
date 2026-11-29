package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day06.*

class Day06Test extends UnitTest:

  test("part 1 example") {
    val in = "0 2 7 0"
    part1(in) shouldBe 5
  }

  test("part 1") {
    part1(read(file(2017)(6))) shouldBe 3156
  }

  test("part 2 example") {
    val in = "0 2 7 0"
    part2(in) shouldBe 4
  }

  test("part 2") {
    part2(read(file(2017)(6))) shouldBe 1610
  }
