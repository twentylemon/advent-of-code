package org.lemon.advent.year2026

import org.lemon.advent.*
import org.lemon.advent.year2026.Day05.*

class Day05Test extends UnitTest:

  test("part 1 example") {
    val in = "[9] [*9] [/2] [1->9] [oct] [bksp]"
    part1(in) shouldBe 4268
  }

  test("part 1") {
    part1(read(file(2026)(5))) shouldBe 16122
  }

  // test("part 2 example") {
  //   val in = "[9] [*9] [/2] [1->9] [oct] [bksp]"
  //   part2(in) shouldBe 35332647
  // }

  // test("part 2") {
  //   part2(read(file(2026)(5))) shouldBe 0
  // }
