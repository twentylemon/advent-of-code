package org.lemon.advent.year2026

import org.lemon.advent.*
import org.lemon.advent.year2026.Day01.*

class Day01Test extends UnitTest:

  test("part 1 example") {
    val in = """|57
                |57
                |55
                |57
                |76
                |78
                |57
                |45
                |43
                |78
                |43
                |76
                |43
                |78
                |57
                |45
                |57
                |76
                |43
                |43
                |76
                |""".stripMargin
    part1(in) shouldBe 186276
  }

  test("part 1") {
    part1(read(file(2026)(1))) shouldBe 399060480
  }

  test("part 2 example") {
    val in = """|57
                |57
                |55
                |57
                |76
                |78
                |57
                |45
                |43
                |78
                |43
                |76
                |43
                |78
                |57
                |45
                |57
                |76
                |43
                |43
                |76
                |""".stripMargin
    part2(in) shouldBe 193050
  }

  test("part 2") {
    part2(read(file(2026)(1))) shouldBe 539944710
  }
