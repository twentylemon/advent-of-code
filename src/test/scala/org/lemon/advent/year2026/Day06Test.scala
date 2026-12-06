package org.lemon.advent.year2026

import org.lemon.advent.*
import org.lemon.advent.year2026.Day06.*

class Day06Test extends UnitTest:

  test("part 1 example") {
    val in = """|7-8
                |6-9,8
                |1-4,6
                |5-7,6,2
                |9-2,4
                |3-1
                |8-3""".stripMargin
    part1(in) shouldBe 6
  }

  test("part 1") {
    part1(read(file(2026)(6))) shouldBe 1487
  }

  test("part 2 example") {
    val in = """|7-8
                |6-9,8
                |1-4,6
                |5-7,6,2
                |9-2,4
                |3-1
                |8-3""".stripMargin
    part2(in, example = true) shouldBe "12,22"
  }

  test("part 2") {
    part2(read(file(2026)(6))) shouldBe "42,55"
  }
