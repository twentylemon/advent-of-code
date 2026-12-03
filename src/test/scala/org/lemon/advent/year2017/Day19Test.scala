package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day19.*

class Day19Test extends UnitTest:

  test("part 1 example") {
    val in = """|     |
                |     |  +--+
                |     A  |  C
                | F---|----E|--+
                |     |  |  |  D
                |     +B-+  +--+
                |""".stripMargin
    part1(in) shouldBe "ABCDEF"
  }

  test("part 1") {
    part1(read(file(2017)(19))) shouldBe "VEBTPXCHLI"
  }

  test("part 2 example") {
    val in = """|     |
                |     |  +--+
                |     A  |  C
                | F---|--|-E---+
                |     |  |  |  D
                |     +B-+  +--+
                |""".stripMargin
    part2(in) shouldBe 38
  }

  test("part 2") {
    part2(read(file(2017)(19))) shouldBe 18702
  }
