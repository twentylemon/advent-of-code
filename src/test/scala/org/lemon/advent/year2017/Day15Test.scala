package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day15.*

class Day15Test extends UnitTest:

  test("part 1 example") {
    val in = """|Generator A starts with 65
                |Generator B starts with 8921
                |""".stripMargin
    part1(in) shouldBe 588
  }

  test("part 1") {
    part1(read(file(2017)(15))) shouldBe 577
  }

  test("part 2 example") {
    val in = """|Generator A starts with 65
                |Generator B starts with 8921
                |""".stripMargin
    part2(in) shouldBe 309
  }

  test("part 2") {
    part2(read(file(2017)(15))) shouldBe 316
  }
