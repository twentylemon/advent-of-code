package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day02.*

class Day02Test extends UnitTest:

  test("part 1 example") {
    val in = """|5 1 9 5
                |7 5 3
                |2 4 6 8
                |""".stripMargin
    part1(in) shouldBe 18
  }

  test("part 1") {
    part1(read(file(2017)(2))) shouldBe 46402
  }

  test("part 2 example") {
    val in = """|5 9 2 8
                |9 4 7 3
                |3 8 6 5
                |""".stripMargin
    part2(in) shouldBe 9
  }

  test("part 2") {
    part2(read(file(2017)(2))) shouldBe 265
  }
