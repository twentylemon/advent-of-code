package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day08.*

class Day08Test extends UnitTest:

  test("part 1 example") {
    val in = """|b inc 5 if a > 1
                |a inc 1 if b < 5
                |c dec -10 if a >= 1
                |c inc -20 if c == 10
                |""".stripMargin
    part1(in) shouldBe 1
  }

  test("part 1") {
    part1(read(file(2017)(8))) shouldBe 5215
  }

  test("part 2 example") {
    val in = """|b inc 5 if a > 1
                |a inc 1 if b < 5
                |c dec -10 if a >= 1
                |c inc -20 if c == 10
                |""".stripMargin
    part2(in) shouldBe 10
  }

  test("part 2") {
    part2(read(file(2017)(8))) shouldBe 6419
  }
