package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day13.*

class Day13Test extends UnitTest:

  test("part 1 example") {
    val in = """|0: 3
                |1: 2
                |4: 4
                |6: 4
                |""".stripMargin
    part1(in) shouldBe 24
  }

  test("part 1") {
    part1(read(file(2017)(13))) shouldBe 1504
  }

  test("part 2 example") {
    val in = """|0: 3
                |1: 2
                |4: 4
                |6: 4
                |""".stripMargin
    part2(in) shouldBe 10
  }

  test("part 2") {
    part2(read(file(2017)(13))) shouldBe 3823370
  }
