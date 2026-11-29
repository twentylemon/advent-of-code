package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day05.*

class Day05Test extends UnitTest:

  test("part 1 example") {
    val in = """|0
                |3
                |0
                |1
                |-3
                |""".stripMargin
    part1(in) shouldBe 5
  }

  test("part 1") {
    part1(read(file(2017)(5))) shouldBe 376976
  }

  test("part 2 example") {
    val in = """|0
                |3
                |0
                |1
                |-3
                |""".stripMargin
    part2(in) shouldBe 10
  }

  test("part 2") {
    part2(read(file(2017)(5))) shouldBe 29227751
  }
