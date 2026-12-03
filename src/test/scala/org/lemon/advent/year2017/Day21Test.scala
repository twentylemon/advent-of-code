package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day21.*

class Day21Test extends UnitTest:

  test("part 1 example") {
    val in = """|../.# => ##./#../...
                |.#./..#/### => #..#/..../..../#..#
                |""".stripMargin
    part1(in, iterations = 2) shouldBe 12
  }

  test("part 1") {
    part1(read(file(2017)(21))) shouldBe 152
  }

  test("part 2") {
    part2(read(file(2017)(21))) shouldBe 1956174
  }
