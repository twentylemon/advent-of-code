package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day22.*

class Day22Test extends UnitTest:

  test("part 1 example") {
    val in = """|..#
                |#..
                |...
                |""".stripMargin
    part1(in) shouldBe 5587
  }

  test("part 1") {
    part1(read(file(2017)(22))) shouldBe 5246
  }

  test("part 2 example") {
    val in = """|..#
                |#..
                |...
                |""".stripMargin
    part2(in) shouldBe 2511944
  }

  test("part 2") {
    part2(read(file(2017)(22))) shouldBe 2512059
  }
