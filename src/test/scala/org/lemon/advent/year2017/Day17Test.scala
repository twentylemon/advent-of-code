package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day17.*

class Day17Test extends UnitTest:

  test("part 1 example") {
    part1("3") shouldBe 638
  }

  test("part 1") {
    part1(read(file(2017)(17))) shouldBe 355
  }

  test("part 2") {
    part2(read(file(2017)(17))) shouldBe 6154117
  }
