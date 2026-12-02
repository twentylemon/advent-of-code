package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day14.*

class Day14Test extends UnitTest:

  test("part 1 example") {
    part1("flqrgnkx") shouldBe 8108
  }

  test("part 1") {
    part1(read(file(2017)(14))) shouldBe 8140
  }

  test("part 2 example") {
    part2("flqrgnkx") shouldBe 1242
  }

  test("part 2") {
    part2(read(file(2017)(14))) shouldBe 1182
  }
