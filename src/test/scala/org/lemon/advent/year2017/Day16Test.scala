package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day16.*

class Day16Test extends UnitTest:

  test("part 1 example") {
    val in = "s1,x3/4,pe/b"
    part1(in, programs = 5) shouldBe "baedc"
  }

  test("part 1") {
    part1(read(file(2017)(16))) shouldBe "cknmidebghlajpfo"
  }

  test("part 2 example") {
    val in = "s1,x3/4,pe/b"
    part2(in, programs = 5, dances = 2) shouldBe "ceadb"
  }

  test("part 2") {
    part2(read(file(2017)(16))) shouldBe "cbolhmkgfpenidaj"
  }
