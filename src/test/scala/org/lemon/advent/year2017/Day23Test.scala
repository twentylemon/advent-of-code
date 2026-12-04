package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day23.*

class Day23Test extends UnitTest:

  test("part 1") {
    part1(read(file(2017)(23))) shouldBe 6724
  }

  test("part 2") {
    part2(read(file(2017)(23))) shouldBe 903
  }
