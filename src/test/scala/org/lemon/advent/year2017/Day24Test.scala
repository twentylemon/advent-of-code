package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day24.*

class Day24Test extends UnitTest:

  test("part 1 example") {
    val in = """|0/2
                |2/2
                |2/3
                |3/4
                |3/5
                |0/1
                |10/1
                |9/10
                |""".stripMargin
    part1(in) shouldBe 31
  }

  test("part 1") {
    part1(read(file(2017)(24))) shouldBe 1868
  }

  test("part 2 example") {
    val in = """|0/2
                |2/2
                |2/3
                |3/4
                |3/5
                |0/1
                |10/1
                |9/10
                |""".stripMargin
    part2(in) shouldBe 19
  }

  test("part 2") {
    part2(read(file(2017)(24))) shouldBe 1841
  }
