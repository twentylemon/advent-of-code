package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day12.*

class Day12Test extends UnitTest:

  test("part 1 example") {
    val in = """|0 <-> 2
                |1 <-> 1
                |2 <-> 0, 3, 4
                |3 <-> 2, 4
                |4 <-> 2, 3, 6
                |5 <-> 6
                |6 <-> 4, 5
                |""".stripMargin
    part1(in) shouldBe 6
  }

  test("part 1") {
    part1(read(file(2017)(12))) shouldBe 130
  }

  test("part 2 example") {
    val in = """|0 <-> 2
                |1 <-> 1
                |2 <-> 0, 3, 4
                |3 <-> 2, 4
                |4 <-> 2, 3, 6
                |5 <-> 6
                |6 <-> 4, 5
                |""".stripMargin
    part2(in) shouldBe 2
  }

  test("part 2") {
    part2(read(file(2017)(12))) shouldBe 189
  }
