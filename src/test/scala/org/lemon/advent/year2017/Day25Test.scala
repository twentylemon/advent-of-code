package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day25.*

class Day25Test extends UnitTest:

  test("part 1 example") {
    val in = """|Begin in state A.
                |Perform a diagnostic checksum after 6 steps.
                |
                |In state A:
                |  If the current value is 0:
                |    - Write the value 1.
                |    - Move one slot to the right.
                |    - Continue with state B.
                |  If the current value is 1:
                |    - Write the value 0.
                |    - Move one slot to the left.
                |    - Continue with state B.
                |
                |In state B:
                |  If the current value is 0:
                |    - Write the value 1.
                |    - Move one slot to the left.
                |    - Continue with state A.
                |  If the current value is 1:
                |    - Write the value 1.
                |    - Move one slot to the right.
                |    - Continue with state A.
                |""".stripMargin
    part1(in) shouldBe 3
  }

  test("part 1") {
    part1(read(file(2017)(25))) shouldBe 3554
  }
