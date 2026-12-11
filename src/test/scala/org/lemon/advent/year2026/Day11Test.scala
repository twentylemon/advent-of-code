package org.lemon.advent.year2026

import org.lemon.advent.*
import org.lemon.advent.year2026.Day11.*

class Day11Test extends UnitTest:

  test("part 1 example") {
    val in = """|acc = acc + 48 if acc < 460
                |acc = 1538 - acc
                |acc = 2109 - acc if acc > 1055
                |acc = acc + 513
                |acc = acc + -8 if acc > 1554
                |acc = 3937 - acc
                |acc = 4773 - acc if acc > 2385
                |acc = acc + 1 if acc > 2380
                |acc = 4765 - acc if acc < 2382
                |acc = acc + -1 if acc < 2384
                |acc = 4769 - acc if acc < 2385
                |acc = acc + -359""".stripMargin
    part1(in) shouldBe 3545
  }

  test("part 1") {
    part1(read(file(2026)(11))) shouldBe 11683170268L
  }

  test("part 2 example") {
    val in = """|acc = acc + 48 if acc < 460
                |acc = 1538 - acc
                |acc = 2109 - acc if acc > 1055
                |acc = acc + 513
                |acc = acc + -8 if acc > 1554
                |acc = 3937 - acc
                |acc = 4773 - acc if acc > 2385
                |acc = acc + 1 if acc > 2380
                |acc = 4765 - acc if acc < 2382
                |acc = acc + -1 if acc < 2384
                |acc = 4769 - acc if acc < 2385
                |acc = acc + -359""".stripMargin
    part2(in) shouldBe 40
  }

  test("part 2") {
    part2(read(file(2026)(11))) shouldBe 155439761028580L
  }
