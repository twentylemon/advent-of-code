package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day07.*

class Day07Test extends UnitTest:

  test("part 1 example") {
    val in = """|pbga (66)
                |xhth (57)
                |ebii (61)
                |havc (66)
                |ktlj (57)
                |fwft (72) -> ktlj, cntj, xhth
                |qoyq (66)
                |padx (45) -> pbga, havc, qoyq
                |tknk (41) -> ugml, padx, fwft
                |jptl (61)
                |ugml (68) -> gyxo, ebii, jptl
                |gyxo (61)
                |cntj (57)
                |""".stripMargin
    part1(in) shouldBe "tknk"
  }

  test("part 1") {
    part1(read(file(2017)(7))) shouldBe "mkxke"
  }

  test("part 2 example") {
    val in = """|pbga (66)
                |xhth (57)
                |ebii (61)
                |havc (66)
                |ktlj (57)
                |fwft (72) -> ktlj, cntj, xhth
                |qoyq (66)
                |padx (45) -> pbga, havc, qoyq
                |tknk (41) -> ugml, padx, fwft
                |jptl (61)
                |ugml (68) -> gyxo, ebii, jptl
                |gyxo (61)
                |cntj (57)
                |""".stripMargin
    part2(in) shouldBe 60
  }

  test("part 2") {
    part2(read(file(2017)(7))) shouldBe 268
  }
