package org.lemon.advent.year2026

import org.lemon.advent.*
import org.lemon.advent.year2026.Day07.*
import org.scalatest.concurrent.{Signaler, ThreadSignaler, TimeLimits}
import org.scalatest.time.SpanSugar.*

class Day07Test extends UnitTest with TimeLimits:
  given Signaler = ThreadSignaler

  test("part 1 example") {
    val in = """|A is at 10606,13707
                |B is +17,-161 from A
                |C is -91,+60 from D
                |E is at 10379,13888
                |G is +0,-0 from H
                |SHOVEL is between F and C
                |F is at 9960,13817
                |D is between E and B""".stripMargin
    part1(in) shouldBe "10185,13797"
  }

  test("part 1") {
    part1(read(file(2026)(7))) shouldBe "14381,17240"
  }

  // test("part 2") {
  //   failAfter(30.seconds) {
  //     part2(read(file(2026)(7))) shouldBe ""
  //   }
  // }
