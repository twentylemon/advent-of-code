package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day20.*

class Day20Test extends UnitTest:

  test("part 1 example") {
    val in = """|p=< 3,0,0>, v=< 2,0,0>, a=<-1,0,0>
                |p=< 4,0,0>, v=< 0,0,0>, a=<-2,0,0>
                |""".stripMargin
    part1(in) shouldBe 0
  }

  test("part 1") {
    part1(read(file(2017)(20))) shouldBe 243
  }

  test("part 2 example") {
    val in = """|p=<-6,0,0>, v=< 3,0,0>, a=< 0,0,0>
                |p=<-4,0,0>, v=< 2,0,0>, a=< 0,0,0>
                |p=<-2,0,0>, v=< 1,0,0>, a=< 0,0,0>
                |p=< 3,0,0>, v=<-1,0,0>, a=< 0,0,0>
                |""".stripMargin
    part2(in) shouldBe 1
  }

  test("part 2") {
    part2(read(file(2017)(20))) shouldBe 648
  }
