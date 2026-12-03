package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day18.*

class Day18Test extends UnitTest:

  test("part 1 example") {
    val in = """|set a 1
                |add a 2
                |mul a a
                |mod a 5
                |snd a
                |set a 0
                |rcv a
                |jgz a -1
                |set a 1
                |jgz a -2""".stripMargin
    part1(in) shouldBe 4
  }

  test("part 1") {
    part1(read(file(2017)(18))) shouldBe 4601
  }

  test("part 2 example") {
    val in = """|snd 1
                |snd 2
                |snd p
                |rcv a
                |rcv b
                |rcv c
                |rcv d""".stripMargin
    part2(in) shouldBe 3
  }

  test("part 2") {
    part2(read(file(2017)(18))) shouldBe 6858
  }
