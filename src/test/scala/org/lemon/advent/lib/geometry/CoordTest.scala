package org.lemon.advent.lib.geometry

import org.lemon.advent.*
import org.lemon.advent.lib.geometry.*

import org.scalacheck.*
import org.scalacheck.Prop.*

import scala.util.Try

class CoordTest extends UnitTest:
  test("isDefinedAt is true exactly when the grid has a value at coord") {
    check(forAll(Gen.listOf(Gen.listOf(Gen.const(0))), Gen.choose(-1, 10), Gen.choose(-1, 10)) { (grid, x, y) =>
      grid.isDefinedAt(Coord(x, y)) == Try(grid(Coord(x, y))).isSuccess
    })
  }

  test("isDefinedAt is true exactly when the lines have a char at coord") {
    check(forAll(Gen.listOf(Gen.alphaStr), Gen.choose(-1, 10), Gen.choose(-1, 10)) { (lines, x, y) =>
      lines.isDefinedAt(Coord(x, y)) == Try(lines(Coord(x, y))).isSuccess
    })
  }

  val gridAndCoord =
    for
      grid <- Gen.nonEmptyListOf(Gen.nonEmptyListOf(Arbitrary.arbitrary[Int]))
      y <- Gen.choose(0, grid.size - 1)
      x <- Gen.choose(0, grid(y).size - 1)
    yield (grid, Coord(x, y))

  test("updated grid has the value at coord") {
    check(forAll(gridAndCoord, Arbitrary.arbitrary[Int]) { case ((grid, coord), value) =>
      grid.updated(coord, value)(coord) == value
    })
  }

  test("updated leaves the shape and every other cell unchanged") {
    check(forAll(gridAndCoord, Arbitrary.arbitrary[Int]) { case ((grid, coord), value) =>
      val updated = grid.updated(coord, value)
      val others = grid.indices.flatMap(y => grid(y).indices.map(Coord(_, y))).filter(_ != coord)
      updated.map(_.size) == grid.map(_.size) && others.forall(c => updated(c) == grid(c))
    })
  }

  test("gridToMap maps each coord to its char in the lines") {
    check(forAll(Gen.listOf(Gen.alphaStr)) { lines =>
      val grid = Coord.gridToMap(lines.mkString("\n"))
      grid.forall((coord, c) => lines(coord) == c) && grid.size == lines.map(_.length).sum
    })
  }
