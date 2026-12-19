package org.lemon.advent.lib.geometry

import org.lemon.advent.*
import org.lemon.advent.lib.geometry.*

import org.scalacheck.*
import org.scalacheck.Prop.*

import scala.util.Try

class CoordTest extends UnitTest:
  def indexNear(size: Int) = Gen.choose(-size / 4 - 1, size * 5 / 4 + 1)

  test("isDefinedAt is true exactly when the grid has a value at coord") {
    val gen =
      for
        grid <- Gen.listOf(Gen.listOf(Gen.const(0)))
        y <- indexNear(grid.size)
        x <- indexNear(grid.lift(y).map(_.size).getOrElse(0))
      yield (grid, Coord(x, y))

    check(forAll(gen) { (grid, coord) =>
      grid.isDefinedAt(coord) == Try(grid(coord)).isSuccess
    })
  }

  test("isDefinedAt is true exactly when the lines have a char at coord") {
    val gen =
      for
        lines <- Gen.listOf(Gen.alphaStr)
        y <- indexNear(lines.size)
        x <- indexNear(lines.lift(y).map(_.size).getOrElse(0))
      yield (lines, Coord(x, y))

    check(forAll(gen) { (lines, coord) =>
      lines.isDefinedAt(coord) == Try(lines(coord)).isSuccess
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
