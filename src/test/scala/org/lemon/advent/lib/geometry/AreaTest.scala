package org.lemon.advent.lib.geometry

import org.lemon.advent.*
import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*

class AreaTest extends UnitTest:
  test("Area of ranges covers every pair") {
    val bound = Gen.choose(-25, 25)
    val range = for a <- bound; b <- bound yield math.min(a, b) to math.max(a, b)
    check(forAll(range, range) { (xRange, yRange) =>
      Area(xRange, yRange).toSet == xRange.cartesianProduct(yRange).map(Coord(_, _)).toSet
    })
  }

  test("Area of lines covers every char") {
    val gen =
      for
        width <- Gen.choose(1, 20)
        height <- Gen.choose(1, 20)
        lines <- Gen.listOfN(height, Gen.stringOfN(width, Gen.alphaNumChar))
      yield lines
    check(forAll(gen) { lines =>
      Area(lines).toSet == Coord.gridToMap(lines.mkString("\n")).keySet && Area(lines).size == lines.map(_.length).sum
    })
  }

  test("Area of a grid covers every cell") {
    val gen =
      for
        width <- Gen.choose(1, 20)
        height <- Gen.choose(1, 20)
        grid <- Gen.listOfN(height, Gen.listOfN(width, arbitrary[Int]))
      yield grid
    check(forAll(gen) { grid => Area(grid).forall(grid.isDefinedAt) && Area(grid).size == grid.map(_.size).sum })
  }
