package org.lemon.advent.lib

import org.lemon.advent.*

import org.scalacheck.*
import org.scalacheck.Arbitrary.*
import org.scalacheck.Prop.*

import java.util.HexFormat
import scala.collection.parallel.CollectionConverters.*

class StringsTest extends UnitTest:

  val whitespace = Gen.stringOf(Gen.oneOf(' ', '\t', '\r', '\n'))
  val csvField = Gen.asciiPrintableStr.map(_.filterNot(_ == ',').trim).suchThat(_.nonEmpty)
  val csvFields = Gen.nonEmptyListOf(csvField)
  val wsvTokens = Gen.nonEmptyListOf(Gen.asciiPrintableStr.map(_.filterNot(_.isWhitespace)).suchThat(_.nonEmpty))
  val chunkLine = Gen.asciiPrintableStr.suchThat(_.trim.nonEmpty)
  val chunkTexts = Gen.nonEmptyListOf(Gen.nonEmptyListOf(chunkLine).map(_.mkString("\n")))

  test("padLeft leaves a string at least len long unchanged") {
    val gen =
      for
        str <- arbitrary[String]
        len <- Gen.chooseNum(Int.MinValue, str.length)
      yield (str, len)
    check(forAllNoShrink(gen, arbitrary[Char]) { case ((str, len), c) => str.padLeft(len, c) == str })
  }

  test("padLeft matches padTo on the reversed string") {
    val gen =
      for
        str <- arbitrary[String]
        pad <- Gen.sized(n => Gen.choose(0, n))
      yield (str, str.length + pad)
    check(forAll(gen, arbitrary[Char]) { case ((str, len), c) =>
      str.padLeft(len, c) == str.reverse.padTo(len, c).reverse
    })
  }

  test("csv splits on commas and trims the values") {
    check(forAll(csvFields, whitespace, whitespace) { (xs, pre, post) => xs.mkString(s"$pre,$post").csv == xs })
  }

  test("csv drops empty and blank values") {
    val parts = Gen.listOf(Gen.either(whitespace, csvField))
    check(forAll(parts)(parts => parts.map(_.merge).mkString(",").csv == parts.collect { case Right(x) => x }))
  }

  test("csv handles empty string") {
    "".csv shouldBe empty
  }

  test("wsv splits on any run of whitespace") {
    check(forAll(wsvTokens, whitespace.suchThat(_.nonEmpty)) { (xs, ws) => xs.mkString(ws).wsv == xs })
  }

  test("wsv handles empty string") {
    "".wsv shouldBe empty
  }

  test("chunks splits basic double-newline-separated string") {
    check(forAll(chunkTexts)(xs => xs.mkString("\n\n").chunks == xs))
  }

  test("chunks handles multiple blank lines") {
    // multiple consecutive newlines should produce the same chunks when trimmed
    given Arbitrary[Int] = Arbitrary(Gen.choose(3, 10))
    check(forAll(chunkTexts, arbitrary[Int]) { (xs, gap) =>
      xs.mkString("\n\n").chunks.map(_.trim) == xs.mkString("\n" * gap).chunks.map(_.trim)
    })
  }

  test("chunks handles empty string") {
    "".chunks shouldBe empty
  }

  test("toBigInt works with + prefix") {
    check((n: BigInt) => ("+" + n.abs.toString).toBigInt == n.abs)
  }

  test("toBigInt works with - prefix") {
    check((n: BigInt) => ("-" + n.abs.toString).toBigInt == -n.abs)
  }

  test("toBigInt round trips with surrounding whitespace") {
    check(forAll(arbitrary[BigInt], whitespace, whitespace) { (n, pre, post) => s"$pre$n$post".toBigInt == n })
  }

  for
    (input, expected) <- Seq(
      "" -> "d41d8cd98f00b204e9800998ecf8427e",
      "a" -> "0cc175b9c0f1b6a831c399e269772661",
      "abc" -> "900150983cd24fb0d6963f7d28e17f72",
      "message digest" -> "f96b697d7cb7938d525a2f31aaf161d0",
      "abcdefghijklmnopqrstuvwxyz" -> "c3fcd3d76192e4007dfb496cca67e13b",
      "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789" -> "d174ab98d277d9f5a5611c2c9f419d9f",
      "1234567890" * 8 -> "57edf4a22be3c955ac49da2e2107b67a",
    )
  do
    test(s"md5 of \"$input\" matches RFC 1321") {
      input.md5.hex shouldBe expected
    }

  test("md5 is 16 bytes") {
    check((str: String) => str.md5.length == 16)
  }

  test("hex round trips through HexFormat") {
    check((bytes: IArray[Byte]) => HexFormat.of().parseHex(bytes.hex).sameElements(bytes))
  }

  test("hex is two lowercase hex digits per byte") {
    check((bytes: IArray[Byte]) =>
      val hex = bytes.hex
      hex.length == 2 * bytes.size && hex.forall(c => c.isDigit || ('a' to 'f').contains(c))
    )
  }

  test("md5 agrees across threads") {
    check((strs: Vector[String]) => strs.par.map(_.md5.hex).seq == strs.map(_.md5.hex))
  }
