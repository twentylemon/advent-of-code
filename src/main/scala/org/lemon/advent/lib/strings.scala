package org.lemon.advent.lib

import java.security.MessageDigest
import java.util.HexFormat

private val md5Digest = ThreadLocal.withInitial(() => MessageDigest.getInstance("MD5"))

extension (str: String)
  /** Prepends the string with the given character until it reaches the given length.
    *
    * @param len the desired length of the string
    * @param c the character to prepend
    * @return the string padded to the left with the given character
    */
  def padLeft(len: Int, c: Char): String = if len <= str.length then str else c.toString * (len - str.length) + str

  /** Splits the string by commas into a sequence of strings.
    *
    * @return the comma-separated values
    */
  def csv: Seq[String] = str.split(",").map(_.trim).filter(_.nonEmpty).toSeq

  /** Splits the string by whitespace into a sequence of strings.
    *
    * @return the whitespace-separated values
    */
  def wsv: Seq[String] = str.split("\\s+").map(_.trim).filter(_.nonEmpty).toSeq

  /** Splits the string by double newlines into a sequence of strings.
    *
    * @return the chunks of text separated by blank lines
    */
  def chunks: Seq[String] = str.split("\n\n").filter(_.trim.nonEmpty).toSeq

  /** Parses the string into a BigInt.
    *
    * @return the string as a BigInt
    */
  def toBigInt: BigInt = BigInt(str.trim)

  /** Hashes the string with MD5. Safe to call from parallel collections.
    *
    * @return the 16 byte MD5 digest of the string
    */
  def md5: IArray[Byte] = IArray.unsafeFromArray(md5Digest.get().digest(str.getBytes))

extension (bytes: IArray[Byte])
  /** @return the bytes as lowercase hex, two characters per byte */
  def hex: String = HexFormat.of().formatHex(bytes.asInstanceOf[Array[Byte]])
