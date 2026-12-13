package org.lemon.advent

import java.nio.file.*
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*
import scala.util.{Random, Using}

/** Draws the README's tree of years, one SVG per row so each year can link to its solutions.
  *
  * Run with `sbt "runMain org.lemon.advent.tree"` for a random tree, or `runMain org.lemon.advent.tree 4`
  * to redraw the tree for seed 4. Prints the tree and its seed.
  */
@main
def tree(seed: Long*) =
  val chosen = seed.headOption.getOrElse(Random.nextLong())
  val rng = Random(chosen)
  def pick(chars: String) = chars(rng.nextInt(chars.length))

  def spots(width: Int) =
    @tailrec
    def loop(col: Int, picked: Set[Int]): Set[Int] =
      if col < 0 then picked
      else if rng.nextDouble() < 0.45 then loop(col - 3, picked + col)
      else loop(col - 1, picked)
    loop(width - 2, Set.empty)

  def side(width: Int, spots: Set[Int]) =
    (0 until width).map(col => if spots(col) then pick("oO@*") else pick("><")).mkString

  val solutions = "src/main/scala/org/lemon/advent"
  val years = Using.resource(Files.list(Paths.get(solutions)))(
    _.iterator.asScala.map(_.getFileName.toString).filter(_.startsWith("year")).map(_.drop(4).toInt).toSeq
  ).sorted.reverse

  val top = Seq("*", "><", ">><<")
  val branches = years.zipWithIndex.map((year, i) =>
    val left = spots(i)
    val right = spots(i).map(i - 1 - _)
    s">${side(i, left)}$year${side(i, right)}<"
  )
  val trunk = Seq("||")

  val (cellWidth, lineHeight, pad, radius) = (13, 28, 14, 10)
  val cols = 2 * years.size + 6
  val width = cols * cellWidth + 2 * pad
  val colours = Map(
    '>' -> "#2ea043",
    '<' -> "#2ea043",
    '|' -> "#8b6b4a",
    'o' -> "#ff9f1c",
    'O' -> "#3b9eff",
    '@' -> "#ff4d4d",
    '*' -> "#ffd84d",
  ).withDefaultValue("#f0f6fc")
  val ornaments = "oO@*"

  def svg(lines: Seq[String], first: Boolean, last: Boolean) =
    val (above, below) = (if first then pad else 0, if last then pad else 0)
    val (topRadius, bottomRadius) = (if first then radius else 0, if last then radius else 0)
    val height = above + lines.size * lineHeight + below
    val glyphs =
      for
        (line, row) <- lines.zipWithIndex
        (ch, col) <- line.zipWithIndex
      yield
        val x = pad + ((cols - line.length) / 2.0 + col + 0.5) * cellWidth
        val y = above + (row + 0.5) * lineHeight
        val bold = if ch.isDigit || ornaments.contains(ch) then """font-weight="bold"""" else ""
        val glow = if ornaments.contains(ch) then """filter="url(#glow)"""" else ""
        val text = ch match
          case '<' => "&lt;"
          case '>' => "&gt;"
          case _ => ch.toString
        s"""<text x="$x" y="$y" fill="${colours(ch)}" $bold $glow>$text</text>"""

    s"""|<svg xmlns="http://www.w3.org/2000/svg" width="$width" height="$height" viewBox="0 0 $width $height">
        |<defs><filter id="glow" x="-1" y="-1" width="3" height="3"><feGaussianBlur stdDeviation="2.2" result="b"/><feMerge><feMergeNode in="b"/><feMergeNode in="SourceGraphic"/></feMerge></filter></defs>
        |<path fill="#10172a" d="M0,$topRadius Q0,0 $topRadius,0 H${width - topRadius} Q$width,0 $width,$topRadius V${height - bottomRadius} Q$width,$height ${width - bottomRadius},$height H$bottomRadius Q0,$height 0,${height - bottomRadius} Z"/>
        |<g font-family="ui-monospace, SFMono-Regular, Menlo, Consolas, monospace" font-size="20" text-anchor="middle" dominant-baseline="central">
        |${glyphs.mkString("\n")}
        |</g></svg>
        |""".stripMargin

  val dir = Files.createDirectories(Paths.get(".github/tree"))
  Files.writeString(dir.resolve("top.svg"), svg(top, first = true, last = false))
  years.zip(branches).foreach((year, branch) =>
    Files.writeString(dir.resolve(s"$year.svg"), svg(Seq(branch), first = false, last = false))
  )
  Files.writeString(dir.resolve("trunk.svg"), svg(trunk, first = false, last = true))

  def img(name: String, alt: String) = s"""<img src=".github/tree/$name.svg" alt="$alt" align="top">"""
  val links = years.map(year => s"""<a href="$solutions/year$year/">${img(s"$year", s"$year")}</a>""")
  val block = (img("top", "*") +: links :+ img("trunk", "||")).mkString("<p align=\"center\">\n", "<br>\n", "\n</p>")

  val readme = Paths.get("README.md")
  val text = Files.readString(readme)
  val start = text.indexOf("<p align=\"center\">")
  require(start >= 0, "README.md has no tree to replace")
  val end = text.indexOf("</p>", start) + "</p>".length
  Files.writeString(readme, text.take(start) + block + text.drop(end))

  println(s"seed $chosen")
  (top ++ branches ++ trunk).foreach(line => println(" " * ((cols - line.length) / 2) + line))
