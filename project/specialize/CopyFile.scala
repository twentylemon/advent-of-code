package specialize

import scala.meta.*

/** A template's copy for one primitive, `IntX.scala`: the template's class and companion, rewritten for the primitive
  * by [[Rewriter]], with the file's imports. It leaves out:
  *   - the file's other code, so a template can share its file with other code;
  *   - the `scala.math` type classes' `Implicits` imports;
  *   - the companion's givens that don't bound `N`, which have nothing to specialize, so [[Ops]] writes them once;
  *   - the template's comments, since the copy is private and the public types carry the docs.
  */
class CopyFile(templates: Templates, copy: PrimitiveCopy):
  private val source = withoutComments(copy.source)
  private val rewriter = Rewriter(templates, copy.template, Some(copy.primitive))

  /** {{{
    * package org.lemon.advent.lib.geometry
    *
    * import org.lemon.advent.lib.*
    *
    * private object IntPoint:
    *   def origin: Point[Int] = IntPoint(0, 0)
    *   ...
    *
    * private case class IntPoint(x: Int, y: Int) extends PointOps[Int]:
    *   def +(rhs: Point[Int]): Point[Int] = Point(x + rhs.x, y + rhs.y)
    *   ...
    * }}}
    */
  def code: String =
    val patches = parse(source).stats.flatMap {
      case pkg: Pkg => kept(pkg)
      case stat => rewriter.patches(stat)
    }
    tidy(patched(source, patches))

  private def kept(pkg: Pkg): Seq[Patch] = pkg.body.stats.flatMap {
    case imp: Import if isTypeClassOps(imp.pos.text) => Seq(dropLines(imp))
    case imp: Import => rewriter.patches(imp)
    case companion: Defn.Object if copy.template.isPart(companion) => withoutUnbounded(companion)
    case stat if copy.template.isPart(stat) => rewriter.patches(stat)
    case stat => Seq(dropLines(stat))
  }

  private def withoutUnbounded(companion: Defn.Object): Seq[Patch] =
    val (unbounded, rest) = companion.templ.body.stats.partition(stat => isImplicit(stat) && boundOf(stat).isEmpty)
    unbounded.map(dropLines) ++ rewriter.patches(companion.name) ++
      companion.templ.inits.flatMap(rewriter.patches) ++ rest.flatMap(rewriter.patches)

  private def dropLines(tree: Tree) =
    val lineStart = source.lastIndexOf('\n', tree.pos.start - 1) + 1
    val lineEnd = source.indexOf('\n', tree.pos.end)
    Patch(lineStart, if lineEnd < 0 then source.length else lineEnd + 1, "")

  /** `code` without the blank lines that dropping code leaves behind: one after another, or at the start of a block. */
  private def tidy(code: String): String =
    val lines = code.replaceAll("\n{3,}", "\n\n").split('\n').toSeq
    def indent(line: String) = line.indexWhere(_ != ' ')
    def opensBlock(i: Int) = i > 0 && lines(i).isEmpty && indent(lines(i + 1)) > indent(lines(i - 1))
    lines.indices.filterNot(opensBlock).map(lines).mkString("", "\n", "\n")

  /** `code` without its comments. A comment on its own line goes with its line, and one after code goes with the
    * spaces before it.
    */
  private def withoutComments(code: String): String =
    val patches = parse(code).tokens.collect { case comment: Token.Comment =>
      val lineStart = code.lastIndexOf('\n', comment.pos.start - 1) + 1
      val lineEnd = code.indexOf('\n', comment.pos.end) + 1
      val before = code.substring(lineStart, comment.pos.start)
      if before.isBlank && lineEnd > 0 && code.substring(comment.pos.end, lineEnd).isBlank then
        Patch(lineStart, lineEnd, "")
      else Patch(comment.pos.start - (before.length - before.stripTrailing.length), comment.pos.end, "")
    }
    patched(code, patches)
