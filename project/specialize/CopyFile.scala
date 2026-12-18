package specialize

import scala.meta.{Template as _, *}

/** A template's copy for one primitive, `IntX.scala`: the template's class and companion, rewritten for the primitive
  * by [[Rewriter]], with the file's imports. It leaves out:
  *   - the file's other code, so a template can share its file with other code;
  *   - the `scala.math` type classes' `Implicits` imports;
  *   - the companion's givens and extensions, which [[Ops]] puts in the public `XOps` companion instead, so the copy
  *     itself can be private;
  *   - the template's comments, since the copy is private and the public types carry the docs.
  */
class CopyFile(templates: Templates, copy: Copy):
  private val source = withoutComments(copy.source)
  private val rewriter = Rewriter(templates, copy.template, Some(copy.primitive))

  def code: String =
    val patches = parse(source).stats.flatMap {
      case pkg: Pkg => kept(pkg)
      case stat => rewriter.patches(stat, source)
    }
    applyPatches(source, 0, source.length, patches).replaceAll("\n{3,}", "\n\n")

  private def kept(pkg: Pkg): Seq[Patch] =
    val stats = pkg.body.stats
    stats.zip(pkg.ref :: stats).flatMap {
      case (imp: Import, _) if isTypeClassOps(text(imp, source)) => Seq(dropLine(imp))
      case (imp: Import, _) => rewriter.patches(imp, source)
      case (companion: Defn.Object, _) if copy.template.isPart(companion) => withoutImplicits(companion)
      case (stat, _) if copy.template.isPart(stat) => rewriter.patches(stat, source)
      case (stat, previous) => Seq(Patch(source.indexOf('\n', previous.pos.end) + 1, stat.pos.end, ""))
    }

  private def withoutImplicits(companion: Defn.Object): Seq[Patch] =
    val (moved, kept) = companion.templ.body.stats.partition(isImplicit)
    moved.map(dropLine) ++ rewriter.patches(companion.name, source) ++
      companion.templ.inits.flatMap(rewriter.patches(_, source)) ++ kept.flatMap(rewriter.patches(_, source))

  private def dropLine(tree: Tree) =
    val lineEnd = source.indexOf('\n', tree.pos.end)
    Patch(tree.pos.start, if lineEnd < 0 then tree.pos.end else lineEnd + 1, "")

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
    applyPatches(code, 0, code.length, patches)
