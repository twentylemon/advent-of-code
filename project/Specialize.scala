import sbt.*

import scala.meta.*

/** Generates `Int` and `Long` copies of generic lib types. Each `GenericX.scala` template is written
  * against `[N: Integral]`; its copies `IntX.scala` and `LongX.scala` replace `N` with the primitive,
  * so their fields and arithmetic are primitive too.
  *
  * The templates are parsed with scalameta, and the copies are the template's text with patches at the
  * parsed positions, so comments and formatting are kept. Each copy:
  *   - drops `[N: Integral]` type parameter clauses, and the `Integral`/`Ordering` implicit imports;
  *   - replaces the type `N` with the primitive. A template type `GenericX[N]` in a type becomes the public
  *     `X[Int]` or `X[Long]`, and `GenericX` elsewhere (definitions, constructor calls) becomes `IntX` or `LongX`;
  *   - turns backtick literals into plain ones, and `fromInt(expr)` into `(expr)`;
  *   - drops `[N]` from calls to methods whose only type parameter was `N`.
  *
  * Templates can also mark lines for one copy only:
  *   - a line ending in `// specialize: override Int` gets `override` in the `Int` copy, for methods
  *     whose `Int` signature matches an inherited one;
  *   - a `// specialize: Long` comment block, closed by `// specialize: end`, is uncommented in the
  *     `Long` copy and dropped from the others.
  */
object Specialize {
  private val variants = Seq("Int" -> "", "Long" -> "L")
  private val implicitImports = Set("scala.math.Integral.Implicits.*", "scala.math.Ordering.Implicits.*")

  def generate(templates: Seq[File], outDir: File): Seq[File] = {
    val sources = templates.map(file => file.base.stripPrefix("Generic") -> IO.read(file))
    val names = sources.map(_._1).toSet
    val genericMethods = sources.flatMap { case (_, source) =>
      parse(source).collect {
        case method: Defn.Def if method.paramClauseGroups.headOption.exists(g => isN(g.tparamClause)) =>
          method.name.value
      }
    }.toSet
    for {
      (primitive, suffix) <- variants
      (name, template) <- sources
    } yield {
      val out = outDir / s"$primitive$name.scala"
      val variant = Variant(primitive, suffix, names, genericMethods)
      val body = variant.specialize(markers(template, primitive))
      IO.write(out, s"// Generated from Generic$name.scala by project/Specialize.scala. Do not edit.\n$body")
      out
    }
  }

  private def parse(source: String): Source = dialects.Scala3(source).parse[Source].get

  private def isN(clause: Type.ParamClause): Boolean = clause.values match {
    case List(param) => param.name.value == "N"
    case _ => false
  }

  private val overrideMarker = " // specialize: override Int"
  private val longStart = "// specialize: Long"
  private val blockEnd = "// specialize: end"

  /** Applies the per-copy markers, which are comments and so aren't in the parsed tree. */
  private def markers(template: String, primitive: String): String = {
    val (lines, _) = template.linesIterator.foldLeft((Vector.empty[String], false)) {
      case ((lines, inLong), line) =>
        val trimmed = line.trim
        if (trimmed == longStart) (lines, true)
        else if (trimmed == blockEnd) (lines, false)
        else if (inLong) {
          if (primitive == "Long") (lines :+ line.replaceFirst("// ", ""), true) else (lines, true)
        } else if (line.endsWith(overrideMarker)) {
          val stripped = line.stripSuffix(overrideMarker)
          val indent = stripped.takeWhile(_ == ' ')
          (lines :+ (if (primitive == "Int") s"${indent}override ${stripped.trim}" else stripped), false)
        } else (lines :+ line, false)
    }
    lines.mkString("", "\n", "\n")
  }

  private case class Patch(start: Int, end: Int, text: String)

  private case class Variant(primitive: String, suffix: String, names: Set[String], genericMethods: Set[String]) {
    def specialize(template: String): String = {
      val source = parse(template)
      val sorted = (patches(source, template) ++ docPatches(source)).sortBy(_.start)
      sorted.zip(sorted.drop(1)).foreach { case (a, b) =>
        require(a.end <= b.start, s"overlapping patches $a and $b")
      }
      sorted
        .foldRight(template)((patch, text) => text.substring(0, patch.start) + patch.text + text.substring(patch.end))
        .replaceAll("\n{3,}", "\n\n")
    }

    private def renamed(name: String) = names.find(name == "Generic" + _).map(primitive + _)

    private def methodName(fun: Term): Option[String] = fun match {
      case name: Term.Name => Some(name.value)
      case select: Term.Select => Some(select.name.value)
      case _ => None
    }

    private def replace(tree: Tree, text: String) = Patch(tree.pos.start, tree.pos.end, text)

    /** Drops `@tparam N` lines from scaladoc, which is in comment tokens rather than the tree. */
    private def docPatches(source: Source): Seq[Patch] =
      source.tokens.collect { case comment: Token.Comment => comment }.flatMap { comment =>
        val docLine = "\\n[ \\t]*\\* @tparam N\\b[^\\n]*".r
        docLine.findAllMatchIn(comment.text).map(m => Patch(comment.pos.start + m.start, comment.pos.start + m.end, ""))
      }

    private def patches(tree: Tree, text: String): Seq[Patch] = tree match {
      case imp: scala.meta.Import
          if imp.importers.forall(i => implicitImports(text.substring(i.pos.start, i.pos.end))) =>
        val lineEnd = text.indexOf('\n', imp.pos.end)
        Seq(Patch(imp.pos.start, if (lineEnd < 0) imp.pos.end else lineEnd + 1, ""))

      // `given [N: Integral]: T = ...` becomes `given T = ...`
      case alias: Defn.GivenAlias if alias.paramClauseGroup.exists(g => isN(g.tparamClause)) =>
        val clause = alias.paramClauseGroup.get.tparamClause
        Patch(clause.pos.start, alias.decltpe.pos.start, "") +:
          (patches(alias.decltpe, text) ++ patches(alias.body, text))

      case clause: Type.ParamClause if isN(clause) => Seq(replace(clause, ""))

      case apply: Term.Apply if apply.fun.syntax == "fromInt" || apply.fun.syntax == "fromInt[N]" =>
        apply.argClause.values match {
          case List(literal: Lit.Int) => Seq(replace(apply, literal.syntax + suffix))
          case List(arg) =>
            Patch(apply.pos.start, arg.pos.start, "(") +: Patch(arg.pos.end, apply.pos.end, ")") +: patches(arg, text)
          case _ => sys.error(s"fromInt with more than one argument: ${apply.syntax}")
        }

      // `GenericX[N](...)` constructs the copy itself
      case applyType: Term.ApplyType if methodName(applyType.fun).flatMap(renamed).isDefined =>
        Seq(replace(applyType, renamed(methodName(applyType.fun).get).get))

      case applyType: Term.ApplyType
          if isN(applyType.targClause) && methodName(applyType.fun).exists(genericMethods) =>
        replace(applyType.targClause, "") +: patches(applyType.fun, text)

      // in a type, a template type reads as the public match type, which reduces to this copy
      case applied: Type.Apply if renamed(applied.tpe.syntax).isDefined =>
        require(isN(applied.argClause), s"template type with arguments other than N: ${applied.syntax}")
        Seq(replace(applied, s"${applied.tpe.syntax.stripPrefix("Generic")}[$primitive]"))

      case name: Type.Name if name.value == "N" => Seq(replace(name, primitive))
      case name: Type.Name if renamed(name.value).isDefined => Seq(replace(name, renamed(name.value).get))
      case name: Term.Name if renamed(name.value).isDefined => Seq(replace(name, renamed(name.value).get))
      case name: Term.Name if name.value.matches("-?\\d+") => Seq(replace(name, name.value + suffix))

      case _ => tree.children.flatMap(patches(_, text))
    }
  }

  private def isN(clause: Type.ArgClause): Boolean = clause.values match {
    case List(name: Type.Name) => name.value == "N"
    case _ => false
  }
}
