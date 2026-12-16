import sbt.*

import scala.meta.*

/** Generates `Int` and `Long` copies of generic lib types. Each `GenericX.scala` under `lib` is a template
  * written against `[N: Integral]`; its copies `IntX.scala` and `LongX.scala` replace `N` with the primitive,
  * so their fields and arithmetic are primitive too. Each copy:
  *   - drops `[N: Integral]` type parameter clauses, and the `Integral`/`Ordering` implicit imports;
  *   - replaces the type `N` with the primitive. A template type `GenericX[N]` in a type becomes the public
  *     `X[Int]` or `X[Long]`, and `GenericX` elsewhere (definitions, constructor calls) becomes `IntX` or `LongX`;
  *   - turns backtick literals into plain ones, and `fromInt(expr)` into `(expr)`;
  *   - drops `[N]` from calls to methods whose only type parameter was `N`;
  *   - keeps comments as written, apart from dropping `@tparam N`, so docs should name the public types.
  *
  * Templates can also mark code for some copies only, listing them by primitive:
  *   - a line ending in `// specialize override [Int]` gets `override` in the listed copies, for methods
  *     whose signature there matches an inherited one;
  *   - a comment block opened by `// specialize [Long]` and closed by `// specialize end` is uncommented in
  *     the listed copies and dropped from the others.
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

  private val blockStart = """// specialize \[([^\]]*)\]""".r
  private val blockEnd = "// specialize end"
  private val overrideIn = """(.*\S) // specialize override \[([^\]]*)\]""".r

  private def listed(primitives: String): Set[String] = primitives.split(",").map(_.trim).toSet

  /** Applies the per-copy markers, which are comments and so aren't in the parsed tree. */
  private def markers(template: String, primitive: String): String = {
    val (lines, _) = template.linesIterator.foldLeft((Vector.empty[String], Option.empty[Boolean])) {
      case ((lines, block), line) =>
        (line.trim, block) match {
          case (blockStart(primitives), _) => (lines, Some(listed(primitives)(primitive)))
          case (`blockEnd`, _) => (lines, None)
          case (_, Some(included)) => (if (included) lines :+ line.replaceFirst("// ", "") else lines, block)
          case _ =>
            line match {
              case overrideIn(code, primitives) =>
                val indent = code.takeWhile(_ == ' ')
                (lines :+ (if (listed(primitives)(primitive)) s"${indent}override ${code.trim}" else code), None)
              case _ => (lines :+ line, None)
            }
        }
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
      case alias: Defn.GivenAlias if alias.paramClauseGroups.headOption.exists(g => isN(g.tparamClause)) =>
        val clause = alias.paramClauseGroups.head.tparamClause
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
