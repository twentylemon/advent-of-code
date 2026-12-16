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
  * Each template also generates `XOps.scala`, the public face of `X[N]`:
  *   - the trait `XOps[N]` declares the template class's fields and its public methods that don't override, with
  *     the template's other parents, so code can call them on an `X[N]` whose `N` is abstract. The template
  *     extends `XOps[N]`, and so declares its public methods in the public types, such as `X[N]`;
  *   - the companion `object XOps` holds each copy's givens and extensions from the template's companion, so
  *     the copies themselves can be private.
  *
  * Templates can also mark code for some copies only, listing them by primitive:
  *   - a line ending in `// specialize override [Int]` gets `override` in the listed copies, for methods
  *     whose signature there matches an inherited one;
  *   - a comment block opened by `// specialize [Long]` and closed by `// specialize end` is uncommented in
  *     the listed copies and dropped from the others;
  *   - a line ending in `// specialize template` is in the template only, such as the conversion of the
  *     template's own class to its public type.
  */
object Specialize {
  private val variants = Seq("Int" -> "", "Long" -> "L")
  private val implicitImports = Set("scala.math.Integral.Implicits.*", "scala.math.Ordering.Implicits.*")
  private val header =
    (name: String) => s"// Generated from Generic$name.scala by project/Specialize.scala. Do not edit.\n"

  def generate(templates: Seq[File], outDir: File): Seq[File] = {
    val sources = templates.map(file => file.base.stripPrefix("Generic") -> IO.read(file))
    val names = sources.map(_._1).toSet
    val genericMethods = sources.flatMap { case (_, source) =>
      parse(source).collect {
        case method: Defn.Def if method.paramClauseGroups.headOption.exists(g => isN(g.tparamClause)) =>
          method.name.value
      }
    }.toSet
    val copies = for {
      (primitive, suffix) <- variants
      (name, template) <- sources
    } yield {
      val out = outDir / s"$primitive$name.scala"
      IO.write(
        out,
        header(name) + Variant(primitive, suffix, names, genericMethods).specialize(markers(template, primitive))
      )
      out
    }
    val ops = for ((name, template) <- sources) yield {
      val out = outDir / s"${name}Ops.scala"
      IO.write(out, header(name) + opsFile(name, template, names, genericMethods))
      out
    }
    copies ++ ops
  }

  private def parse(source: String): Source = dialects.Scala3(source).parse[Source].get

  private def isN(clause: Type.ParamClause): Boolean = clause.values match {
    case List(param) => param.name.value == "N"
    case _ => false
  }

  private def isN(clause: Type.ArgClause): Boolean = clause.values match {
    case List(name: Type.Name) => name.value == "N"
    case _ => false
  }

  private def text(tree: Tree, source: String): String = source.substring(tree.pos.start, tree.pos.end)

  private def isImplicitMember(stat: Stat): Boolean = stat match {
    case _: Defn.GivenAlias | _: Defn.ExtensionGroup => true
    case _ => false
  }

  private def isTemplateCompanion(obj: Defn.Object, names: Set[String]) =
    names.exists(name => obj.name.value == s"Generic$name")

  private val blockStart = """// specialize \[([^\]]*)\]""".r
  private val blockEnd = "// specialize end"
  private val overrideIn = """(.*\S) // specialize override \[([^\]]*)\]""".r
  private val templateOnly = " // specialize template"

  private def listed(primitives: String): Set[String] = primitives.split(",").map(_.trim).toSet

  /** Applies the per-copy markers, which are comments and so aren't in the parsed tree. */
  private def markers(template: String, primitive: String): String = {
    val (lines, _) = template.linesIterator.foldLeft((Vector.empty[String], Option.empty[Boolean])) {
      case ((lines, block), line) =>
        (line.trim, block) match {
          case (blockStart(primitives), _) => (lines, Some(listed(primitives)(primitive)))
          case (`blockEnd`, _) => (lines, None)
          case (_, Some(included)) => (if (included) lines :+ line.replaceFirst("// ", "") else lines, block)
          case _ if line.endsWith(templateOnly) => (lines, None)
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

  /** The `XOps` trait of a template's public signatures, and a companion of each copy's givens and extensions. */
  private def opsFile(name: String, template: String, names: Set[String], genericMethods: Set[String]): String = {
    val source = parse(template)
    val public = Variant("N", "", names, genericMethods)
    def publicText(tree: Tree) = public.specializeTree(tree, template)

    val pkg = source.collect { case p: Pkg => p.ref.syntax }.head
    val imports = source
      .collect { case p: Pkg => p.stats.collect { case imp: scala.meta.Import => text(imp, template) } }
      .flatten
      .filterNot(imp => implicitImports.exists(imp.endsWith))
      .distinct
    val cls = source.collect { case c: Defn.Class if c.name.value == s"Generic$name" => c }.head
    val parents = cls.templ.inits
      .map(init =>
        init.tpe match {
          case function: Type.Function => s"(${publicText(function)})"
          case tpe => publicText(tpe)
        }
      )
      .filterNot(_ == s"${name}Ops[N]") :+ "Product"
    val fields = cls.ctor.paramClauses.head.values.map(p => p.name.value -> publicText(p.decltpe.get))
    val fieldDecls = fields.map { case (field, tpe) => s"  def $field: $tpe" } ++
      fields.zipWithIndex.map { case ((_, tpe), i) => s"  def _${i + 1}: $tpe" }

    def isPublic(mods: List[Mod]) = !mods.exists {
      case _: Mod.Private | _: Mod.Protected | _: Mod.Override => true
      case _ => false
    }
    def clause(params: Term.ParamClause) = {
      val using = params.mod.map(_.syntax + " ").getOrElse("")
      params.values.map(p => s"${p.name.value}: ${publicText(p.decltpe.get)}").mkString(s"($using", ", ", ")")
    }
    val methodDecls = cls.templ.body.stats.collect {
      case method: Defn.Def if isPublic(method.mods) =>
        val annotations = method.mods.collect { case annot: Mod.Annot => s"  ${text(annot, template)}\n" }.mkString
        val group = method.paramClauseGroups.headOption
        val tparams = group.map(_.tparamClause).filter(_.values.nonEmpty).map(publicText).getOrElse("")
        val params = group.map(_.paramClauses.map(clause).mkString).getOrElse("")
        val result = method.decltpe.getOrElse(sys.error(s"Generic$name.${method.name.value} needs a result type"))
        val colon = if (method.name.value.last.isLetterOrDigit || method.name.value.last == '_') ":" else " :"
        s"$annotations  def ${method.name.value}$tparams$params$colon ${publicText(result)}"
    }

    val implicits = for {
      (primitive, suffix) <- variants
      specialized = markers(template, primitive)
      variant = Variant(primitive, suffix, names, genericMethods)
      obj <- parse(specialized).collect { case o: Defn.Object if isTemplateCompanion(o, names) => o }
      stat <- obj.templ.body.stats.filter(isImplicitMember)
    } yield stat match {
      case alias: Defn.GivenAlias =>
        val typeNames = alias.decltpe.collect { case t: Type.Name if t.value != "N" => t.value.stripPrefix("Generic") }
        val givenName = s"given_${typeNames.mkString("_")}_$primitive"
        "  " + variant.specializeTree(alias, specialized).replaceFirst("^given ", s"given $givenName: ")
      case group =>
        val renames = group.collect { case method: Defn.Def =>
          Patch(method.pos.start, method.pos.start, s"""@targetName("${method.name.value}_$primitive") """)
        }
        "  " + variant.specializeTree(group, specialized, renames)
    }

    val targetName = if (imports.exists(_.contains("targetName"))) Nil else Seq("import scala.annotation.targetName")
    val lines = Seq(s"package $pkg", "") ++ (imports ++ targetName) ++ Seq(
      "",
      s"/** The members of [[$name]] that are available for any `N`. */",
      s"trait ${name}Ops[N] extends ${parents.mkString(" with ")}:",
    ) ++ (fieldDecls ++ methodDecls) ++ Seq("", s"object ${name}Ops:") ++
      (if (implicits.isEmpty) Seq("  ()") else implicits)
    lines.mkString("", "\n", "\n")
  }

  private case class Patch(start: Int, end: Int, text: String)

  private case class Variant(primitive: String, suffix: String, names: Set[String], genericMethods: Set[String]) {
    def specialize(template: String): String = {
      val source = parse(template)
      apply(template, 0, template.length, patches(source, template) ++ docPatches(source))
        .replaceAll("\n{3,}", "\n\n")
    }

    /** The specialized text of one tree, with any extra patches inside it. */
    def specializeTree(tree: Tree, source: String, extra: Seq[Patch] = Nil): String =
      apply(source, tree.pos.start, tree.pos.end, patches(tree, source) ++ extra)

    private def apply(source: String, from: Int, until: Int, all: Seq[Patch]): String = {
      val sorted = all.sortBy(p => (p.start, p.end))
      sorted.zip(sorted.drop(1)).foreach { case (a, b) =>
        require(a.end <= b.start, s"overlapping patches $a and $b")
      }
      sorted
        .foldRight(source.substring(from, until))((patch, text) =>
          text.substring(0, patch.start - from) + patch.text + text.substring(patch.end - from)
        )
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

    private def dropLine(tree: Tree, text: String) = {
      val lineEnd = text.indexOf('\n', tree.pos.end)
      Patch(tree.pos.start, if (lineEnd < 0) tree.pos.end else lineEnd + 1, "")
    }

    private def patches(tree: Tree, text: String): Seq[Patch] = tree match {
      case imp: scala.meta.Import
          if imp.importers.forall(i => implicitImports(text.substring(i.pos.start, i.pos.end))) =>
        Seq(dropLine(imp, text))

      // a copy's givens and extensions are in the public `XOps` companion instead
      case obj: Defn.Object if isTemplateCompanion(obj, names) && primitive != "N" =>
        val (moved, kept) = obj.templ.body.stats.partition(isImplicitMember)
        moved.map(dropLine(_, text)) ++ patches(obj.name, text) ++ obj.templ.inits.flatMap(patches(_, text)) ++
          kept.flatMap(patches(_, text))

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
}
