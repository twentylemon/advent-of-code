import sbt.*

import scala.meta.*

/** Generates primitive copies of generic lib types. A template is a class `GenericX` whose type parameter, `N`
  * below, lists the primitives to copy it to, as in `case class GenericPoint[@specialize(Int, Long) N: Integral]`.
  * Its copies `IntX` and `LongX` replace `N` with the primitive, so their fields and arithmetic are primitive too.
  * Each copy:
  *   - drops the type parameter clauses that declare only `N`, such as `[N: Integral]` on the class and `[N]` on
  *     the companion's methods, and the `scala.math` type classes' `Implicits` imports;
  *   - replaces the type `N` with the primitive. A template type `GenericX[N]` in a type becomes the public
  *     `X[Int]` or `X[Long]`, and `GenericX` elsewhere (definitions, constructor calls) becomes `IntX` or `LongX`;
  *   - turns backtick literals into plain ones, and `fromInt(expr)` into `(expr)`;
  *   - drops `[N]` from calls to methods whose only type parameter was `N`;
  *   - keeps only the class's doc, without `@tparam N`, since `XOps` carries the methods' docs. Other comments
  *     stay as written, and so do docs in a `// specialize: [..]` block, for members only those copies have.
  *
  * Each template also generates `XOps.scala`, the public face of `X[N]`:
  *   - the trait `XOps[N]` declares the template class's fields and its public methods that don't override, with
  *     their docs and the template's other parents, so code can call them on an `X[N]` whose `N` is abstract. The
  *     template extends `XOps[N]`, so its public methods' signatures and docs use the public types, such as `X[N]`;
  *   - the companion `object XOps` holds each copy's givens and extensions from the template's companion, so
  *     the copies themselves can be private.
  *
  * Templates can also mark code for some copies only, listing them by primitive:
  *   - a line ending in `// specialize: override [Int]` gets `override` in the listed copies, for methods
  *     whose signature there matches an inherited one;
  *   - a comment block opened by `// specialize: [Long]` and closed by `// specialize: end` is uncommented in
  *     the listed copies and dropped from the others;
  *   - a line ending in `// specialize: template` is in the template only, such as the conversion of the
  *     template's own class to its public type.
  */
object Specialize {
  private val suffixes = Map("Int" -> "", "Long" -> "L")
  private val typeClassOps = """import scala\.math\.\w+\.Implicits\.\*""".r
  private val header = (file: String) => s"// Generated from $file by project/Specialize.scala. Do not edit.\n"

  /** The class `Generic<name>` in `file`, whose type parameter `param` is `@specialize(primitives)`. Its copies go in
    * `dir`, the file's directory relative to the source root.
    */
  private case class Template(
      file: String,
      dir: String,
      source: String,
      name: String,
      param: String,
      primitives: Seq[String]
  )

  /** Writes each template's copies to `outDir`, at the template's path relative to `sourceRoot`. */
  def generate(sourceRoot: File, sources: Seq[File], outDir: File): Seq[File] = {
    val templates = sources.flatMap(template(sourceRoot, _))
    val genericMethods = templates.flatMap { template =>
      parse(template.source).collect {
        case method: Defn.Def
            if method.paramClauseGroups.headOption.exists(g => declaresOnly(g.tparamClause, template.param)) =>
          method.name.value
      }
    }.toSet
    val copies = for {
      template <- templates
      primitive <- template.primitives
    } yield {
      val out = outDir / template.dir / s"$primitive${template.name}.scala"
      val variant = Variant(template, primitive, templates, genericMethods)
      IO.write(out, header(template.file) + variant.specialize(markers(withoutMemberDocs(template), primitive)))
      out
    }
    val ops = for (template <- templates) yield {
      val out = outDir / template.dir / s"${template.name}Ops.scala"
      IO.write(out, header(template.file) + opsFile(template, templates, genericMethods))
      out
    }
    copies ++ ops
  }

  private def template(sourceRoot: File, file: File): Option[Template] = {
    val source = IO.read(file)
    def copiesFor(param: Type.Param) = param.mods.collectFirst {
      case Mod.Annot(init) if init.tpe.syntax == "specialize" => init.argClauses.flatMap(_.values).map(_.syntax)
    }
    val found =
      if (!source.contains("@specialize")) Nil
      else
        parse(source).collect { case cls: Defn.Class =>
          cls.tparamClause.values.flatMap(param => copiesFor(param).map((cls.name.value, param.name.value, _)))
        }.flatten
    found match {
      case Nil => None
      case List((cls, param, primitives)) =>
        require(cls.startsWith("Generic"), s"${file.name}: a @specialize class's name starts with Generic, not $cls")
        primitives.foreach(p => require(suffixes.contains(p), s"${file.name}: can't specialize for $p"))
        val dir = IO
          .relativize(sourceRoot, file.getParentFile)
          .getOrElse(sys.error(s"$file isn't under $sourceRoot"))
        Some(Template(file.name, dir, source, cls.stripPrefix("Generic"), param, primitives))
      case _ => sys.error(s"${file.name}: more than one @specialize type parameter")
    }
  }

  private def parse(source: String): Source = dialects.Scala3(source).parse[Source].get

  private def declaresOnly(clause: Type.ParamClause, param: String): Boolean = clause.values match {
    case List(tparam) => tparam.name.value == param
    case _ => false
  }

  private def isOnly(clause: Type.ArgClause, param: String): Boolean = clause.values match {
    case List(name: Type.Name) => name.value == param
    case _ => false
  }

  private def text(tree: Tree, source: String): String = source.substring(tree.pos.start, tree.pos.end)

  private def docComments(source: Source): Seq[Token.Comment] =
    source.tokens.collect { case comment: Token.Comment if comment.text.startsWith("/**") => comment }

  /** The doc comment directly before `tree`, if it has one. */
  private def docOf(tree: Tree, docs: Seq[Token.Comment], code: String): Option[Token.Comment] =
    docs.find(doc => doc.pos.end <= tree.pos.start && code.substring(doc.pos.end, tree.pos.start).trim.isEmpty)

  /** The template with only its class's doc, for the copies: `XOps` carries the methods' docs. */
  private def withoutMemberDocs(template: Template): Template = {
    val code = template.source
    val source = parse(code)
    val docs = docComments(source)
    val cls = source.collect { case c: Defn.Class if c.name.value == s"Generic${template.name}" => c }.head
    val classDoc = docOf(cls, docs, code).map(_.pos.start)
    val removed = docs.filterNot(doc => classDoc.contains(doc.pos.start)).map { doc =>
      val lineStart = code.lastIndexOf('\n', doc.pos.start - 1) + 1
      val lineEnd = code.indexOf('\n', doc.pos.end) + 1
      val ownLine = code.substring(lineStart, doc.pos.start).trim.isEmpty &&
        lineEnd > 0 && code.substring(doc.pos.end, lineEnd).trim.isEmpty
      if (ownLine) (lineStart, lineEnd) else (doc.pos.start, doc.pos.end)
    }
    template.copy(source = removed.foldRight(code) { case ((start, end), text) =>
      text.substring(0, start) + text.substring(end)
    })
  }

  private def isTypeClassOps(imp: String): Boolean = typeClassOps.pattern.matcher(imp).matches()

  private def isImplicitMember(stat: Stat): Boolean = stat match {
    case _: Defn.GivenAlias | _: Defn.ExtensionGroup => true
    case _ => false
  }

  private def isTemplateCompanion(obj: Defn.Object, template: Template) = obj.name.value == s"Generic${template.name}"

  private val blockStart = """// specialize: \[([^\]]*)\]""".r
  private val blockEnd = "// specialize: end"
  private val overrideIn = """(.*\S) // specialize: override \[([^\]]*)\]""".r
  private val templateOnly = " // specialize: template"

  /** Applies the per-copy markers, which are comments and so aren't in the parsed tree. */
  private def markers(template: Template, primitive: String): String = {
    def listed(primitives: String) = {
      val copies = primitives.split(",").map(_.trim).toSet
      require(
        copies.subsetOf(template.primitives.toSet),
        s"${template.file}: `specialize: [$primitives]` lists a type with no copy"
      )
      copies
    }
    val (lines, _) = template.source.linesIterator.foldLeft((Vector.empty[String], Option.empty[Boolean])) {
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
  private def opsFile(template: Template, templates: Seq[Template], genericMethods: Set[String]): String = {
    val Template(_, _, code, name, param, primitives) = template
    val source = parse(code)
    val public = Variant(template, param, templates, genericMethods)
    def publicText(tree: Tree) = public.specializeTree(tree, code)

    val pkg = source.collect { case p: Pkg => p.ref.syntax }.head
    val imports = source
      .collect { case p: Pkg => p.body.stats.collect { case imp: scala.meta.Import => text(imp, code) } }
      .flatten
      .filterNot(isTypeClassOps)
      .distinct
    val cls = source.collect { case c: Defn.Class if c.name.value == s"Generic$name" => c }.head
    val parents = cls.templ.inits
      .map(init =>
        init.tpe match {
          case function: Type.Function => s"(${publicText(function)})"
          case tpe => publicText(tpe)
        }
      )
      .filterNot(_ == s"${name}Ops[$param]") :+ "Product"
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
    val docs = docComments(source)
    val methodDecls = cls.templ.body.stats.collect {
      case method: Defn.Def if isPublic(method.mods) =>
        val doc = docOf(method, docs, code).map(doc => s"  ${doc.text}\n").getOrElse("")
        val annotations = method.mods.collect { case annot: Mod.Annot => s"  ${text(annot, code)}\n" }.mkString
        val group = method.paramClauseGroups.headOption
        val tparams = group.map(_.tparamClause).filter(_.values.nonEmpty).map(publicText).getOrElse("")
        val params = group.map(_.paramClauses.map(clause).mkString).getOrElse("")
        val result = method.decltpe.getOrElse(sys.error(s"Generic$name.${method.name.value} needs a result type"))
        val colon = if (method.name.value.last.isLetterOrDigit || method.name.value.last == '_') ":" else " :"
        s"$doc$annotations  def ${method.name.value}$tparams$params$colon ${publicText(result)}"
    }

    val implicits = for {
      primitive <- primitives
      specialized = markers(template, primitive)
      variant = Variant(template, primitive, templates, genericMethods)
      obj <- parse(specialized).collect { case o: Defn.Object if isTemplateCompanion(o, template) => o }
      stat <- obj.templ.body.stats.filter(isImplicitMember)
    } yield stat match {
      case alias: Defn.GivenAlias =>
        val typeNames =
          alias.decltpe.collect { case t: Type.Name if t.value != param => t.value.stripPrefix("Generic") }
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
      s"/** The members of [[$name]] that are available for any `$param`. */",
      s"trait ${name}Ops[$param] extends ${parents.mkString(" with ")}:",
    ) ++ (fieldDecls ++ methodDecls) ++
      (if (implicits.isEmpty) Nil else Seq("", s"object ${name}Ops:") ++ implicits)
    lines.mkString("", "\n", "\n")
  }

  private case class Patch(start: Int, end: Int, text: String)

  /** The copy of `template` for `primitive`, or with `primitive` as the template's own parameter, its public face. */
  private case class Variant(
      template: Template,
      primitive: String,
      templates: Seq[Template],
      genericMethods: Set[String]
  ) {
    private val param = template.param
    private val suffix = suffixes.getOrElse(primitive, "")
    private val isCopy = primitive != param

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

    private def templateNamed(name: String) = templates.find(name == "Generic" + _.name)

    private def renamed(name: String) = templateNamed(name).map { named =>
      require(
        named.primitives.contains(primitive),
        s"${template.file} uses Generic${named.name}, which has no $primitive copy"
      )
      primitive + named.name
    }

    private def methodName(fun: Term): Option[String] = fun match {
      case name: Term.Name => Some(name.value)
      case select: Term.Select => Some(select.name.value)
      case _ => None
    }

    private def replace(tree: Tree, text: String) = Patch(tree.pos.start, tree.pos.end, text)

    /** Drops `@tparam N` lines from scaladoc, which is in comment tokens rather than the tree. */
    private def docPatches(source: Source): Seq[Patch] =
      source.tokens.collect { case comment: Token.Comment => comment }.flatMap { comment =>
        val docLine = s"\\n[ \\t]*\\* @tparam $param\\b[^\\n]*".r
        docLine.findAllMatchIn(comment.text).map(m => Patch(comment.pos.start + m.start, comment.pos.start + m.end, ""))
      }

    private def dropLine(tree: Tree, text: String) = {
      val lineEnd = text.indexOf('\n', tree.pos.end)
      Patch(tree.pos.start, if (lineEnd < 0) tree.pos.end else lineEnd + 1, "")
    }

    private def patches(tree: Tree, text: String): Seq[Patch] = tree match {
      case imp: scala.meta.Import if isTypeClassOps(text.substring(imp.pos.start, imp.pos.end)) =>
        Seq(dropLine(imp, text))

      // a copy's givens and extensions are in the public `XOps` companion instead
      case obj: Defn.Object if isTemplateCompanion(obj, template) && isCopy =>
        val (moved, kept) = obj.templ.body.stats.partition(isImplicitMember)
        moved.map(dropLine(_, text)) ++ patches(obj.name, text) ++ obj.templ.inits.flatMap(patches(_, text)) ++
          kept.flatMap(patches(_, text))

      // `given [N: Integral]: T = ...` becomes `given T = ...`
      case alias: Defn.GivenAlias
          if alias.paramClauseGroups.headOption.exists(g => declaresOnly(g.tparamClause, param)) =>
        val clause = alias.paramClauseGroups.head.tparamClause
        Patch(clause.pos.start, alias.decltpe.pos.start, "") +:
          (patches(alias.decltpe, text) ++ patches(alias.body, text))

      case clause: Type.ParamClause if declaresOnly(clause, param) => Seq(replace(clause, ""))

      case apply: Term.Apply if apply.fun.syntax == "fromInt" || apply.fun.syntax == s"fromInt[$param]" =>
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
          if isOnly(applyType.targClause, param) && methodName(applyType.fun).exists(genericMethods) =>
        replace(applyType.targClause, "") +: patches(applyType.fun, text)

      // in a type, a template type reads as the public match type, which reduces to this copy
      case applied: Type.Apply if templateNamed(applied.tpe.syntax).isDefined =>
        require(isOnly(applied.argClause, param), s"template type with arguments other than $param: ${applied.syntax}")
        Seq(replace(applied, s"${applied.tpe.syntax.stripPrefix("Generic")}[$primitive]"))

      case name: Type.Name if name.value == param => Seq(replace(name, primitive))
      case name: Type.Name if renamed(name.value).isDefined => Seq(replace(name, renamed(name.value).get))
      case name: Term.Name if renamed(name.value).isDefined => Seq(replace(name, renamed(name.value).get))
      case name: Term.Name if name.value.matches("-?\\d+") => Seq(replace(name, name.value + suffix))

      case _ => tree.children.flatMap(patches(_, text))
    }
  }
}
