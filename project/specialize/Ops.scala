package specialize

import scala.meta.*

/** The trait `XOps[N]` and its companion, in `X.scala`:
  *   - the trait declares the template class's public fields and methods that don't override, with their docs and
  *     the template's other parents, so code can call them on an `X[N]` whose `N` is abstract. The template extends
  *     `XOps[N]`, so its public methods' signatures and docs use the public types, such as `X[N]`. It also overrides
  *     the parents' methods that return one of those in the template, such as `Interval`'s `tail`;
  *   - the companion converts the template to its public type, for the template's own code, and offers the givens and
  *     extensions of the template's companion for any `N`. The ones that bound `N` [[Dispatch]] to the copies'.
  */
class Ops(templates: Templates, template: GenericTemplate):
  import template.{name, param}

  /** {{{
    * ${members-doc}
    * trait PointOps[N] extends Product:
    *   def x: N
    *   ...
    *
    * object PointOps:
    *   private[geometry] given [N]: Conversion[GenericPoint[N], Point[N]] = _.asInstanceOf[Point[N]]
    *   ...
    *   inline given [N: Integral, A <: PointOps[N]](using A =:= Point[N]): Ordering[A] =
    *     ...
    * }}}
    */
  def code: String =
    val ops = Seq(
      s"/** The members of [[$name]] that are available for any `$param`. */",
      s"trait ${name}Ops[$param] extends ${parents.mkString(" with ")}:",
    ) ++ fields ++ methods ++ narrowed
    val companion = s"object ${name}Ops:" +: (conversion +: implicits)
    Seq(ops, companion).map(_.mkString("\n")).mkString("\n\n")

  /** The parents in:
    * {{{
    * trait DietOps[N] extends (N => Boolean) with Product:
    * }}}
    */
  private def parents: Seq[String] = template.cls.templ.inits
    .map(_.tpe)
    .map {
      case function: Type.Function => s"(${function.pos.text})"
      case tpe => tpe.pos.text
    }
    .filterNot(_ == s"${name}Ops[$param]") :+ "Product"

  /** The public fields, and `_1` to `_n` for pattern matching if no field is private.
    * {{{
    *   def x: N
    *   def y: N
    *   def _1: N
    *   def _2: N
    * }}}
    */
  private def fields: Seq[String] =
    val declared = template.fields.map(field => s"  def ${field.name}: ${field.tpe.pos.text}")
    val extracted = template.fields.zipWithIndex.map((field, i) => s"  def _${i + 1}: ${field.tpe.pos.text}")
    if template.fieldsArePublic then declared ++ extracted else declared

  /** {{{
    *   ${copied-docs}
    *   def shift(direction: Direction, n: N): Point[N]
    *   ${copied-docs}
    *   def unary_- : Point[N]
    * }}}
    */
  private def methods: Seq[String] = template.methods.map(declaration(_, "def"))

  /** A parent has a body for these, so Scala needs one here too. It never runs, because the template and its copies
    * override it.
    * {{{
    *   override def tail: Interval[N] = ???
    * }}}
    */
  private def narrowed: Seq[String] = template.overriding
    .filter(method => templates.publicTypesIn(method.decltpe.get, param).nonEmpty)
    .map(declaration(_, "override def") + " = ???")

  private def declaration(method: Defn.Def, keyword: String): String =
    val doc = template.doc(method).map(doc => s"  $doc\n").getOrElse("")
    val annotations = method.mods.collect { case annot: Mod.Annot => s"  ${annot.pos.text}\n" }.mkString
    val group = method.paramClauseGroups.headOption
    val tparams = group.map(_.tparamClause).filter(_.values.nonEmpty).fold("")(_.pos.text)
    val params = group.fold("")(_.paramClauses.map(clause).mkString)
    val signature = s"${method.name.value}$tparams$params"
    val colon = if signature.last.isLetterOrDigit || signature.last == ')' || signature.last == ']' then ":" else " :"
    s"$doc$annotations  $keyword $signature$colon ${method.decltpe.get.pos.text}"

  /** {{{
    * (direction: Direction, n: N)
    * }}}
    */
  private def clause(params: Term.ParamClause) =
    val using = params.mod.map(_.syntax + " ").getOrElse("")
    params.values.map(Param(_)).map(p => s"${p.name}: ${p.tpe.pos.text}").mkString(s"($using", ", ", ")")

  /** {{{
    *   private[geometry] given [N]: Conversion[GenericPoint[N], Point[N]] = _.asInstanceOf[Point[N]]
    * }}}
    */
  private def conversion: String =
    val scope = template.pkg.split('.').last
    s"  private[$scope] given [$param]: Conversion[Generic$name[$param], $name[$param]] = _.asInstanceOf[$name[$param]]"

  private def implicits: Seq[String] = template.implicits.collect {
    case alias: Defn.GivenAlias if alias.paramClauseGroups.isEmpty => "  " + alias.pos.text
    case alias: Defn.GivenAlias => boundOf(alias).fold(unboundedGiven(alias))(dispatchingGiven(alias.decltpe, _))
    case instance: Defn.Given =>
      val tpe = instance.templ.inits.head.tpe
      val unbounded = s"${template.file}: Generic$name's given ${tpe.syntax} needs a bound on $param"
      boundOf(instance).fold(sys.error(unbounded))(dispatchingGiven(tpe, _))
    case group: Defn.ExtensionGroup => inlineExtension(group)
  }

  /** The compiler can't infer `N` from what a `Point[N]` reduces to, such as `IntPoint`, but it can from the bound on
    * `A`. Without the evidence, it infers `Nothing` for `A` in `Seq[Point[Int]]((1, 2))`.
    * {{{
    *   inline given [N: Integral, A <: PointOps[N]](using A =:= Point[N]): Ordering[A] =
    *     ${dispatch}
    * }}}
    */
  private def dispatchingGiven(instance: Type, bound: String): String =
    val result = templates.retyped(instance, param) { tpe =>
      require(tpe == name, s"${template.file}: Generic$name's given ${instance.syntax} converts to or from $tpe")
      "A"
    }
    val copies =
      template.copies.map(copy => copy.primitive -> s"${copy.name}.${givenName(instance, copy.primitive.name)}")
    val onTemplate = s"Generic$name.${givenName(instance, param)}[$param]"
    val body = Dispatch("instance", result, param, Some(bound), onTemplate).lines(copies).map("    " + _)
    val signature = s"[$param: $bound, A <: ${name}Ops[$param]](using A =:= $name[$param]): $result"
    (s"  inline given $signature =" +: body).mkString("\n")

  /** The name that the compiler gives an anonymous given, with the type `n` for `N`: `given_Conversion_Int_Int_Point` for
    * `Conversion[(N, N), Point[N]]` and `Int`.
    */
  private def givenName(instance: Type, n: String): String =
    def names(tpe: Type): Seq[String] = tpe match
      case Type.Tuple(types) => types.flatMap(names)
      case applied: Type.Apply => names(applied.tpe)
      case tpe => Seq(if tpe.syntax == param then n else tpe.syntax)
    val types = instance match
      case applied: Type.Apply => names(applied.tpe) ++ applied.argClause.values.flatMap(names)
      case tpe => names(tpe)
    s"given_${types.mkString("_")}"

  /** A conversion from `X[N]`. Its result is an `A >: Point[N]`, for the same reason as in [[dispatchingGiven]].
    * {{{
    *   given [N, A >: Point[N]]: Conversion[RectOps[N], Iterator[A]] = _.iterator
    * }}}
    */
  private def unboundedGiven(alias: Defn.GivenAlias): String =
    val output = templates.publicTypesIn(alias.decltpe, param).map(_.tpe.syntax).filter(_ != name) match
      case Seq(output) => output
      case _ => sys.error(s"${template.file}: Generic$name's given ${alias.decltpe.syntax} needs a bound on $param")
    val tpe = templates.retyped(alias.decltpe, param)(tpe => if tpe == name then s"${name}Ops[$param]" else "A")
    s"  given [$param, A >: $output[$param]]: $tpe = ${alias.body.pos.text}"

  /** {{{
    *   extension [N: Integral](vertices: Seq[PointOps[N]])
    *     ${copied-docs}
    *     inline def shoelaceArea: N =
    *       ${dispatch}
    * }}}
    */
  private def inlineExtension(group: Defn.ExtensionGroup): String =
    val Param(value, tpe) = Param(group.paramClauseGroup.toSeq.flatMap(_.paramClauses).flatMap(_.values).head)
    val methods = group.body.collect { case method: Defn.Def =>
      val member = method.name.value
      require(method.paramClauseGroups.isEmpty, s"${template.file}: the extension $member has parameters")
      val result = method.decltpe.getOrElse(sys.error(s"${template.file}: $member needs a result type")).pos.text
      val copies = template.copies.map { copy =>
        val copyText = Rewriter(templates, template, copy.primitive)
        copy.primitive -> s"${copy.name}.$member($value.asInstanceOf[${copyText(tpe)}])"
      }
      val onTemplate = s"Generic$name.$member[$param]($value.asInstanceOf[${tpe.pos.text}])"
      val body = Dispatch("result", result, param, boundOf(group), onTemplate).lines(copies).map("      " + _)
      val doc = template.doc(method).map(doc => s"    $doc\n").getOrElse("")
      (s"$doc    inline def $member: $result =" +: body).mkString("\n")
    }
    val ops = templates.retyped(tpe, param)(name => s"${name}Ops[$param]")
    (s"  extension ${group.paramClauseGroup.get.tparamClause.pos.text}($value: $ops)" +: methods).mkString("\n")
