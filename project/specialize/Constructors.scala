package specialize

import scala.meta.{Template as _, *}

/** The object `X` in `X.scala`, with the template's [[Template.constructors]]. Each gets an overload for each copy and
  * an `inline` one for any `N`:
  *   - a method private to a package, such as `private[lib]`, keeps that access;
  *   - a method whose parameters don't mention `N` gets only the first copy's overload, and one without parameters
  *     only the `inline` one, which takes `N` as a type argument;
  *   - the `inline` one picks the copy by `N` where it's known, and otherwise by the `Integral` the caller passes.
  *
  * It has an `unapply` for each copy, so where `N` is known the extracted fields are primitive, and one for any `N`.
  */
class Constructors(templates: Templates, template: Template):
  private val name = template.name
  private val param = template.param
  private val primitives = template.primitives
  private val value = s"${name.head.toLower}${name.tail}"
  private val public = Rewriter(templates, template, None)
  private val copies = primitives.map(p => p -> Rewriter(templates, template, Some(p))).toMap

  def lines: Seq[String] =
    val all = template.constructors
    val counts = all.groupBy(_.name).map { case (method, overloads) => method -> overloads.size }
    val bases = all.zipWithIndex.map { case (c, i) =>
      val nth = all.take(i + 1).count(_.name == c.name)
      if counts(c.name) == 1 then c.name else s"${c.name}_$nth"
    }
    val unapply = primitives.map(p => s"  def unapply($value: $name[${p.name}]): $name[${p.name}] = $value") :+
      s"  def unapply[$param]($value: ${name}Ops[$param]): ${name}Ops[$param] = $value"
    Seq(s"object $name:") ++ all.zip(bases).map { case (c, base) =>
      overloads(c, base, counts(c.name) == 1).mkString("\n")
    }.mkString("\n\n").split("\n").toSeq ++ ("" +: unapply)

  private def overloads(c: Constructor, base: String, single: Boolean): Seq[String] =
    val mentions = c.params.exists(p => mentionsParam(p.decltpe.get))
    val concrete = if c.params.isEmpty then Nil else if mentions then primitives else primitives.take(1)
    val generic = if c.params.nonEmpty && !mentions then Nil else inlineOverload(c, base, single)
    concrete.map(copyOverload(c, base, _)) ++ generic

  private def copyOverload(c: Constructor, base: String, primitive: Primitive): String =
    val params = c.params.map(p => s"${p.name.value}: ${copyText(p.decltpe.get, primitive)}").mkString(", ")
    val passed = args(c)(p => if repeated(p).isDefined then s"${p.name.value}*" else p.name.value)
    val result = c.result.fold(s"$name[${primitive.name}]")(copyText(_, primitive))
    s"""${doc(c)}  @targetName("${base}_${primitive.name}")\n""" +
      s"  ${c.access}def ${c.name}($params): $result = ${primitive.name}$name.${c.name}$passed"

  private def inlineOverload(c: Constructor, base: String, single: Boolean): Seq[String] =
    val shadowed = s"${template.file}: Generic$name.${c.name}'s parameter `$value` would be shadowed"
    require(!c.params.exists(_.name.value == value), s"$shadowed in the generated $name.${c.name}")
    val params = args(c)(p => s"${p.name.value}: ${opsText(p.decltpe.get)}")
    val calls = primitives.map(primitive => primitive -> copyCall(c, primitive))
    val cases = calls.map((primitive, call) => s"      case _: ${primitive.name} => $call")
    val targetName = if single then "" else s"""  @targetName("$base")\n"""
    val result = c.result.fold(s"$name[$param]")(publicText)
    Seq(
      s"${doc(c)}$targetName  ${c.access}inline def ${c.name}[$param]$params: $result =",
      s"    val $value = inline erasedValue[$param] match"
    ) ++ cases ++ fallback(c, calls) ++ Seq(
      s"    $value.asInstanceOf[$result]"
    )

  /** The call of a copy's own method, from the `inline` overload, whose arguments are cast to the copy's types. */
  private def copyCall(c: Constructor, primitive: Primitive): String =
    val cast = args(c) { p =>
      val arg = p.name.value
      repeated(p) match
        case _ if !mentionsParam(p.decltpe.get) => arg
        case Some(tpe) => s"$arg.asInstanceOf[Seq[${copyText(tpe, primitive)}]]*"
        case None => s"$arg.asInstanceOf[${copyText(p.decltpe.get, primitive)}]"
    }
    s"${primitive.name}$name.${c.name}$cast"

  // an abstract `N` is only known at run time, through the `Integral` the caller passes for it
  private def fallback(c: Constructor, calls: Seq[(Primitive, String)]): Seq[String] =
    val toTemplate = args(c) { p =>
      val arg = p.name.value
      val tpe = p.decltpe.get
      if repeated(p).isDefined then s"$arg*"
      else if opsText(tpe) == publicText(tpe) then arg
      else s"$arg.asInstanceOf[${publicText(tpe)}]"
    }
    c.bounds.headOption match
      case Some(bound) =>
        require(
          bound == "Integral",
          s"${template.file}: Generic$name.${c.name} is bound by $bound, but its copies are picked by `Integral`"
        )
        val branches = calls.map { case (primitive, call) => s"          case ${primitive.integralName} => $call" }
        Seq(
          "      case _ =>",
          s"        val evidence = summonInline[$bound[$param]]",
          "        evidence match"
        ) ++
          branches ++
          Seq(s"          case _ => Generic$name.${c.name}[$param]$toTemplate(using evidence)")
      case None => Seq("      case _ =>", s"        Generic$name.${c.name}[$param]$toTemplate")

  private def doc(c: Constructor) = c.doc.map(doc => s"  $doc\n").getOrElse("")

  private def args(c: Constructor)(arg: Term.Param => String) =
    if c.params.isEmpty then "" else c.params.map(arg).mkString("(", ", ", ")")

  private def publicText(tree: Tree) = public(tree, template.source)
  private def copyText(tree: Tree, primitive: Primitive) = copies(primitive)(tree, template.source)

  /** The public type, with each template type `X[N]` as `XOps[N]`, so that a call can infer `N`. */
  private def opsText(tree: Tree): String =
    val names = (t: Type) => t.syntax.stripPrefix("Generic")
    val patches = tree.collect {
      case applied: Type.Apply
          if templates.all.exists(_.name == names(applied.tpe)) && isOnly(applied.argClause, param) =>
        Patch(applied.pos.start, applied.pos.end, s"${names(applied.tpe)}Ops[$param]")
    }
    applyPatches(template.source, tree.pos.start, tree.pos.end, patches)

  private def mentionsParam(tree: Tree) = tree.collect { case t: Type.Name if t.value == param => t }.nonEmpty

  private def repeated(p: Term.Param): Option[Type] = p.decltpe.collect { case Type.Repeated(tpe) => tpe }
