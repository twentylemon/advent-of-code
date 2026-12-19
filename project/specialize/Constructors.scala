package specialize

import scala.meta.*

/** The object `X` in `X.scala`, with the template's [[GenericTemplate.constructors]]. Each gets an overload for each
  * copy and an `inline` one for any `N`:
  *   - a method private to a package, such as `private[lib]`, keeps that access;
  *   - a method whose parameters don't mention `N` gets only the `inline` one, which takes `N` as a type argument. If
  *     it has any parameters, `N` defaults to the first listed type, so `Interval(1 to 5)` is an `Interval[Int]`;
  *   - the `inline` one picks the copy by `N` where it's known, and otherwise by the `Integral` the caller passes.
  *
  * It has an `unapply` for each copy, so where `N` is known the extracted fields are primitive, and one for any `N`.
  */
class Constructors(templates: Templates, template: GenericTemplate):
  import template.{name, param, primitives}
  private val value = s"${name.head.toLower}${name.tail}"
  private val publicText = Rewriter(templates, template, None)
  private val copyText = primitives.map(p => p -> Rewriter(templates, template, Some(p))).toMap

  /** {{{
    * object Point:
    *   @targetName("apply_Int")
    *   def apply(x: Int, y: Int): Point[Int] = IntPoint.apply(x, y)
    *   ...
    *
    *   def unapply(point: Point[Int]): Point[Int] = point
    *   def unapply(point: Point[Long]): Point[Long] = point
    *   def unapply[N](point: PointOps[N]): PointOps[N] = point
    * }}}
    */
  def code: String =
    val all = template.constructors
    val counts = all.groupBy(_.name).map { case (method, overloads) => method -> overloads.size }
    val bases = all.zipWithIndex.map { case (c, i) =>
      val nth = all.take(i + 1).count(_.name == c.name)
      if counts(c.name) == 1 then c.name else s"${c.name}_$nth"
    }
    val methods = all.zip(bases).map { case (c, base) => overloads(c, base, counts(c.name) == 1).mkString("\n") }
    val unapply = primitives.map(p => s"  def unapply($value: $name[${p.name}]): $name[${p.name}] = $value") :+
      s"  def unapply[$param]($value: ${name}Ops[$param]): ${name}Ops[$param] = $value"
    s"object $name:\n" + (methods :+ unapply.mkString("\n")).mkString("\n\n")

  /** {{{
    *   @targetName("apply_Int")
    *   def apply(x: Int, y: Int): Point[Int] = IntPoint.apply(x, y)
    *   @targetName("apply_Long")
    *   def apply(x: Long, y: Long): Point[Long] = LongPoint.apply(x, y)
    *   inline def apply[N](x: N, y: N): Point[N] =
    *     ...
    * }}}
    */
  private def overloads(c: Constructor, base: String, single: Boolean): Seq[String] =
    val concrete = if infersParam(c) then primitives else Seq.empty
    concrete.map(copyOverload(c, base, _)) :+ inlineOverload(c, base, single)

  /** {{{
    *   ${copied-docs}
    *   @targetName("apply_Int")
    *   def apply(x: Int, y: Int): Point[Int] = IntPoint.apply(x, y)
    * }}}
    */
  private def copyOverload(c: Constructor, base: String, primitive: Primitive): String =
    val params = c.params.map(p => s"${p.name.value}: ${copyText(primitive)(p.decltpe.get)}").mkString(", ")
    val passed = args(c)(p => if repeated(p).isDefined then s"${p.name.value}*" else p.name.value)
    val result = c.result.fold(s"$name[${primitive.name}]")(copyText(primitive)(_))
    s"""${doc(c)}  @targetName("${base}_${primitive.name}")\n""" +
      s"  ${access(c)}def ${c.name}($params): $result = ${primitive.name}$name.${c.name}$passed"

  /** {{{
    *   ${copied-docs}
    *   inline def apply[N](x: N, y: N): Point[N] =
    *     val point = inline erasedValue[N] match
    *       case _: Int => IntPoint.apply(x.asInstanceOf[Int], y.asInstanceOf[Int])
    *       case _: Long => LongPoint.apply(x.asInstanceOf[Long], y.asInstanceOf[Long])
    *       case _ =>
    *         ...
    *     point.asInstanceOf[Point[N]]
    * }}}
    */
  private def inlineOverload(c: Constructor, base: String, single: Boolean): String =
    val shadowed = s"${template.file}: Generic$name.${c.name}'s parameter `$value` would be shadowed"
    require(!c.params.exists(_.name.value == value), s"$shadowed in the generated $name.${c.name}")
    val params = args(c)(p => s"${p.name.value}: ${opsText(p.decltpe.get)}")
    val default =
      if c.params.isEmpty || infersParam(c) then "" else s"(using DefaultsTo[$param, ${primitives.head.name}])"
    val calls = primitives.map(primitive => primitive -> copyCall(c, primitive))
    val cases = calls.map((primitive, call) => s"      case _: ${primitive.name} => $call")
    val targetName = if single then "" else s"""  @targetName("$base")\n"""
    val result = c.result.fold(s"$name[$param]")(publicText(_))
    val signature = s"${doc(c)}$targetName  ${access(c)}inline def ${c.name}[$param]$params$default: $result ="
    val body = s"    val $value = inline erasedValue[$param] match" +: (cases ++ fallback(c, calls)) :+
      s"    $value.asInstanceOf[$result]"
    (signature +: body).mkString("\n")

  /** {{{
    * IntPoint.apply(x.asInstanceOf[Int], y.asInstanceOf[Int])
    * }}}
    */
  private def copyCall(c: Constructor, primitive: Primitive): String =
    val cast = args(c) { p =>
      val arg = p.name.value
      if !mentionsParam(p.decltpe.get) then arg
      else
        repeated(p) match
          case Some(tpe) => s"$arg.asInstanceOf[Seq[${copyText(primitive)(tpe)}]]*"
          case None => s"$arg.asInstanceOf[${copyText(primitive)(p.decltpe.get)}]"
    }
    s"${primitive.name}$name.${c.name}$cast"

  /** The `inline` overload's last case, for an `N` that's only known at run time: it picks the copy by the `Integral`
    * the caller passes.
    * {{{
    *       case _ =>
    *         val evidence = summonInline[Integral[N]]
    *         evidence match
    *           case scala.math.Numeric.IntIsIntegral => IntPoint.apply(x.asInstanceOf[Int], y.asInstanceOf[Int])
    *           case scala.math.Numeric.LongIsIntegral => LongPoint.apply(x.asInstanceOf[Long], y.asInstanceOf[Long])
    *           case _ => GenericPoint.apply[N](x, y)(using evidence)
    * }}}
    */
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
          s"${template.file}: Generic$name.${c.name} is bound by $bound, but its copies are picked by `Integral`",
        )
        val opening =
          Seq("      case _ =>", s"        val evidence = summonInline[$bound[$param]]", "        evidence match")
        val branches = calls.map { case (primitive, call) => s"          case ${primitive.integralName} => $call" }
        opening ++ branches :+ s"          case _ => Generic$name.${c.name}[$param]$toTemplate(using evidence)"
      case None => Seq("      case _ =>", s"        Generic$name.${c.name}[$param]$toTemplate")

  /** The constructor's `${copied-docs}` on a line of their own, or nothing. */
  private def doc(c: Constructor) = c.doc.map(doc => s"  $doc\n").getOrElse("")

  /** `private[lib] `, or nothing for a public constructor. */
  private def access(c: Constructor) = c.privateWithin.fold("")(pkg => s"private[$pkg] ")

  /** `(x, y)`, or nothing for a constructor without parameters. */
  private def args(c: Constructor)(arg: Term.Param => String) =
    if c.params.isEmpty then "" else c.params.map(arg).mkString("(", ", ", ")")

  /** The public type, with each template type `X[N]` as `XOps[N]`, so that a call can infer `N`: `Interval[N]` is
    * `IntervalOps[N]` in `inline def apply[N](interval: IntervalOps[N]): Diet[N]`.
    */
  private def opsText(tree: Tree): String =
    def publicName(tpe: Type) = tpe.syntax.stripPrefix("Generic")
    val patches = tree.collect {
      case applied: Type.Apply
          if templates.all.exists(_.name == publicName(applied.tpe)) && isOnly(applied.argClause, param) =>
        Patch(applied.pos.start, applied.pos.end, s"${publicName(applied.tpe)}Ops[$param]")
    }
    patched(tree, patches)

  private def infersParam(c: Constructor) = c.params.exists(p => mentionsParam(p.decltpe.get))

  private def mentionsParam(tree: Tree) = tree.collect { case t: Type.Name if t.value == param => t }.nonEmpty

  private def repeated(p: Term.Param): Option[Type] = p.decltpe.collect { case Type.Repeated(tpe) => tpe }
