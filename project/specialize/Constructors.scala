package specialize

import scala.meta.*

/** The object `X` in `X.scala`, with the template's [[GenericTemplate.constructors]]. Each gets an overload for each
  * copy and an `inline` one for any `N`:
  *   - a method private to a package, such as `private[lib]`, keeps that access;
  *   - a method whose parameters don't mention `N` gets only the `inline` one, which takes `N` as a type argument. If
  *     it has any parameters, `N` defaults to the first listed type, so `Interval(1 to 5)` is an `Interval[Int]`;
  *   - the `inline` one picks the copy by `N` where it's known, and otherwise by the `Integral` the caller passes.
  *
  * Unless a field is private, it has an `unapply` for each copy, so where `N` is known the extracted fields are
  * primitive, and one for any `N`.
  */
class Constructors(templates: Templates, template: GenericTemplate):
  import template.{name, param, primitives}
  private val value = s"${name.head.toLower}${name.tail}"
  private val copyText = primitives.map(p => p -> Rewriter(templates, template, p)).toMap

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
    val methods = template.constructors.map { c =>
      val sameName = template.constructors.filter(_.name == c.name)
      val numbered = Option.when(sameName.size > 1)(s"${c.name}_${sameName.indexOf(c) + 1}")
      overloads(c, numbered).mkString("\n")
    }
    val unapply = primitives.map(p => s"  def unapply($value: $name[${p.name}]): $name[${p.name}] = $value") :+
      s"  def unapply[$param]($value: ${name}Ops[$param]): ${name}Ops[$param] = $value"
    val members = if template.fieldsArePublic then methods :+ unapply.mkString("\n") else methods
    s"object $name:\n" + members.mkString("\n\n")

  /** The overloads for `c`. If other constructors have its name, `numbered` is the one that tells them apart.
    * {{{
    *   @targetName("apply_Int")
    *   def apply(x: Int, y: Int): Point[Int] = IntPoint.apply(x, y)
    *   @targetName("apply_Long")
    *   def apply(x: Long, y: Long): Point[Long] = LongPoint.apply(x, y)
    *   inline def apply[N](x: N, y: N): Point[N] =
    *     ...
    * }}}
    */
  private def overloads(c: Constructor, numbered: Option[String]): Seq[String] =
    val concrete = if infersParam(c) then primitives else Seq.empty
    concrete.map(copyOverload(c, numbered, _)) :+ inlineOverload(c, numbered)

  /** {{{
    *   ${copied-docs}
    *   @targetName("apply_Int")
    *   def apply(x: Int, y: Int): Point[Int] = IntPoint.apply(x, y)
    * }}}
    */
  private def copyOverload(c: Constructor, numbered: Option[String], primitive: Primitive): String =
    val params = args(c)(p => s"${p.name}: ${copyText(primitive)(p.tpe)}")
    val passed = args(c)(p => if p.repeated.isDefined then s"${p.name}*" else p.name)
    val result = c.result.fold(s"$name[${primitive.name}]")(copyText(primitive)(_))
    s"""${doc(c)}  @targetName("${numbered.getOrElse(c.name)}_${primitive.name}")\n""" +
      s"  ${access(c)}def ${c.name}$params: $result = ${primitive.name}$name.${c.name}$passed"

  /** {{{
    *   ${copied-docs}
    *   inline def apply[N](x: N, y: N): Point[N] =
    *     ${dispatch}
    * }}}
    */
  private def inlineOverload(c: Constructor, numbered: Option[String]): String =
    val shadowed = s"${template.file}: Generic$name.${c.name}'s parameter `$value` would be shadowed"
    require(!c.params.exists(_.name == value), s"$shadowed in the generated $name.${c.name}")
    val params = args(c)(p => s"${p.name}: ${opsText(p.tpe)}")
    val default =
      if c.params.isEmpty || infersParam(c) then "" else s"(using DefaultsTo[$param, ${primitives.head.name}])"
    val calls = primitives.map(primitive => primitive -> copyCall(c, primitive))
    val targetName = numbered.fold("")(name => s"""  @targetName("$name")\n""")
    val result = c.result.fold(s"$name[$param]")(_.pos.text)
    val signature = s"${doc(c)}$targetName  ${access(c)}inline def ${c.name}[$param]$params$default: $result ="
    val body = Dispatch(value, result, param, c.bound, templateCall(c)).lines(calls).map("    " + _)
    (signature +: body).mkString("\n")

  /** {{{
    * IntPoint.apply(x.asInstanceOf[Int], y.asInstanceOf[Int])
    * }}}
    */
  private def copyCall(c: Constructor, primitive: Primitive): String =
    val cast = args(c) { p =>
      if !mentionsParam(p) then p.name
      else
        p.repeated match
          case Some(tpe) => s"${p.name}.asInstanceOf[Seq[${copyText(primitive)(tpe)}]]*"
          case None => s"${p.name}.asInstanceOf[${copyText(primitive)(p.tpe)}]"
    }
    s"${primitive.name}$name.${c.name}$cast"

  /** {{{
    * GenericPoint.apply[N](x, y)
    * }}}
    */
  private def templateCall(c: Constructor): String =
    val cast = args(c) { p =>
      if p.repeated.isDefined then s"${p.name}*"
      else if templates.publicTypesIn(p.tpe, param).isEmpty then p.name
      else s"${p.name}.asInstanceOf[${p.tpe.pos.text}]"
    }
    s"Generic$name.${c.name}[$param]$cast"

  /** The constructor's `${copied-docs}` on a line of their own, or nothing. */
  private def doc(c: Constructor) = c.doc.map(doc => s"  $doc\n").getOrElse("")

  /** `private[lib] `, or nothing for a public constructor. */
  private def access(c: Constructor) = c.privateWithin.fold("")(pkg => s"private[$pkg] ")

  /** `(x, y)`, or nothing for a constructor without parameters. */
  private def args(c: Constructor)(arg: Param => String) =
    if c.params.isEmpty then "" else c.params.map(arg).mkString("(", ", ", ")")

  /** The type, with each template's public type `X[N]` as `XOps[N]`, so that a call can infer `N`: `Interval[N]` is
    * `IntervalOps[N]` in `inline def apply[N](interval: IntervalOps[N]): Diet[N]`.
    */
  private def opsText(tree: Tree): String = templates.retyped(tree, param)(name => s"${name}Ops[$param]")

  private def infersParam(c: Constructor) = c.params.exists(mentionsParam)

  private def mentionsParam(p: Param) = p.tpe.collect { case t: Type.Name if t.value == param => t }.nonEmpty
