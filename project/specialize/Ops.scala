package specialize

import scala.meta.*

/** The trait `XOps[N]` and its companion, in `X.scala`:
  *   - the trait declares the template class's fields and its public methods that don't override, with their docs and
  *     the template's other parents, so code can call them on an `X[N]` whose `N` is abstract. The template extends
  *     `XOps[N]`, so its public methods' signatures and docs use the public types, such as `X[N]`;
  *   - the companion converts the template to its public type, for the template's own code, and holds each copy's
  *     givens and extensions from the template's companion, so the copies themselves can be private.
  */
class Ops(templates: Templates, template: GenericTemplate):
  import template.{name, param}
  private val publicText = Rewriter(templates, template, None)

  /** {{{
    * ${members-doc}
    * trait PointOps[N] extends Product:
    *   def x: N
    *   ...
    *
    * object PointOps:
    *   private[geometry] given [N]: Conversion[GenericPoint[N], Point[N]] = _.asInstanceOf[Point[N]]
    *   ...
    *   given given_Ordering_Point_Int: Ordering[Point[Int]] = Ordering.by[Point[Int], Int](_.x).orElseBy(_.y)
    *   ...
    * }}}
    */
  def code: String =
    val ops = Seq(
      s"/** The members of [[$name]] that are available for any `$param`. */",
      s"trait ${name}Ops[$param] extends ${parents.mkString(" with ")}:",
    ) ++ fields ++ methods
    val companion = s"object ${name}Ops:" +: (conversion +: implicits)
    Seq(ops, companion).map(_.mkString("\n")).mkString("\n\n")

  /** {{{
    *   private[geometry] given [N]: Conversion[GenericPoint[N], Point[N]] = _.asInstanceOf[Point[N]]
    * }}}
    */
  private def conversion: String =
    val scope = template.pkg.split('.').last
    s"  private[$scope] given [$param]: Conversion[Generic$name[$param], $name[$param]] = _.asInstanceOf[$name[$param]]"

  /** The parents in:
    * {{{
    * trait DietOps[N] extends (N => Boolean) with Product:
    * }}}
    */
  private def parents: Seq[String] = template.cls.templ.inits
    .map(_.tpe)
    .map {
      case function: Type.Function => s"(${publicText(function)})"
      case tpe => publicText(tpe)
    }
    .filterNot(_ == s"${name}Ops[$param]") :+ "Product"

  /** {{{
    *   def x: N
    *   def y: N
    *   def _1: N
    *   def _2: N
    * }}}
    */
  private def fields: Seq[String] =
    val fieldTypes = template.fields.map(p => p.name.value -> publicText(p.decltpe.get))
    fieldTypes.map { case (field, tpe) => s"  def $field: $tpe" } ++
      fieldTypes.zipWithIndex.map { case ((_, tpe), i) => s"  def _${i + 1}: $tpe" }

  /** {{{
    *   ${copied-docs}
    *   def shift(direction: Direction, n: N): Point[N]
    *   ${copied-docs}
    *   def unary_- : Point[N]
    * }}}
    */
  private def methods: Seq[String] = template.methods.map { method =>
    val doc = template.doc(method).map(doc => s"  $doc\n").getOrElse("")
    val annotations = method.mods.collect { case annot: Mod.Annot => s"  ${annot.pos.text}\n" }.mkString
    val group = method.paramClauseGroups.headOption
    val tparams = group.map(_.tparamClause).filter(_.values.nonEmpty).map(publicText(_)).getOrElse("")
    val params = group.map(_.paramClauses.map(clause).mkString).getOrElse("")
    val signature = s"${method.name.value}$tparams$params"
    val colon = if signature.last.isLetterOrDigit || signature.last == ')' || signature.last == ']' then ":" else " :"
    s"$doc$annotations  def $signature$colon ${publicText(method.decltpe.get)}"
  }

  /** {{{
    * (direction: Direction, n: N)
    * }}}
    */
  private def clause(params: Term.ParamClause) =
    val using = params.mod.map(_.syntax + " ").getOrElse("")
    params.values.map(p => s"${p.name.value}: ${publicText(p.decltpe.get)}").mkString(s"($using", ", ", ")")

  /** {{{
    *   given given_Ordering_Point_Int: Ordering[Point[Int]] = Ordering.by[Point[Int], Int](_.x).orElseBy(_.y)
    *   extension (vertices: Seq[Point[Int]])
    *     ${copied-docs}
    *     @targetName("shoelaceArea_Int") def shoelaceArea: Int = ...
    * }}}
    */
  private def implicits: Seq[String] =
    for
      copy <- template.copies
      rewriter = Rewriter(templates, template, Some(copy.primitive))
      stat <- copy.implicits
    yield stat match
      case alias: Defn.GivenAlias =>
        val typeNames =
          alias.decltpe.collect { case t: Type.Name if t.value != param => t.value.stripPrefix("Generic") }
        val givenName = s"given_${typeNames.mkString("_")}_${copy.primitive.name}"
        "  " + rewriter(alias).replaceFirst("^given ", s"given $givenName: ")
      case group =>
        val renames = group.collect { case method: Defn.Def =>
          Patch(method.pos.start, method.pos.start, s"""@targetName("${method.name.value}_${copy.primitive.name}") """)
        }
        "  " + rewriter(group, renames)
