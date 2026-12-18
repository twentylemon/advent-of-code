package specialize

import scala.meta.{Template as _, *}

/** The trait `XOps[N]` and its companion, in `X.scala`:
  *   - the trait declares the template class's fields and its public methods that don't override, with their docs and
  *     the template's other parents, so code can call them on an `X[N]` whose `N` is abstract. The template extends
  *     `XOps[N]`, so its public methods' signatures and docs use the public types, such as `X[N]`;
  *   - the companion converts the template to its public type, for the template's own code, and holds each copy's
  *     givens and extensions from the template's companion, so the copies themselves can be private.
  */
class Ops(templates: Templates, template: Template):
  private val name = template.name
  private val param = template.param
  private val publicText = Rewriter(templates, template, None)

  def code: String =
    val ops = Seq(
      s"/** The members of [[$name]] that are available for any `$param`. */",
      s"trait ${name}Ops[$param] extends ${parents.mkString(" with ")}:",
    ) ++ fields ++ methods
    val companion = s"object ${name}Ops:" +: (conversion +: implicits)
    Seq(ops, companion).map(_.mkString("\n")).mkString("\n\n")

  private def conversion: String =
    val scope = template.pkg.split('.').last
    s"  private[$scope] given [$param]: Conversion[Generic$name[$param], $name[$param]] = _.asInstanceOf[$name[$param]]"

  private def parents: Seq[String] = template.cls.templ.inits
    .map(init =>
      init.tpe match
        case function: Type.Function => s"(${publicText(function)})"
        case tpe => publicText(tpe)
    )
    .filterNot(_ == s"${name}Ops[$param]") :+ "Product"

  private def fields: Seq[String] =
    val fields = template.fields.map(p => p.name.value -> publicText(p.decltpe.get))
    fields.map { case (field, tpe) => s"  def $field: $tpe" } ++
      fields.zipWithIndex.map { case ((_, tpe), i) => s"  def _${i + 1}: $tpe" }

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

  private def clause(params: Term.ParamClause) =
    val using = params.mod.map(_.syntax + " ").getOrElse("")
    params.values.map(p => s"${p.name.value}: ${publicText(p.decltpe.get)}").mkString(s"($using", ", ", ")")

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
