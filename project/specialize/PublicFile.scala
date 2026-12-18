package specialize

/** A template's public types, `X.scala`: the match type `X[N]`, the object `X` of [[Constructors]], and [[Ops]]. */
class PublicFile(templates: Templates, template: GenericTemplate):
  private val name = template.name
  private val param = template.param

  def code: String =
    val constructors = Constructors(templates, template).code
    val ops = Ops(templates, template).code
    Seq(s"package ${template.pkg}", imports, matchType, constructors, ops).mkString("", "\n\n", "\n")

  private def imports: String =
    val targetName = "import scala.annotation.targetName"
    val extra = Option.when(!template.imports.exists(_.contains("targetName")))(targetName).toSeq :+
      "import scala.compiletime.{erasedValue, summonInline}"
    (template.imports ++ extra).mkString("\n")

  /** The match type `X[N]`, which is `IntX` for `Int`, `LongX` for `Long`, and the template for other types. Its doc
    * is the class's, without the `@param`s.
    */
  private def matchType: String =
    val doc = template.doc(template.cls).map("""\n[ \t]*\* @param\b[^\n]*""".r.replaceAllIn(_, ""))
    val cases = template.primitives.map(p => s"  case ${p.name} => ${p.name}$name & ${name}Ops[$param]") :+
      s"  case _ => Generic$name[$param]"
    (doc.toSeq ++ (s"type $name[$param] <: ${name}Ops[$param] = $param match" +: cases)).mkString("\n")
